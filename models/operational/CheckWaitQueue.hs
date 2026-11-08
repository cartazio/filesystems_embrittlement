{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald
-- Finite SC exploration of one referenced folio, one shared waiter and one
-- completion. No restart, unrelated hashed-queue occupants, freeing, signals,
-- spurious scheduler wakeups, or weak-memory propagation. Primitive list and
-- bit operations are atomic here. This verifies this model, not Linux itself.
module Main where

import qualified Data.Set as Set
import FileWriteback

data Owner = Waiting | Completing deriving (Eq, Ord, Show)
data CompletionPC = ClearBit | AcquireWake | InspectQueue | NotifyRelease
  | WakeTask | Unlink | ClearWaiters | ReleaseWake | CompletionDone
  deriving (Eq, Ord, Show)
data S = S
  { wb :: Bool, waiters :: Bool, enqueued :: Bool, notified :: Bool
  , runnable :: Bool, owner :: Maybe Owner
  , waiterPC :: WaitPC, completionPC :: CompletionPC
  } deriving (Eq, Ord, Show)

initial :: S
initial = S True False False False True Nothing AcquireQueue ClearBit

-- Executes one exposed interaction from the actual waiter definition.
eval :: S -> Op a -> Maybe (S, a)
eval s op = case op of
  LockWaitQueue _ | owner s == Nothing -> pure (s {owner = Just Waiting}, ())
                  | otherwise -> Nothing
  UnlockWaitQueue _ -> owned (s {owner = Nothing}) ()
  SetFolioWaiters _ -> owned (s {waiters = True}) ()
  ReadWritebackBit _ -> pure (s, wb s)
  EnqueueShared _ -> owned (s {enqueued = True}) ()
  SetOwnNotification _ -> owned (s {notified = True}) ()
  SetUninterruptible _ -> pure (s {runnable = False}, ())
  ReadNotificationAcquire _ -> pure (s, notified s)
  IOSchedule _ | runnable s -> pure (s, ())
               | otherwise -> Nothing
  SetRunning _ -> pure (s {runnable = True}, ())
  IsEnqueuedCareful _ -> pure (s, enqueued s)
  RemoveShared _ -> owned (s {enqueued = False}) ()
  _ -> error "unexpected waiter operation"
  where
    owned s' a | owner s == Just Waiting = pure (s', a)
               | otherwise = error "waiter mutated queue without ownership"

waiterNext :: Bool -> S -> Maybe S
waiterNext mutant s
  | waiterPC s == WaitReturned = Nothing
  | otherwise = case waitStep (Folio 0) (Waiter 0) (waiterPC s) of
      Request op k -> do
        (s', a) <- eval s op
        case k a of
          Done next -> pure (s' {waiterPC = mutate next})
          _ -> error "waitStep unexpectedly contains multiple interactions"
      _ -> error "nonterminal waitStep lacks interaction"
  where
    -- Negative control: move the waiters marking after the last bit check.
    mutate next | not mutant = next
    mutate next = case waiterPC s of
      AcquireQueue -> TestBit
      TestBit | next == EnqueueWaiter -> MarkWaiters
      MarkWaiters -> EnqueueWaiter
      _ -> next

-- __folio_end_writeback atomically clears PG_writeback and samples waiters;
-- folio_wake_bit + wake_page_function then notify while owning the queue.
completionNext :: S -> Maybe S
completionNext s = case completionPC s of
  ClearBit -> pure (s {wb = False,
    completionPC = if waiters s then AcquireWake else CompletionDone})
  AcquireWake | owner s == Nothing ->
    pure (s {owner = Just Completing, completionPC = InspectQueue})
              | otherwise -> Nothing
  InspectQueue -> next (if enqueued s then NotifyRelease else ClearWaiters)
  NotifyRelease -> pure (s {notified = True, completionPC = WakeTask})
  WakeTask -> pure (s {runnable = True, completionPC = Unlink})
  Unlink -> pure (s {enqueued = False, completionPC = ClearWaiters})
  ClearWaiters -> pure (s {waiters = False, completionPC = ReleaseWake})
  ReleaseWake -> pure (s {owner = Nothing, completionPC = CompletionDone})
  CompletionDone -> Nothing
  where next pc = pure (s {completionPC = pc})

successors :: Bool -> S -> [(String, S)]
successors mutant s =
  maybe [] (\s' -> [("waiter " ++ show (waiterPC s), s')]) (waiterNext mutant s)
  ++ maybe [] (\s' -> [("completion " ++ show (completionPC s), s')]) (completionNext s)

-- Store states, not all schedule permutations. The explicit program counters
-- retain the locally chosen branches, so equality preserves future behavior.
explore :: Bool -> (Set.Set S, [[String]])
explore mutant = go Set.empty [(initial, [])] []
  where
    go seen [] stuck = (seen, stuck)
    go seen ((s, trace) : todo) stuck
      | Set.member s seen = go seen todo stuck
      | otherwise =
          let edges = successors mutant s
              terminal = waiterPC s == WaitReturned && completionPC s == CompletionDone
              stuck' = if null edges && not terminal then reverse trace : stuck else stuck
              todo' = [(s', label : trace) | (label,s') <- edges] ++ todo
          in go (Set.insert s seen) todo' stuck'

main :: IO ()
main = do
  let (states, stuck) = explore False
      (_, mutantStuck) = explore True
      finals = Set.filter (\s -> waiterPC s == WaitReturned && completionPC s == CompletionDone) states
      validFinal s = not (wb s || enqueued s) && runnable s && owner s == Nothing && notified s
  case stuck of
    trace : _ -> error ("stranded waiter: " ++ show trace)
    [] -> pure ()
  if Set.null finals || not (all validFinal finals) then error "invalid terminal state" else pure ()
  case mutantStuck of
    [] -> error "negative control failed to expose missed notification"
    trace : _ -> do
      putStrLn "SC waiter/completion graph: no stranded terminal execution; terminal invariants hold."
      putStrLn "Moving the waiters marking after the bit check strands this execution:"
      mapM_ putStrLn trace
