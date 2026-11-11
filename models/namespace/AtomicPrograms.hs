{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald
-- Candidate snapshot semantics: terminating deterministic transactions.
-- This defines atomic boundaries, not POSIX operation bodies or persistence.
module AtomicPrograms where

-- A transaction's intermediate states are available to its continuation.
newtype Transaction state a = Transaction
  { meaning :: state -> (a, state) }

instance Functor (Transaction state) where
  fmap f (Transaction run) = Transaction $ \s ->
    let (a, s') = run s in (f a, s')

instance Applicative (Transaction state) where
  pure a = Transaction $ \s -> (a, s)
  tf <*> ta = tf >>= \f -> fmap f ta

instance Monad (Transaction state) where
  Transaction first >>= next = Transaction $ \s ->
    let (a, s') = first s in meaning (next a) s'

-- No boundary is introduced by transaction bind. A boundary is introduced
-- explicitly by Atomic. Between boundaries the environment may take steps.
data Program state a where
  Done :: a -> Program state a
  Atomic :: Transaction state b -> (b -> Program state a) -> Program state a

data Step state a
  = Finished a
  | Committed state (Program state a)

step :: state -> Program state a -> Step state a
step _ (Done a) = Finished a
step s (Atomic transaction continuation) =
  let (a, s') = meaning transaction s
  in Committed s' (continuation a)

query :: (state -> a) -> Transaction state a
query observe = Transaction $ \s -> (observe s, s)

modify :: (state -> state) -> Transaction state ()
modify change = Transaction $ \s -> ((), change s)

-- Illustrative scalar state only; these are not filesystem operations.
increment :: Transaction Integer ()
increment = do
  old <- query id
  modify (const (old + 1))

oneBoundary :: Program Integer ()
oneBoundary = Atomic increment Done

twoBoundaries :: Program Integer ()
twoBoundaries = Atomic (query id) $ \old ->
  Atomic (modify (const (old + 1))) Done

-- Fix one environment step: replace the state with 10 after the first
-- boundary. An ordinary returned error value would also flow through bind;
-- abort/retry are not silently introduced by this semantics.
afterEnvironment :: Program Integer () -> Maybe Integer
afterEnvironment program = case step 0 program of
  Finished _ -> Nothing
  Committed _ continuation -> case step 10 continuation of
    Finished _ -> Just 10
    Committed final _ -> Just final
