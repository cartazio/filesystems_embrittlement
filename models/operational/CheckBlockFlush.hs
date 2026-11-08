-- Author: Carter Schonwald
-- Checks per-request control decisions and phase-error behavior; no shared
-- queue batching, dispatch timing, device fidelity, or power-loss claim.
module Main where

import Control.Monad (forM_, unless)
import qualified Data.Set as S
import BlockFlush

traceSuccess :: Action -> [Phase]
traceSuccess (EndRequest (Status 0)) = []
traceSuccess (EndRequest _) = error "unexpected error in success trace"
traceSuccess (QueueFlush phase state) = phase : advance phase state
traceSuccess (QueueData state) = DataWrite : advance DataWrite state

advance :: Phase -> Sequence -> [Phase]
advance phase state = case completePhase phase (Status 0) state of
  Left problem -> error problem
  Right next -> traceSuccess next

traceInsertion :: Insertion -> [Phase]
traceInsertion (EndImmediately _ _) = []
traceInsertion (DirectData _) = [DataWrite]
traceInsertion (StartDataWithPostflush _ state) = DataWrite : advance DataWrite state
traceInsertion (StartSequence _ action) = traceSuccess action

main :: IO ()
main = do
  let bits = [False, True]
      check label condition = unless condition (fail label)
  forM_ [(cache,native,hasData,pre,force) | cache <- bits, native <- bits,
         hasData <- bits, pre <- bits, force <- bits] $ \(cache,native,hasData,pre,force) -> do
    let flags = Flags pre force False
        insertion = insertFlush (Features cache native) hasData flags
        expected = [Preflush | cache && pre] ++ [DataWrite | hasData]
                   ++ [Postflush | cache && force && not native]
    check "phase policy mismatch" (traceInsertion insertion == expected)
    let validateErrors action = case action of
          EndRequest _ -> pure ()
          QueueFlush phase state -> each phase state
          QueueData state -> each DataWrite state
        each phase state = do
          forM_ [1..255] $ \code ->
            check "phase failure must terminate, not run later phases"
              (completePhase phase (Status code) state == Right (EndRequest (Status code)))
          case completePhase phase (Status 0) state of
            Left problem -> fail problem
            Right next -> validateErrors next
    case insertion of
      StartSequence _ action -> validateErrors action
      StartDataWithPostflush _ state -> validateErrors (QueueData state)
      _ -> pure ()
  check "empty preflush on no-cache device completes in BIO filtering"
    (filterFlushBio False False (Flags True False True) == CompleteBio (Status 0))
  check "ordinary empty BIO is not intercepted by flush filtering"
    (filterFlushBio False False (Flags False False False) == ContinueBio (Flags False False False))
  check "no-cache filter strips FUA even on FUA-capable request queue"
    (filterFlushBio False True (Flags True True True) == ContinueBio (Flags False False True))
  check "repeated completion rejected"
    (case completePhase Preflush (Status 0) (Sequence (S.singleton Preflush)) of
       Left _ -> True; Right _ -> False)
  putStrLn "Block flush policy/phase checks passed, including early completion, native FUA and error termination."
