-- Author: Carter Schonwald
module Main where
import BioFlushMachine
import qualified BioFlush as F
import qualified BlockFlush as B
import qualified BlockFlushQueue as Q
import qualified Data.Map.Strict as M
import Control.Monad (unless)

drive :: Actor -> World -> World
drive a w = maybe w (drive a) (stepActor a w)

main :: IO ()
main = do
  let check label ok = unless ok (error label)
      a = Actor 1; b = Actor 2; c = Actor 3
      blocked = drive c (drive b (drive a (initial (B.Features True False) [a,b,c])))
      first = completeDeviceFlush (B.Status 0) blocked
      resumed = drive a first
      failed = completeDeviceFlush (B.Status 10) resumed
      final = drive c (drive b failed)
  check "all callers wait without invented completion" (all (not . ended) (M.elems (bios blocked)))
  check "first completion affects only first request"
    (actors resumed M.! a == F.FlushReturned (B.Status 0)
      && Q.running (queue resumed) == Just [Q.RequestId 2,Q.RequestId 3]
      && stepActor b resumed == Nothing && stepActor c resumed == Nothing)
  check "shared queue error reaches both BIO waiters"
    (actors final M.! b == F.FlushReturned (B.Status 10)
      && actors final M.! c == F.FlushReturned (B.Status 10)
      && all waited (M.elems (bios final)) && all not (M.elems (notifications final)))
  let inline = drive a (initial (B.Features False False) [a])
  check "no-cache completion is inline and requires no device event"
    (actors inline M.! a == F.FlushReturned (B.Status 0) && Q.running (queue inline) == Nothing)
  putStrLn "BIO/queue composition passed: blocked waits, isolated first completion, shared failure callbacks, inline no-cache completion."
