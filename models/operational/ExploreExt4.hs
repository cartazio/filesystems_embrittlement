{-# LANGUAGE GADTs #-}

-- Author: Carter Schonwald
-- Enumerates boundary outcomes, NOT feasible kernel executions. No call bodies,
-- device effects or constraints relating their outcomes are implemented yet.
module Main where

import Control.Monad (unless)
import Ext4Fsync

results :: [Result]
results = [Right (), Left EIO, Left ENOSPC, Left EROFS, Left ENOMEM]

answers :: Call a -> [a]
answers call = case call of
  EmergencyState -> results
  ReadOnlyMount -> [False, True]
  WriteAndWaitRange -> results
  HasJournal -> [False, True]
  SyncWithoutJournal -> [(r, b) | r <- results, b <- [False, True]]
  SyncJournal -> [(r, b) | r <- results, b <- [False, True]]
  IssueFlush -> results
  CheckAndAdvanceWritebackError -> results

explore :: Step -> [([String], Result)]
explore (Returned result) = [([], result)]
explore (Await call continue) =
  [(callName call : calls, result)
  | answer <- answers call, (calls, result) <- explore (continue answer)]

-- Execute a targeted supplied scenario: journal reports ENOSPC but requests
-- a flush; flush reports EIO; final cursor check reports EROFS. All calls run,
-- but only the first error is returned. This is a control-flow check, not a
-- claim that this combination occurs on a functioning mounted filesystem.
scenario :: Call a -> a
scenario call = case call of
  EmergencyState -> Right ()
  ReadOnlyMount -> False
  WriteAndWaitRange -> Right ()
  HasJournal -> True
  SyncWithoutJournal -> (Right (), False)
  SyncJournal -> (Left ENOSPC, True)
  IssueFlush -> Left EIO
  CheckAndAdvanceWritebackError -> Left EROFS

runScenario :: Step -> ([String], Result)
runScenario (Returned result) = ([], result)
runScenario (Await call continue) =
  let (calls, result) = runScenario (continue (scenario call))
  in (callName call : calls, result)

main :: IO ()
main = do
  let traces = explore ext4SyncFile
      witness@(calls, result) = runScenario ext4SyncFile
  unless (result == Left ENOSPC && drop (length calls - 2) calls ==
          ["blkdev_issue_flush", "file_check_and_advance_wb_err"]) $
    fail "Lost error precedence or suppressed a later operation"
  putStrLn $ "Boundary-outcome executions (not kernel traces): " ++ show (length traces)
  print witness
