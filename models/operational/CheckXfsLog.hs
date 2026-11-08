{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald. Source-branch/composition witnesses; the supplied
-- ForceIclog, CIL and wait outcomes are not a complete device/log model.
module Main where

import FileWriteback
import LinuxResult
import XfsLog
import qualified XfsFsync as X

data S = S
  { currentState :: IclogState, previousState :: IclogState
  , held :: Bool, headerLSN :: LogSequence, reuse :: Bool
  , cilResult :: Maybe LogSequence, shutdown :: Bool, shutdownAfterWait :: Bool
  , forceResult :: Result, sequenceNumber :: CheckpointSequence
  } deriving Show

initial :: S
initial = S WantSync Dirty False (LogSequence 100) False
  (Just (LogSequence 100)) False False (Right ()) (CheckpointSequence 7)

run :: S -> Program Result -> ([String], Result)
run s (Done a)
  | held s = error "returned with iclog lock held"
  | otherwise = ([], a)
run s (Request op k) = case op of
  NeedsWriteback -> next s False []
  ObserveError -> next s (Right ()) []
  XfsCall X.IsShutdown -> next s False []
  XfsCall X.ClearTruncatedFlag -> next s () ["clear truncated"]
  XfsCall X.HasLogItem -> next s True []
  XfsCall X.FlushDataTarget -> next s (Right ()) ["data flush"]
  ReadInodeLogItem -> next s (Just (InodeLogItem 1)) []
  LockInodeLogItem _ -> next s () ["item lock"]
  UnlockInodeLogItem _ -> next s () ["item unlock"]
  ReadCommitSequence _ datasync -> next s (sequenceNumber s) [if datasync then "datasync sequence" else "commit sequence"]
  PushCilSequence n
    | n == sequenceNumber s -> next s (cilResult s) ["CIL push"]
    | otherwise -> error "wrong checkpoint passed to CIL"
  LockIclogs
    | held s -> error "recursive iclog lock"
    | otherwise -> next (s {held = True}) () ["log lock"]
  UnlockIclogs -> requireLock (s {held = False}) () ["log unlock"]
  ReadLogShutdown -> next s (shutdown s) []
  FindIclog _ -> requireLock s (Just (Iclog 1)) []
  ReadIclogState (Iclog i) -> requireLock s (if i == 1 then currentState s else previousState s) []
  ReadPreviousIclog _ -> requireLock s (Iclog 0) ["read previous"]
  WaitPreviousWriteAndUnlock _ -> requireLock (s {held = False, previousState = Dirty}) () ["wait previous"]
  ReadIclogLSN _ -> requireLock s (headerLSN s) []
  ForceIclog _ -> requireLock
    (s {currentState = Syncing, headerLSN = if reuse s then LogSequence 200 else headerLSN s})
    (forceResult s) ["force iclog"]
  SetIclogFlushFua _ -> requireLock s () ["set flush+FUA"]
  WaitIclogForceAndUnlock _ -> requireLock
    (s {held = False, shutdown = shutdownAfterWait s}) () ["wait forced log"]
  _ -> error "unexpanded or unrelated interaction"
  where
    next s' answer labels = let (rest, result) = run s' (k answer) in (labels ++ rest, result)
    requireLock s' answer labels
      | held s = next s' answer labels
      | otherwise = error "iclog interaction without ownership"

main :: IO ()
main = do
  let program = expandLogForce (expandXfs (Range 0 4095) (X.xfsSyncFile True))
      check label ok = if ok then pure () else error label
      has e = elem e . fst
      wanted = run initial program
      active = run (initial {currentState = Active}) program
      reused = run (initial {currentState = Active, reuse = True}) program
      retry = run (initial {currentState = Active, previousState = Syncing}) program
      absent = run (initial {cilResult = Nothing}) program
      zeroLSN = run (initial {cilResult = Just (LogSequence 0), shutdown = True}) program
      noSequence = run (initial {sequenceNumber = CheckpointSequence 0}) program
      failed = run (initial {currentState = Active, forceResult = Left ENOSPC}) program
      stopped = run (initial {shutdownAfterWait = True}) program
  check "WANT_SYNC waits and still requests fallback data flush"
    (has "set flush+FUA" wanted && has "wait forced log" wanted && has "data flush" wanted && snd wanted == Right ())
  check "ACTIVE force sets output suppressing fallback flush"
    (has "force iclog" active && has "wait forced log" active && not (has "data flush" active))
  check "reused buffer changes LSN and avoids waiting on its new use"
    (has "force iclog" reused && not (has "wait forced log" reused || has "data flush" reused))
  check "previous write wait triggers one retry with lock reacquisition"
    (filter (== "wait previous") (fst retry) == ["wait previous"] && has "force iclog" retry && snd retry == Right ())
  check "NULLCOMMITLSN skips log forcing but caller flushes data"
    (not (has "log lock" absent) && has "data flush" absent)
  check "zero LSN is not the no-commit sentinel"
    (has "log lock" zeroLSN && snd zeroLSN == Left EIO && not (has "data flush" zeroLSN))
  check "zero inode sequence skips CIL but caller flushes data"
    (not (has "CIL push" noSequence) && has "data flush" noSequence)
  check "iclog forcing error is converted to EIO without fallback"
    (snd failed == Left EIO && not (has "data flush" failed))
  check "shutdown after wait is observed" (snd stopped == Left EIO)
  check "datasync selection forwarded" (has "datasync sequence" wanted)
  putStrLn "XFS composed log-force witnesses passed: state-dependent flush, retry, buffer reuse and shutdown."
