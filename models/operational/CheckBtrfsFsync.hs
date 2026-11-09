{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald
-- Supplied helper responses check caller branches, not helper feasibility.
module Main where
import BtrfsFsync
import LinuxResult
import Control.Monad (unless)

data Env = Env {startResult :: Result, full :: Bool,zoned :: Bool,logResult :: Int,syncResult :: Result,
                attach :: Either Errno Transaction,observed :: Result}

run :: Env -> Step -> ([String],Result)
run _ (Returned r) = ([],r)
run env (Await op k) = case op of
  IsDioWriteStub -> next "stub?" False
  ClearJournalInfo -> next "clear journal" ()
  InitLogContext -> next "init context" ()
  StartOrderedOps -> next "start ordered" (startResult env)
  LockInodeAndMmap _ -> next "lock" ()
  UnlockInodeAndMmap _ -> next "unlock" ()
  NeedsFullSync -> next "full?" (full env)
  IsZoned -> next "zoned?" (zoned env)
  WaitOrderedRange -> next "wait ordered" (Right ())
  ClearCowWriteError -> next "clear cow error" ()
  GetOrderedExtentsForLogging -> next "get extents" ()
  WaitMappingWriteback -> next "wait mapping" (Right ())
  TestAndClearCowWriteError -> next "test clear cow" False
  SkipInodeLogging -> next "skip log?" False
  ClearNeedsFullSync -> next "clear full" ()
  InitScratch -> next "init scratch" ()
  StartTransaction -> next "start transaction" (Right (Transaction 1))
  MarkInFsync _ -> next "mark fsync" ()
  LogDentrySafe _ -> next "log" (logResult env)
  ReleaseScratchIfPresent -> next "release scratch" ()
  ReleaseLogExtents -> next "release extents" ()
  EndTransaction _ -> next "end transaction" (Right ())
  SyncLog _ -> next "sync log" (syncResult env)
  AttachTransactionBarrier -> next "attach" (attach env)
  CommitTransaction _ -> next "commit" (Right ())
  FreeScratch -> next "free scratch" ()
  CheckAndAdvanceWritebackError -> next "observe error" (observed env)
  where next label answer = let (trace,r) = run env (k answer) in (label:trace,r)

main :: IO ()
main = do
  let base = Env (Right ()) False False 0 (Right ()) (Right (Transaction 2)) (Right ())
      check label ok = unless ok (error label)
      (zt,zr) = run (base {zoned=True,logResult= -5}) btrfsSyncFile
      (ft,fr) = run (base {full=True,logResult= -5}) btrfsSyncFile
      (nt,nr) = run (base {syncResult=Left EIO,attach=Left (OtherErrno 2)}) btrfsSyncFile
      (et,er) = run (base {logResult=256,observed=Left ENOSPC}) btrfsSyncFile
      (early,earlyResult) = run (base {startResult=Left ENOMEM,observed=Left EIO}) btrfsSyncFile
  check "early submission failure still observes cursor, preserving earlier error"
    (earlyResult == Left ENOMEM && last early == "observe error" && not ("lock" `elem` early))
  check "zoned wait does not imply full-sync fallback"
    (length (filter (== "wait ordered") zt) == 2 && "attach" `elem` zt && zr == Right ())
  check "full-sync fallback commits existing handle"
    (length (filter (== "wait ordered") ft) == 1 && not ("attach" `elem` ft) && fr == Right ())
  check "failed log sync can be recovered by already-committed barrier result"
    (nr == Right () && "attach" `elem` nt && not ("commit" `elem` nt))
  check "no-log-sync still ends transaction and observes errors"
    (er == Left ENOSPC && "end transaction" `elem` et && not ("sync log" `elem` et)
      && last et == "observe error")
  putStrLn "Btrfs caller witnesses passed: zoned/full distinction, fallback, ENOENT, final error observation."
