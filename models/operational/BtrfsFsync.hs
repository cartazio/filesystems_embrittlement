{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald
-- fs/btrfs/file.c btrfs_sync_file at fa4ad798f6f681031775266044ba1b0cf3c670bd.
-- Caller control semantics. Helpers remain typed interactions, not atomicity
-- claims. All range operations cover [0,LLONG_MAX], ordered length 2^63.
-- datasync only affects omitted trace hooks. Context/list assertions assumed.
module BtrfsFsync where

import LinuxResult
import Data.Word (Word64)

newtype Transaction = Transaction Word64 deriving (Eq,Ord,Show)
data Call a where
  IsDioWriteStub :: Call Bool
  ClearJournalInfo :: Call ()
  InitLogContext :: Call ()
  StartOrderedOps :: Call Result
  LockInodeAndMmap :: Bool -> Call () -- True: inode already held; mmap only
  UnlockInodeAndMmap :: Bool -> Call ()
  NeedsFullSync :: Call Bool
  IsZoned :: Call Bool
  WaitOrderedRange :: Call Result
  ClearCowWriteError :: Call ()
  GetOrderedExtentsForLogging :: Call ()
  WaitMappingWriteback :: Call Result
  TestAndClearCowWriteError :: Call Bool
  SkipInodeLogging :: Call Bool
  ClearNeedsFullSync :: Call ()
  InitScratch :: Call ()
  StartTransaction :: Call (Either Errno Transaction)
  MarkInFsync :: Transaction -> Call ()
  LogDentrySafe :: Transaction -> Call Int -- 0, NO_LOG_SYNC=256, negative/fallback
  ReleaseScratchIfPresent :: Call () -- free, then set ctx.scratch_eb=NULL
  ReleaseLogExtents :: Call ()
  EndTransaction :: Transaction -> Call Result
  SyncLog :: Transaction -> Call Result
  AttachTransactionBarrier :: Call (Either Errno Transaction)
  CommitTransaction :: Transaction -> Call Result
  FreeScratch :: Call () -- unconditional final free; NULL allowed
  CheckAndAdvanceWritebackError :: Call Result

data Step where
  Returned :: Result -> Step
  Await :: Call a -> (a -> Step) -> Step

btrfsSyncFile :: Step
btrfsSyncFile = Await IsDioWriteStub $ \skip ->
  let begin = Await InitLogContext $ \() -> Await StartOrderedOps $ \r ->
        onSuccess r $ Await (LockInodeAndMmap skip) $ \() ->
          Await StartOrderedOps $ \second -> case second of
            Left _ -> Await (UnlockInodeAndMmap skip) (\() -> finish second)
            Right () -> Await NeedsFullSync $ \full ->
              if full then waitFull skip full
              else Await IsZoned $ \zoned ->
                if zoned then waitFull skip full else waitFast skip full
  in if skip then Await ClearJournalInfo (\() -> begin) else begin
  where
    finish r = Await FreeScratch $ \() ->
      Await CheckAndAdvanceWritebackError $ \observed -> Returned (firstError r observed)
    onSuccess r continuation = case r of Left _ -> finish r; Right () -> continuation
    release skip r = Await ReleaseLogExtents $ \() ->
      Await (UnlockInodeAndMmap skip) (\() -> finish r)
    waitFull skip full = Await WaitOrderedRange $ \r ->
      Await ClearCowWriteError (\() -> afterWait skip full r)
    waitFast skip full = Await GetOrderedExtentsForLogging $ \() ->
      Await WaitMappingWriteback $ \r -> case r of
        Left _ -> release skip r
        Right () -> Await TestAndClearCowWriteError $ \cowError ->
          if cowError then Await WaitOrderedRange (afterWait skip full)
          else afterWait skip full (Right ())
    afterWait skip full r = case r of
      Left _ -> release skip r
      Right () -> Await SkipInodeLogging $ \skipLog ->
        if skipLog then Await ClearNeedsFullSync (\() -> release skip (Right ()))
        else Await InitScratch $ \() -> Await StartTransaction $ \started -> case started of
          Left err -> release skip (Left err)
          Right trans -> Await (MarkInFsync trans) $ \() ->
            Await (LogDentrySafe trans) $ \logged ->
              Await ReleaseScratchIfPresent $ \() -> Await ReleaseLogExtents $ \() ->
                Await (UnlockInodeAndMmap skip) $ \() ->
                  if logged == 256 then Await (EndTransaction trans) finish
                  else if logged == 0 then Await (SyncLog trans) $ \synced -> case synced of
                    Right () -> Await (EndTransaction trans) finish
                    Left _ -> fallback full trans
                  else fallback full trans
    fallback True trans = Await (CommitTransaction trans) finish
    fallback False trans = Await (EndTransaction trans) $ \ended ->
      onSuccess ended $ Await WaitOrderedRange $ \waited ->
        onSuccess waited $ Await AttachTransactionBarrier $ \attached -> case attached of
          Left (OtherErrno 2) -> finish (Right ()) -- -ENOENT: already committed
          Left err -> finish (Left err)
          Right trans' -> Await (CommitTransaction trans') finish
