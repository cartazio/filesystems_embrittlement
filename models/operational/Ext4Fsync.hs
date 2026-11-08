{-# LANGUAGE GADTs #-}

-- Author: Carter Schonwald
-- Source: Linux fa4ad798f6f681031775266044ba1b0cf3c670bd,
-- fs/ext4/fsync.c:128-176, ext4_sync_file.
-- One fixed file/range/datasync invocation. No filesystem state is invented here.
-- Each Await suspends at a call or state query; its implementation is unresolved.
-- Trace hooks, unlikely, and lock assertion are omitted. Assumes assertion holds.
-- Calls may have effects even when their result is discarded by error precedence.
module Ext4Fsync where

data Errno = EIO | ENOSPC | EROFS | ENOMEM | OtherErrno Int
  deriving (Eq, Show)

type Result = Either Errno ()

data Call a where
  EmergencyState :: Call Result
  ReadOnlyMount :: Call Bool
  WriteAndWaitRange :: Call Result
  HasJournal :: Call Bool
  SyncWithoutJournal :: Call (Result, Bool)
  SyncJournal :: Call (Result, Bool)
  IssueFlush :: Call Result
  CheckAndAdvanceWritebackError :: Call Result

data Step where
  Returned :: Result -> Step
  Await :: Call a -> (a -> Step) -> Step

-- Preserve the earlier error while still allowing the later operation to run.
firstError :: Result -> Result -> Result
firstError earlier later = case earlier of
  Left _ -> earlier
  Right () -> later

ext4SyncFile :: Step
ext4SyncFile = Await EmergencyState $ \emergency ->
  case emergency of
    Left _ -> Returned emergency                         -- lines 134-136
    Right () -> Await ReadOnlyMount $ \readOnly ->
      if readOnly then finish (Right ())                 -- lines 142-143
      else Await WriteAndWaitRange $ \writeback ->
        case writeback of
          Left _ -> finish writeback                     -- lines 145-147
          Right () -> Await HasJournal $ \journal ->
            if journal then Await SyncJournal issueFlush -- line 162
            else Await SyncWithoutJournal issueFlush     -- lines 149-154
  where
    issueFlush (ret, needsBarrier) =                      -- lines 164-169
      if needsBarrier
      then Await IssueFlush $ \err -> finish (firstError ret err)
      else finish ret
    finish ret = Await CheckAndAdvanceWritebackError $ \err ->
      Returned (firstError ret err)                      -- lines 170-175

callName :: Call a -> String
callName call = case call of
  EmergencyState -> "ext4_emergency_state"
  ReadOnlyMount -> "sb_rdonly"
  WriteAndWaitRange -> "file_write_and_wait_range"
  HasJournal -> "s_journal != NULL"
  SyncWithoutJournal -> "ext4_fsync_nojournal"
  SyncJournal -> "ext4_fsync_journal"
  IssueFlush -> "blkdev_issue_flush"
  CheckAndAdvanceWritebackError -> "file_check_and_advance_wb_err"
