{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald
-- Linux fa4ad798f6f681031775266044ba1b0cf3c670bd:
-- xfs_inode.c xfs_log_force_inode; xfs_log.c xfs_log_force_seq,
-- xlog_force_lsn, xlog_force_and_check_iclog, xlog_wait_on_iclog.
-- Synchronous, non-null log_flushed pointer, initially false: fsync's use.
-- CIL entry assumes the source assertion requested <= current sequence.
-- CIL push execution, iclog search/force, wait primitives, and lock implementations
-- remain interactions. Trace hooks/statistics are omitted.
module XfsLog where

import FileWriteback
import LinuxResult
import qualified XfsFsync as X

-- xfs_log_cil.c: xlog_cil_force_seq. This traversal holds xc_push_lock;
-- committing-list insertion/removal and commit_lsn publication take that lock.
-- The list read therefore preserves its stable order while the lock is held.
-- Waiting/restarting discards the list but retains commit_lsn, matching the
-- C local initialized before the restart label. This does not assert that all
-- syntactically expressible context/LSN configurations are kernel-reachable.
data CilPC
  = CilPush (Maybe LogSequence)
  | CilLock (Maybe LogSequence)
  | CilReadList (Maybe LogSequence)
  | CilScan (Maybe LogSequence) [CilContext]
  | CilReadSequence (Maybe LogSequence) CilContext [CilContext]
  | CilReadLSN (Maybe LogSequence) CheckpointSequence CilContext [CilContext]
  | CilWait (Maybe LogSequence)
  | CilReadCurrent (Maybe LogSequence)
  | CilReadEmpty (Maybe LogSequence)
  | CilUnlockRetry (Maybe LogSequence)
  | CilUnlockReturn (Maybe LogSequence)
  | CilReturned (Maybe LogSequence)
  deriving (Eq, Ord, Show)

cilStep :: CheckpointSequence -> CilPC -> Program CilPC
cilStep target pc = case pc of
  CilPush selected -> Request (RequestCilPush target) (\() -> Done (CilLock selected))
  CilLock selected -> Request LockCilPush (\() -> Done (CilReadList selected))
  CilReadList selected -> Request ReadCommittingContexts (Done . CilScan selected)
  CilScan selected [] -> Done (CilReadCurrent selected)
  CilScan selected (ctx : rest) -> Request ReadLogShutdown $ \shutdown ->
    Done (if shutdown then CilUnlockReturn (Just (LogSequence 0))
          else CilReadSequence selected ctx rest)
  CilReadSequence selected ctx rest -> Request (ReadContextSequence ctx) $ \sequenceNumber ->
    Done (if sequenceNumber > target then CilScan selected rest
          else CilReadLSN selected sequenceNumber ctx rest)
  CilReadLSN selected sequenceNumber ctx rest -> Request (ReadContextCommitLSN ctx) $ \lsn ->
    Done (if lsn == LogSequence 0 then CilWait selected
          else CilScan (if sequenceNumber == target then Just lsn else selected) rest)
  CilWait selected -> Request WaitCilCommitAndUnlock (\() -> Done (CilPush selected))
  CilReadCurrent selected -> Request ReadCurrentCilSequence $ \current ->
    Done (if current == target then CilReadEmpty selected else CilUnlockReturn selected)
  CilReadEmpty selected -> Request ReadCilEmpty $ \empty ->
    Done (if empty then CilUnlockReturn selected else CilUnlockRetry selected)
  CilUnlockRetry selected -> Request UnlockCilPush (\() -> Done (CilPush selected))
  CilUnlockReturn selected -> Request UnlockCilPush (\() -> Done (CilReturned selected))
  CilReturned _ -> Done pc

forceCilSequence :: CheckpointSequence -> Program (Maybe LogSequence)
forceCilSequence requested =
  (if requested == CheckpointSequence 0 then Request ReadCurrentCilSequence Done
   else Done requested) `andThen` \target ->
    let go (CilReturned selected) = Done selected
        go pc = cilStep target pc `andThen` go
    in go (CilPush Nothing)

expandCilForce :: Program a -> Program a
expandCilForce (Done a) = Done a
expandCilForce (Request (PushCilSequence target) resume) =
  forceCilSequence target `andThen` (expandCilForce . resume)
expandCilForce (Request op resume) = Request op (expandCilForce . resume)

forceInode :: Bool -> Program (Result, Bool)
forceInode datasync = Request ReadInodeLogItem $ \item -> case item of
  Nothing -> Done (Right (), False)
  Just i -> Request (LockInodeLogItem i) $ \() ->
    Request (ReadCommitSequence i datasync) $ \seqno ->
      Request (UnlockInodeLogItem i) $ \() ->
        if seqno == CheckpointSequence 0 then Done (Right (), False)
        else forceSequence seqno

forceSequence :: CheckpointSequence -> Program (Result, Bool)
-- Caller precondition, matching ASSERT(seq != 0): a nonzero checkpoint.
forceSequence seqno = Request (PushCilSequence seqno) $ \lsn -> case lsn of
  Nothing -> Done (Right (), False)
  Just target -> forceLSN target False False `andThen` \(result, flushed) ->
    if result == Left (OtherErrno 11) -- -EAGAIN: exactly one retry
    then forceLSN target True flushed
    else Done (result, flushed)

forceLSN :: LogSequence -> Bool -> Bool -> Program (Result, Bool)
forceLSN target alreadySlept flushed = Request LockIclogs $ \() ->
  Request ReadLogShutdown $ \shutdown ->
    if shutdown then unlock (Left EIO) flushed
    else Request (FindIclog target) $ \found -> case found of
      Nothing -> unlock (Right ()) flushed
      Just iclog -> Request (ReadIclogState iclog) $ \state -> case state of
        Active ->
          (if alreadySlept then Done False
           else Request (ReadPreviousIclog iclog) $ \previous ->
             Request (ReadIclogState previous) $ \prior ->
               if prior == WantSync || prior == Syncing
               then Request (WaitPreviousWriteAndUnlock previous) $ \() -> Done True
               else Done False) `andThen` \slept ->
            if slept then Done (Left (OtherErrno 11), flushed)
            else forceAndCheck iclog `andThen` \(result, completed) -> case result of
              Left _ -> unlock (Left EIO) flushed
              Right () -> if completed then unlock (Right ()) True
                          else finish iclog True
        WantSync -> Request (SetIclogFlushFua iclog) $ \() -> finish iclog flushed
        _ -> finish iclog flushed
  where
    unlock result flag = Request UnlockIclogs $ \() -> Done (result, flag)
    finish iclog flag = waitOnIclog iclog `andThen` \result -> Done (result, flag)

-- The completion test is identity/version-sensitive: forcing may release the
-- lock and permit this same buffer to complete and be reused under a new LSN.
forceAndCheck :: Iclog -> Program (Result, Bool)
forceAndCheck iclog = Request (ReadIclogLSN iclog) $ \old ->
  Request (ForceIclog iclog) $ \result -> case result of
    Left _ -> Done (result, False)
    Right () -> Request (ReadIclogLSN iclog) $ \new -> Done (Right (), new /= old)

waitOnIclog :: Iclog -> Program Result
waitOnIclog iclog = Request ReadLogShutdown $ \shutdown ->
  (if shutdown then Request UnlockIclogs Done
   else Request (ReadIclogState iclog) $ \state ->
     if state == Active || state == Dirty then Request UnlockIclogs Done
     else Request (WaitIclogForceAndUnlock iclog) Done) `andThen` \() ->
       Request ReadLogShutdown $ \nowShutdown ->
         Done (if nowShutdown then Left EIO else Right ())

expandLogForce :: Program a -> Program a
expandLogForce (Done a) = Done a
expandLogForce (Request (XfsCall (X.ForceLog datasync)) resume) =
  forceInode datasync `andThen` (expandLogForce . resume)
expandLogForce (Request op resume) = Request op (expandLogForce . resume)
