{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald
-- Linux fa4ad798f6f681031775266044ba1b0cf3c670bd:
-- blkdev_issue_flush -> submit_bio_wait -> bio_await (no custom submitter).
-- Fresh stack objects remain live through the completion wait. SubmitBio may
-- invoke bio_wait_end_io before returning. WaitBioCompletion must consume a
-- completed notification before resuming; hang-check timeouts do not return an
-- I/O error or abandon the wait. Submission/queue/completion primitives remain
-- explicit interactions, not one atomic device operation.
module BioFlush where

import FileWriteback
import qualified BlockFlush as B
import qualified Ext4Fsync as E
import qualified XfsFsync as X
import LinuxResult

data FlushPC = InitBio Device | InitCompletion Bio
  | InstallPrivate Bio Completion | InstallCallback Bio Completion
  | SetSync Bio Completion | Submit Bio Completion | Wait Bio Completion
  | ReadStatus Bio | FlushReturned B.Status
  deriving (Eq, Ord, Show)

flushStep :: FlushPC -> Program FlushPC
flushStep pc = case pc of
  InitBio dev -> Request (InitializeFlushBio dev) (Done . InitCompletion)
  InitCompletion bio -> Request (InitializeBioCompletion bio) (Done . InstallPrivate bio)
  InstallPrivate bio completion -> Request (SetBioPrivateCompletion bio completion)
    (\() -> Done (InstallCallback bio completion))
  InstallCallback bio completion -> Request (SetBioWaitCallback bio)
    (\() -> Done (SetSync bio completion))
  SetSync bio completion -> Request (SetBioSynchronous bio) (\() -> Done (Submit bio completion))
  Submit bio completion -> Request (SubmitBio bio) (\() -> Done (Wait bio completion))
  Wait bio completion -> Request (WaitBioCompletion completion) (\() -> Done (ReadStatus bio))
  ReadStatus bio -> Request (ReadBioStatus bio) (Done . FlushReturned)
  FlushReturned _ -> Done pc

issueFlush :: Device -> Program Result
issueFlush dev = go (InitBio dev)
  where
    go (FlushReturned status) = Done (B.statusResult status)
    go pc = flushStep pc `andThen` go

expandDeviceFlush :: Program a -> Program a
expandDeviceFlush (Done a) = Done a
expandDeviceFlush (Request (Ext4Call E.IssueFlush) resume) =
  Request Ext4FilesystemDevice $ \dev -> issueFlush dev `andThen` (expandDeviceFlush . resume)
expandDeviceFlush (Request (XfsCall X.FlushDataTarget) resume) =
  Request XfsFileDataDevice $ \dev -> issueFlush dev `andThen` (expandDeviceFlush . resume)
expandDeviceFlush (Request op resume) = Request op (expandDeviceFlush . resume)
