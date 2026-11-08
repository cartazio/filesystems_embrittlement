{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald
-- Linux fa4ad798f6f681031775266044ba1b0cf3c670bd,
-- fs/xfs/xfs_file.c: xfs_file_fsync (regular-file path, not xfs_dir_fsync).
-- Fixed file/range context; helper implementations remain interactions.
-- Trace hook omitted. ForceLog's Bool result is the log_flushed out-parameter,
-- initially zero; it is not a statement that all writes are durable.
module XfsFsync where

import LinuxResult

data Call a where
  WriteAndWaitRange :: Call Result
  IsShutdown :: Call Bool
  ClearTruncatedFlag :: Call ()
  HasLogItem :: Call Bool
  ForceLog :: Bool -> Call (Result, Bool)
  FlushDataTarget :: Call Result

data Step where
  Returned :: Result -> Step
  Await :: Call a -> (a -> Step) -> Step

xfsSyncFile :: Bool -> Step
xfsSyncFile datasync = Await WriteAndWaitRange $ \written -> case written of
  Left _ -> Returned written
  Right () -> Await IsShutdown $ \shutdown ->
    if shutdown then Returned (Left EIO)
    else Await ClearTruncatedFlag $ \() ->
      Await HasLogItem $ \hasLog ->
        if hasLog then Await (ForceLog datasync) $ \(result, flushed) ->
          case result of
            Left _ -> Returned result
            Right () -> finish flushed
        else finish False
  where
    finish True = Returned (Right ())
    finish False = Await FlushDataTarget Returned
