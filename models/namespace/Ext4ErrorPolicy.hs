-- Author: Carter Schonwald
-- Control-flow meaning of ext4_handle_error, fs/ext4/super.c:707-760,
-- Linux fa4ad798f6f681031775266044ba1b0cf3c670bd.
-- Queries/effects remain abstract. This is not an atomic snapshot operation:
-- the ambient m supplies interference, failure and non-returning behavior.
module Ext4ErrorPolicy where

import Control.Monad (unless, when)
import Data.Maybe (isJust)
import Data.Void (Void, absurd)

-- ext4.h:2439-2456. These queries are ordered observations, not an assertion
-- that both flags were read in one coherent snapshot. Shared flag storage is
-- supplied by their interpretation.
data EmergencyFailure = ShutdownEIO | EmergencyEROFS
  deriving (Eq, Show)

data EmergencyQueries m filesystem = EmergencyQueries
  { forcedShutdown :: filesystem -> m Bool
  , emergencyReadOnlyFlag :: filesystem -> m Bool
  }

queryEmergencyState
  :: Monad m
  => EmergencyQueries m filesystem -> filesystem -> m (Maybe EmergencyFailure)
queryEmergencyState queries filesystem = do
  shutdown <- forcedShutdown queries filesystem
  if shutdown then pure (Just ShutdownEIO) else do
    readOnly <- emergencyReadOnlyFlag queries filesystem
    pure (if readOnly then Just EmergencyEROFS else Nothing)

-- 'error' here is a positive error number, as passed to ext4_handle_error.
-- Diagnostics carry the original error context through the interpreter;
-- details of printk formatting and source-location strings are abstracted.
-- abortJournal receives that positive error; its JBD2 interpretation passes
-- the negated errno, matching jbd2_journal_abort(journal, -error) in the source.
data Operations m filesystem journal error = Operations
  { currentJournal :: filesystem -> m (Maybe journal)
  , continueOnError :: filesystem -> m Bool
  , markFilesystemError :: filesystem -> m ()
  , warnOnError :: filesystem -> m Bool
  , warnOnce :: m ()
  , emergencyQueries :: EmergencyQueries m filesystem
  , abortJournal :: journal -> error -> m ()
  , deviceReadOnly :: filesystem -> m Bool
  , saveErrorInformation :: filesystem -> error -> m ()
  , journalBeingDestroyed :: filesystem -> m Bool
  , scheduleSuperblockUpdate :: filesystem -> m ()
  , commitSuperblock :: filesystem -> m ()
  , panicOnError :: filesystem -> m Bool
  , systemGoingDown :: m Bool
  , panicFilesystem :: filesystem -> m Void
  , announceReadOnly :: filesystem -> m ()
  , setEmergencyReadOnly :: filesystem -> m ()
  }

handleError
  :: Monad m
  => Operations m filesystem journal error
  -> filesystem
  -> Bool                         -- force_ro from the caller
  -> error
  -> m ()
handleError ops filesystem forceReadOnly err = do
  journal <- currentJournal ops filesystem
  keepRunning <- if forceReadOnly
    then pure False
    else continueOnError ops filesystem
  markFilesystemError ops filesystem
  warning <- warnOnError ops filesystem
  when warning (warnOnce ops)
  unless keepRunning $ do
    alreadyReadOnly <- emergencyReadOnlyFlag (emergencyQueries ops) filesystem
    unless alreadyReadOnly $ case journal of
      Nothing -> pure ()
      Just j -> abortJournal ops j err
  readOnlyDevice <- deviceReadOnly ops filesystem
  unless readOnlyDevice $ do
    saveErrorInformation ops filesystem err
    defer <- if keepRunning then case journal of
      Nothing -> pure False
      Just _ -> not <$> journalBeingDestroyed ops filesystem
      else pure False
    if defer
      then scheduleSuperblockUpdate ops filesystem
      else commitSuperblock ops filesystem
  shouldPanic <- panicOnError ops filesystem
  when shouldPanic $ do
    shuttingDown <- systemGoingDown ops
    unless shuttingDown (absurd <$> panicFilesystem ops filesystem)
  -- This is a fresh query, not the earlier answer cached across effects.
  alreadyReadOnly <- emergencyReadOnlyFlag (emergencyQueries ops) filesystem
  unless (alreadyReadOnly || keepRunning) $ do
    announceReadOnly ops filesystem
    setEmergencyReadOnly ops filesystem

-- __ext4_std_error, fs/ext4/super.c:969-993 at the same source pin.
-- Integer errno values follow the C convention here: failures are negative.
-- Named constants are parameters so this account doesn't invent ABI numbers.
data StandardErrorOperations m filesystem journal = StandardErrorOperations
  { policy :: Operations m filesystem journal Int
  , negativeEROFS :: Int
  , negativeEFSCORRUPTED :: Int
  , currentHandlePresent :: m Bool
  , superblockReadOnly :: filesystem -> m Bool
  , printErrorIfRateAllows :: filesystem -> Int -> m ()
  , reportMetadataError :: filesystem -> Int -> m ()
  }

standardError
  :: Monad m
  => StandardErrorOperations m filesystem journal
  -> filesystem
  -> Int
  -> m ()
standardError ops filesystem errno = do
  emergency <- queryEmergencyState (emergencyQueries (policy ops)) filesystem
  unless (isJust emergency) $ do
    suppress <- if errno == negativeEROFS ops
      then do
        hasHandle <- currentHandlePresent ops
        if hasHandle then pure False else superblockReadOnly ops filesystem
      else pure False
    unless suppress $ do
      printErrorIfRateAllows ops filesystem errno
      let reported = if errno == 0
            then negativeEFSCORRUPTED ops
            else negate (abs errno)
      reportMetadataError ops filesystem reported
      handleError (policy ops) filesystem False (negate errno)
