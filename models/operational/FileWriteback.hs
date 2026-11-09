{-# LANGUAGE GADTs #-}

-- Author: Carter Schonwald
-- Linux fa4ad798f6f681031775266044ba1b0cf3c670bd: mm/filemap.c,
-- file_write_and_wait_range. Helper bodies remain explicit interactions.
-- This defines call composition, not an atomic writeback implementation.
module FileWriteback where

import Data.Int (Int64)
import Data.Bits (shiftR)
import Data.Word (Word32, Word64)
import qualified Ext4Fsync as E
import qualified XfsFsync as X
import qualified BtrfsFsync as T
import qualified Errseq as ES
import qualified BlockFlush as B

data Range = Range { start :: Int64, end :: Int64 } deriving (Eq, Show)

newtype Folio = Folio Word64 deriving (Eq, Ord, Show)
newtype Waiter = Waiter Word64 deriving (Eq, Ord, Show)
newtype InodeLogItem = InodeLogItem Word64 deriving (Eq, Ord, Show)
newtype CheckpointSequence = CheckpointSequence Word64 deriving (Eq, Ord, Show)
newtype LogSequence = LogSequence Word64 deriving (Eq, Ord, Show)
newtype Iclog = Iclog Word64 deriving (Eq, Ord, Show)
newtype CilContext = CilContext Word64 deriving (Eq, Ord, Show)
newtype Device = Device Word64 deriving (Eq, Ord, Show)
newtype Bio = Bio Word64 deriving (Eq, Ord, Show)
newtype Completion = Completion Word64 deriving (Eq, Ord, Show)
newtype OrderedExtent = OrderedExtent Word64 deriving (Eq, Ord, Show)
newtype RunningTransaction = RunningTransaction Word64 deriving (Eq, Ord, Show)
data OrderedLock = InodeAccountingLock | OrderedTreeLock | TransactionLock
  | RootExtentLock | OrderedRootsLock deriving (Eq, Ord, Show)
data OrderedCleanupBit = DelallocNew | Defrag deriving (Eq, Ord, Show)
data MappingErrorFlag = MappingEIO | MappingENOSPC deriving (Eq, Ord, Show)
data IclogState = Active | WantSync | Syncing | DoneSync | Callback | Dirty
  deriving (Eq, Ord, Show)

data WaitPC = AcquireQueue | MarkWaiters | TestBit | EnqueueWaiter
  | SelfNotify | ReleaseQueue | PrepareSleep | PollNotification | Schedule
  | RestoreRunning | CheckMembership | AcquireCleanup | RemoveWaiter
  | ReleaseCleanup | WaitReturned
  deriving (Eq, Ord, Show)

-- Byte-to-page translation is supplied from the target kernel configuration.
-- This keeps PAGE_SHIFT and pgoff_t width out of an assumed host ABI.
data PageRange = PageRange { firstPage :: Word64, lastPage :: Word64 }
  deriving (Eq, Show)

pageRange :: Int -> Range -> PageRange
pageRange pageShift range = PageRange
  (fromIntegral (start range `shiftR` pageShift))
  (fromIntegral (end range `shiftR` pageShift))

data Op a where
  NeedsWriteback :: Op Bool
  ReadMappingPageCount :: Op Word64
  SubmitRange :: Range -> Op E.Result
  WaitRange :: Range -> Op ()
  SelectWritebackBatch :: PageRange -> Op (Word64, [Folio])
  WaitFolio :: Folio -> Op ()
  ReadWritebackBit :: Folio -> Op Bool
  SharedWritebackWait :: Folio -> Op ()
  -- Fresh stack-local wait entry: not enqueued, WOKEN clear, current task.
  NewSharedWaiter :: Folio -> Op Waiter
  LockWaitQueue :: Folio -> Op ()
  UnlockWaitQueue :: Folio -> Op ()
  SetFolioWaiters :: Folio -> Op ()
  EnqueueShared :: Waiter -> Op ()
  SetOwnNotification :: Waiter -> Op ()
  SetUninterruptible :: Waiter -> Op ()
  ReadNotificationAcquire :: Waiter -> Op Bool
  IOSchedule :: Waiter -> Op ()
  SetRunning :: Waiter -> Op ()
  IsEnqueuedCareful :: Waiter -> Op Bool
  RemoveShared :: Waiter -> Op ()
  ReleaseBatch :: [Folio] -> Op ()
  CondResched :: Op ()
  ObserveError :: Op E.Result
  RecordMappingError :: ES.ErrorCode -> Op ()
  MappingHasHost :: Op Bool
  ReadSuperblockError :: Op Word32
  CompareExchangeSuperblockError :: Word32 -> Word32 -> Op Word32
  SetLegacyEIO :: Op ()
  SetLegacyENOSPC :: Op ()
  ReadCursor :: Op Word32
  WriteCursor :: Word32 -> Op ()
  ReadErrorWord :: Op Word32
  CompareExchangeError :: Word32 -> Word32 -> Op Word32
  LockFile :: Op ()
  UnlockFile :: Op ()
  ClearLegacyEIO :: Op ()
  ClearLegacyENOSPC :: Op ()
  ReadMappingErrorFlag :: MappingErrorFlag -> Op Bool
  TestClearMappingErrorFlag :: MappingErrorFlag -> Op Bool
  Ext4Call :: E.Call a -> Op a
  XfsCall :: X.Call a -> Op a
  BtrfsCall :: T.Call a -> Op a
  StartBlockPlug :: Op ()
  FinishBlockPlug :: Op ()
  BtrfsFdatawrite :: Range -> Op E.Result
  MappingFdatawait :: Range -> Op E.Result
  LookupFirstOrdered :: Word64 -> Op (Maybe OrderedExtent)
  ReadOrderedBounds :: OrderedExtent -> Op (Word64,Word64)
  ReadOrderedDirect :: OrderedExtent -> Op Bool
  MappingFdatawrite :: Range -> Op E.Result
  WaitOrderedComplete :: OrderedExtent -> Op ()
  ReadOrderedIOError :: OrderedExtent -> Op Bool
  PutOrderedExtent :: OrderedExtent -> Op ()
  TestSetOrderedIOError :: OrderedExtent -> Op Bool
  ReadOrderedBytesLeft :: OrderedExtent -> Op Word64
  WriteOrderedBytesLeft :: OrderedExtent -> Word64 -> Op ()
  ReportOrderedAccountingError :: OrderedExtent -> Word64 -> Op ()
  SetOrderedIODone :: OrderedExtent -> Op ()
  ConditionalWakeOrdered :: OrderedExtent -> Op ()
  GetOrderedExtent :: OrderedExtent -> Op ()
  ReadOrderedNoCow :: OrderedExtent -> Op Bool
  SetInodeCowWriteError :: Op ()
  QueueOrderedWorker :: OrderedExtent -> Op ()
  ReadOrderedPrealloc :: OrderedExtent -> Op Bool
  ClearOrderedExtentBits :: OrderedExtent -> [OrderedCleanupBit] -> Op ()
  DropOrderedExtentMaps :: OrderedExtent -> Op ()
  ReadDiscardSync :: Op Bool
  DiscardOrderedStorage :: OrderedExtent -> Op E.Result
  FreeOrderedReservation :: OrderedExtent -> Op ()
  FreeOrderedQgroupReservation :: OrderedExtent -> Op ()
  CleanupOrderedBiocs :: OrderedExtent -> Op ()
  LockOrderedObject :: OrderedLock -> Op ()
  UnlockOrderedObject :: OrderedLock -> Op ()
  DecrementOutstandingExtents :: Op ()
  IsTreeRoot :: Op Bool
  ReadOrderedEncoded :: OrderedExtent -> Op Bool
  ReadOrderedDiskBytes :: OrderedExtent -> Op Word64
  ReleaseDelallocMetadata :: Word64 -> Bool -> Op ()
  SubtractOrderedBytes :: Word64 -> Op ()
  EraseOrderedTreeEntry :: OrderedExtent -> Op ()
  ClearOrderedTreeNode :: OrderedExtent -> Op ()
  ClearOrderedLastIfMatching :: OrderedExtent -> Op ()
  SetOrderedComplete :: OrderedExtent -> Op ()
  ReadOrderedComplete :: OrderedExtent -> Op Bool
  UnlinkOrderedLogEntry :: OrderedExtent -> Op ()
  SetOrderedLogged :: OrderedExtent -> Op ()
  SetOrderedPending :: OrderedExtent -> Op ()
  IncrementPendingOrdered :: RunningTransaction -> Op ()
  TestClearOrderedPending :: OrderedExtent -> Op Bool
  ReadRunningTransaction :: Op (Maybe RunningTransaction)
  GetRunningTransaction :: RunningTransaction -> Op ()
  DecrementPendingOrdered :: RunningTransaction -> Op Bool
  WakePendingOrdered :: RunningTransaction -> Op ()
  PutRunningTransaction :: RunningTransaction -> Op ()
  RemoveRootExtentEntry :: OrderedExtent -> Op ()
  DecrementRootOrderedCount :: Op ()
  ReadRootOrderedCount :: Op Word64
  RemoveOrderedRoot :: Op ()
  WakeOrderedWaiters :: OrderedExtent -> Op ()
  ReadInodeLogItem :: Op (Maybe InodeLogItem)
  LockInodeLogItem :: InodeLogItem -> Op ()
  UnlockInodeLogItem :: InodeLogItem -> Op ()
  ReadCommitSequence :: InodeLogItem -> Bool -> Op CheckpointSequence
  -- Nothing = NULLCOMMITLSN (~0), NOT zero. Just (LogSequence 0) is retained.
  PushCilSequence :: CheckpointSequence -> Op (Maybe LogSequence)
  RequestCilPush :: CheckpointSequence -> Op ()
  LockCilPush :: Op ()
  UnlockCilPush :: Op ()
  ReadCommittingContexts :: Op [CilContext]
  ReadContextSequence :: CilContext -> Op CheckpointSequence
  ReadContextCommitLSN :: CilContext -> Op LogSequence
  ReadCurrentCilSequence :: Op CheckpointSequence
  ReadCilEmpty :: Op Bool
  WaitCilCommitAndUnlock :: Op ()
  LockIclogs :: Op ()
  UnlockIclogs :: Op ()
  ReadLogShutdown :: Op Bool
  FindIclog :: LogSequence -> Op (Maybe Iclog)
  ReadIclogState :: Iclog -> Op IclogState
  ReadPreviousIclog :: Iclog -> Op Iclog
  WaitPreviousWriteAndUnlock :: Iclog -> Op ()
  ReadIclogLSN :: Iclog -> Op LogSequence
  -- xlog_force_iclog: releases/reacquires the iclog lock internally.
  ForceIclog :: Iclog -> Op E.Result
  SetIclogFlushFua :: Iclog -> Op ()
  WaitIclogForceAndUnlock :: Iclog -> Op ()
  Ext4FilesystemDevice :: Op Device
  XfsFileDataDevice :: Op Device
  -- Stack-local bio_init: WRITE|PREFLUSH, no data, initial status OK.
  InitializeFlushBio :: Device -> Op Bio
  InitializeBioCompletion :: Bio -> Op Completion
  SetBioPrivateCompletion :: Bio -> Completion -> Op ()
  SetBioWaitCallback :: Bio -> Op ()
  SetBioSynchronous :: Bio -> Op ()
  SubmitBio :: Bio -> Op ()
  WaitBioCompletion :: Completion -> Op ()
  ReadBioStatus :: Bio -> Op B.Status

-- Instantiate the same errseq component at either storage location. Its
-- debugging return is discarded by mapping_set_error.
setSequenceStep :: Op Word32 -> (Word32 -> Word32 -> Op Word32)
  -> ES.SetPC -> Program ES.SetPC
setSequenceStep readWord cas pc = case pc of
  ES.SetRead _ -> Request readWord $ \actual -> Done (snd (ES.stepSet actual pc))
  ES.SetCAS _ old new -> Request (cas old new) $ \actual -> Done (snd (ES.stepSet actual pc))
  ES.SetDone _ -> Done pc

data PublishPC = MappingSequence ES.SetPC | PublicationHost
  | SuperSequence ES.SetPC | LegacyFlag | PublicationComplete
  deriving (Eq, Ord, Show)

publicationStep :: ES.ErrorCode -> PublishPC -> Program PublishPC
publicationStep code pc = case pc of
  MappingSequence (ES.SetDone _) -> Done PublicationHost
  MappingSequence micro ->
    setSequenceStep ReadErrorWord CompareExchangeError micro `andThen` (Done . MappingSequence)
  PublicationHost -> Request MappingHasHost $ \host ->
    Done (if host then SuperSequence (ES.startSet code) else LegacyFlag)
  SuperSequence (ES.SetDone _) -> Done LegacyFlag
  SuperSequence micro ->
    setSequenceStep ReadSuperblockError CompareExchangeSuperblockError micro `andThen` (Done . SuperSequence)
  LegacyFlag -> Request (if ES.errorNumber code == 28 then SetLegacyENOSPC else SetLegacyEIO)
    (\() -> Done PublicationComplete)
  PublicationComplete -> Done PublicationComplete

-- include/linux/pagemap.h: mapping_set_error, nonzero error branch.
-- Three distinct publications: mapping errseq, optional superblock errseq,
-- then the legacy flag. An observer can run between them.
recordMappingError :: ES.ErrorCode -> Program ()
recordMappingError code = go (MappingSequence (ES.startSet code))
  where
    go PublicationComplete = Done ()
    go pc = publicationStep code pc `andThen` go

expandErrorRecording :: Program a -> Program a
expandErrorRecording (Done a) = Done a
expandErrorRecording (Request (RecordMappingError code) resume) =
  recordMappingError code `andThen` (expandErrorRecording . resume)
expandErrorRecording (Request op resume) = Request op (expandErrorRecording . resume)

-- PG_writeback, SHARED, TASK_UNINTERRUPTIBLE branch of
-- folio_wait_bit_common plus finish_wait. Each rule exposes one interaction.
-- WQ_FLAG_DONE is irrelevant to this nonexclusive branch; notification is
-- WQ_FLAG_WOKEN. Queue identity is supplied by the folio's hashed wait queue.
waitStep :: Folio -> Waiter -> WaitPC -> Program WaitPC
waitStep f w pc = case pc of
  AcquireQueue -> unit (LockWaitQueue f) MarkWaiters
  MarkWaiters -> unit (SetFolioWaiters f) TestBit
  TestBit -> Request (ReadWritebackBit f) $ \active ->
    Done (if active then EnqueueWaiter else SelfNotify)
  EnqueueWaiter -> unit (EnqueueShared w) ReleaseQueue
  SelfNotify -> unit (SetOwnNotification w) ReleaseQueue
  ReleaseQueue -> unit (UnlockWaitQueue f) PrepareSleep
  PrepareSleep -> unit (SetUninterruptible w) PollNotification
  PollNotification -> Request (ReadNotificationAcquire w) $ \woken ->
    Done (if woken then RestoreRunning else Schedule)
  Schedule -> unit (IOSchedule w) PrepareSleep
  RestoreRunning -> unit (SetRunning w) CheckMembership
  CheckMembership -> Request (IsEnqueuedCareful w) $ \enqueued ->
    Done (if enqueued then AcquireCleanup else WaitReturned)
  AcquireCleanup -> unit (LockWaitQueue f) RemoveWaiter
  RemoveWaiter -> unit (RemoveShared w) ReleaseCleanup
  ReleaseCleanup -> unit (UnlockWaitQueue f) WaitReturned
  WaitReturned -> Done WaitReturned
  where unit op next = Request op (\() -> Done next)

sharedWait :: Folio -> Program ()
sharedWait f = Request (NewSharedWaiter f) $ \w ->
  let go WaitReturned = Done ()
      go pc = waitStep f w pc `andThen` go
  in go AcquireQueue

expandSharedWaiting :: Program a -> Program a
expandSharedWaiting (Done a) = Done a
expandSharedWaiting (Request (SharedWritebackWait f) resume) =
  sharedWait f `andThen` (expandSharedWaiting . resume)
expandSharedWaiting (Request op resume) = Request op (expandSharedWaiting . resume)

-- mm/page-writeback.c: folio_wait_writeback. A shared wait returning does
-- not certify that the bit is still clear: writeback can have restarted.
waitFolio :: Folio -> Program ()
waitFolio folio = Request (ReadWritebackBit folio) $ \active ->
  if active then Request (SharedWritebackWait folio) $ \() -> waitFolio folio
  else Done ()

-- mm/filemap.c: __filemap_fdatawait_range. SelectWritebackBatch represents
-- filemap_get_folios_tag's whole call, NOT an atomic snapshot. It acquires
-- references and returns the updated scan index; its internal RCU traversal
-- remains to be expanded. ReleaseBatch releases those references.
waitPages :: PageRange -> Program ()
waitPages range
  | firstPage range > lastPage range = Done ()
  | otherwise = Request (SelectWritebackBatch range) $ \(next, folios) ->
      if null folios then Done ()
      else waitEach folios `andThen` \() ->
        Request (ReleaseBatch folios) $ \() ->
          Request CondResched $ \() ->
            waitPages (range {firstPage = next})
  where
    waitEach [] = Done ()
    waitEach (folio : rest) = Request (WaitFolio folio) $ \() -> waitEach rest

-- Intended target: 64-bit pgoff_t, valid nonnegative file offsets and the
-- target's PAGE_SHIFT. Apply expandSharedWaiting afterward to expose queue
-- locking, waiter registration, acquire notification and scheduling.
expandWaiting :: Int -> Program a -> Program a
expandWaiting _ (Done a) = Done a
expandWaiting pageShift (Request (WaitRange range) resume) =
  expandWaiting pageShift (waitPages (pageRange pageShift range) `andThen` resume)
expandWaiting pageShift (Request (WaitFolio folio) resume) =
  waitFolio folio `andThen` (expandWaiting pageShift . resume)
expandWaiting pageShift (Request op resume) =
  Request op (expandWaiting pageShift . resume)

-- The file and its mapping are still implicit. LockFile can resume only when
-- this invocation owns the file lock. Error-word writers need not take it.
-- CAS returns the value actually encountered, whether or not it exchanges.
-- These are SC interaction points, not an LKMM model.
advanceStep :: ES.AdvancePC -> Program ES.AdvancePC
advanceStep pc = case pc of
  ES.AdvanceRead _ -> Request ReadErrorWord $ \shared ->
    Done (snd (ES.stepAdvance shared pc))
  ES.AdvanceCAS old new -> Request (CompareExchangeError old new) $ \actual ->
    Done (snd (ES.stepAdvance actual pc))
  ES.AdvanceStore new -> Request (WriteCursor new) $ \() ->
    -- This transition uses no shared-word input.
    Done (snd (ES.stepAdvance 0 pc))
  ES.AdvanceDone _ _ -> Done pc

data ObservePC = ObserveCursor | ObserveCheck Word32 | ObserveAcquire
  | ObserveReload | ObserveAdvance ES.AdvancePC | ObserveUnlock Int
  | ObserveClearEIO Int | ObserveClearENOSPC Int | ObservationComplete Int
  deriving (Eq, Ord, Show)

observationStep :: ObservePC -> Program ObservePC
observationStep pc = case pc of
  ObserveCursor -> Request ReadCursor (Done . ObserveCheck)
  ObserveCheck old -> Request ReadErrorWord $ \shared ->
    Done (if ES.check shared old == 0 then ObserveClearEIO 0 else ObserveAcquire)
  ObserveAcquire -> Request LockFile (\() -> Done ObserveReload)
  ObserveReload -> Request ReadCursor (Done . ObserveAdvance . ES.AdvanceRead)
  ObserveAdvance (ES.AdvanceDone result _) -> Done (ObserveUnlock result)
  ObserveAdvance micro -> advanceStep micro `andThen` (Done . ObserveAdvance)
  ObserveUnlock result -> Request UnlockFile (\() -> Done (ObserveClearEIO result))
  ObserveClearEIO result -> Request ClearLegacyEIO (\() -> Done (ObserveClearENOSPC result))
  ObserveClearENOSPC result -> Request ClearLegacyENOSPC (\() -> Done (ObservationComplete result))
  ObservationComplete _ -> Done pc

errorResult :: Int -> E.Result
errorResult 0 = Right ()
errorResult n = Left $ case negate n of
  5 -> E.EIO
  12 -> E.ENOMEM
  28 -> E.ENOSPC
  30 -> E.EROFS
  code -> E.OtherErrno code

observeError :: Program E.Result
observeError = go ObserveCursor
  where
    go (ObservationComplete result) = Done (errorResult result)
    go pc = observationStep pc `andThen` go

expandErrorObservation :: Program a -> Program a
expandErrorObservation (Done result) = Done result
expandErrorObservation (Request ObserveError resume) =
  observeError `andThen` (expandErrorObservation . resume)
expandErrorObservation (Request op resume) =
  Request op (expandErrorObservation . resume)

-- Address-space component query at this pinned revision: resident pages,
-- not dirty pages. The read remains an interaction with mutable mapping state.
needsWriteback :: Program Bool
needsWriteback = Request ReadMappingPageCount (Done . (/= 0))

expandMappingQuery :: Program a -> Program a
expandMappingQuery (Done result) = Done result
expandMappingQuery (Request NeedsWriteback resume) =
  needsWriteback `andThen` (expandMappingQuery . resume)
expandMappingQuery (Request op resume) =
  Request op (expandMappingQuery . resume)

data Program a where
  Done :: a -> Program a
  Request :: Op b -> (b -> Program a) -> Program a

-- Substitution preserves every suspension point in the callee.
andThen :: Program a -> (a -> Program b) -> Program b
andThen (Done a) k = k a
andThen (Request op resume) k = Request op (\a -> andThen (resume a) k)

instance Functor Program where
  fmap f p = p `andThen` (Done . f)

instance Applicative Program where
  pure = Done
  pf <*> pa = pf `andThen` (\f -> fmap f pa)

instance Monad Program where
  (>>=) = andThen

-- One explicit interaction. Do notation is substitution, not host IO;
-- neither a bind nor a named compound operation creates an atomic region.
perform :: Op a -> Program a
perform op = Request op Done

-- mm/filemap.c filemap_check_errors: the preliminary read and atomic
-- test-and-clear are distinct interactions. A competing clearer can win.
-- These mapping-wide flags are not the per-file errseq cursor.
checkMappingErrors :: Program E.Result
checkMappingErrors = do
  noSpace <- consume MappingENOSPC
  io <- consume MappingEIO
  pure (if io then Left E.EIO else if noSpace then Left E.ENOSPC else Right ())
  where
    consume flag = do
      present <- perform (ReadMappingErrorFlag flag)
      if present then perform (TestClearMappingErrorFlag flag) else pure False

mappingFdatawait :: Range -> Program E.Result
mappingFdatawait range = do
  perform (WaitRange range)
  checkMappingErrors

expandMappingWait :: Program a -> Program a
expandMappingWait (Done a) = Done a
expandMappingWait (Request (MappingFdatawait range) k) =
  mappingFdatawait range >>= (expandMappingWait . k)
expandMappingWait (Request op k) = Request op (expandMappingWait . k)

-- OtherErrno permits alternate representations of EIO in the existing caller.
isIOError :: E.Errno -> Bool
isIOError E.EIO = True
isIOError (E.OtherErrno 5) = True
isIOError _ = False

writeAndWait :: Range -> Program E.Result
writeAndWait range
  | end range < start range = Done (Right ())
  | otherwise = Request NeedsWriteback $ \needed ->
      if needed
      then Request (SubmitRange range) $ \result ->
        case result of
          Left err | isIOError err -> observe result
          _ -> Request (WaitRange range) $ \() -> observe result
      else observe (Right ())
  where
    observe result = Request ObserveError $ \err ->
      Done (E.firstError result err)

-- The same file/mapping context is carried implicitly as in Ext4Fsync.
-- No scheduler or helper result is chosen by expansion.
expand :: Range -> E.Step -> Program E.Result
expand _ (E.Returned result) = Done result
expand range (E.Await E.WriteAndWaitRange resume) =
  writeAndWait range `andThen` (expand range . resume)
expand range (E.Await E.CheckAndAdvanceWritebackError resume) =
  Request ObserveError (expand range . resume)
expand range (E.Await op resume) =
  Request (Ext4Call op) (expand range . resume)

expandXfs :: Range -> X.Step -> Program E.Result
expandXfs _ (X.Returned result) = Done result
expandXfs range (X.Await X.WriteAndWaitRange resume) =
  writeAndWait range `andThen` (expandXfs range . resume)
expandXfs range (X.Await op resume) =
  Request (XfsCall op) (expandXfs range . resume)

expandBtrfs :: T.Step -> Program E.Result
expandBtrfs (T.Returned result) = Done result
expandBtrfs (T.Await T.CheckAndAdvanceWritebackError resume) =
  Request ObserveError (expandBtrfs . resume)
expandBtrfs (T.Await op resume) = Request (BtrfsCall op) (expandBtrfs . resume)
