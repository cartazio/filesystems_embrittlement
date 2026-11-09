{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald
-- Executable SC interpretation of one live ordered extent and its containing
-- inode/root/transaction. All supplied handles must designate these objects.
-- Each clause is one model transition, NOT a claim of Linux atomicity.
-- Tree/list internals and allocator effects are projected onto membership and
-- accounting fields. No allocation, reclamation or metadata persistence here.
module OrderedRemovalObject where
import FileWriteback
import qualified Data.Set as S
import Data.Word (Word64)
import LinuxResult

data Object = Object
  { locks :: S.Set OrderedLock, outstanding :: Int, orderedBytes :: Word64
  , inTree :: Bool, nodeClear :: Bool, lastMatches :: Bool
  , complete :: Bool, pending :: Bool, orderedFailed :: Bool
  , pendingCount :: Int, transactionRefs :: Int, transactionWake :: Bool
  , inRoot :: Bool, rootCount :: Word64, rootListed :: Bool, extentWake :: Bool
  , releasedMetadata :: [(Word64,Bool)], publishedErrors :: Int
  , bytesLeft :: Word64, ioDone :: Bool, conditionalWakeCalls :: Int
  , extentRefs :: Int, noCow :: Bool, cowWriteError :: Bool
  , queuedWorkers :: Int, accountingWarnings :: Int
  , preallocated :: Bool, directIO :: Bool, encodedIO :: Bool, discardSync :: Bool
  , clearedBits :: [OrderedCleanupBit], extentMapsPresent :: Bool
  , discardResult :: Result, discards :: Int, reservationFreed :: Bool
  , qgroupFreed :: Bool, biocsCleaned :: Bool
  , logged :: Bool, logContextMember :: Bool
  } deriving (Eq,Show)

initial :: Object
initial = Object S.empty 1 4096 True False True False True False
  1 1 False True 1 True False [] 0 4096 False 0 1 False False 0 0
  False False False False [] True (Right ()) 0 False False False True False

-- A different source configuration: no earlier logging attachment.
unloggedInitial :: Object
unloggedInitial = initial {logged=False,pending=False,pendingCount=0}

-- A suspended call has not returned a value. Its caller retains the request
-- and continuation and may retry against a later state of the same object.
data Reply a = Answer a Object | AwaitingComplete OrderedExtent

-- Predicate-level wait semantics, not Linux scheduler readiness: retry is an
-- explicit choice of the synthetic schedule. Wake alone never satisfies it.
meaning :: Object -> Op a -> Reply a
meaning s (WaitOrderedComplete e)
  | e /= OrderedExtent 1 = error "unknown extent identity"
  | complete s = Answer () s
  | otherwise = AwaitingComplete e
meaning s op = let (a,s') = immediateMeaning s op in Answer a s'

-- Fixed identities: extent 1, transaction 1; ordinary unencoded COW by default.
-- Aliases consult this same current Object; these clauses finish immediately.
immediateMeaning :: Object -> Op a -> (a,Object)
immediateMeaning s op = case op of
  ReadOrderedComplete e -> extent e (complete s,s)
  UnlinkOrderedLogEntry e -> extent e $ if logContextMember s
    then ((),s {logContextMember=False}) else error "extent not in log context"
  SetOrderedLogged e -> extent e ((),s {logged=True})
  SetOrderedPending e -> extent e $ held OrderedTreeLock ((),s {pending=True})
  IncrementPendingOrdered t -> transaction t $ held OrderedTreeLock
    ((),s {pendingCount=pendingCount s+1})
  ReadOrderedPrealloc e -> extent e (preallocated s,s)
  ReadOrderedDirect e -> extent e (directIO s,s)
  ClearOrderedExtentBits e bits -> extent e ((),s {clearedBits=clearedBits s++bits})
  DropOrderedExtentMaps e -> extent e ((),s {extentMapsPresent=False})
  ReadDiscardSync -> (discardSync s,s)
  DiscardOrderedStorage e -> extent e (discardResult s,s {discards=discards s+1})
  FreeOrderedReservation e -> extent e ((),s {reservationFreed=True})
  FreeOrderedQgroupReservation e -> extent e ((),s {qgroupFreed=True})
  CleanupOrderedBiocs e -> extent e ((),s {biocsCleaned=True})
  PutOrderedExtent e -> extent e $ if extentRefs s>0
    then ((),s {extentRefs=extentRefs s-1}) else error "reference underflow"
  ReadOrderedBytesLeft e -> extent e $ held OrderedTreeLock (bytesLeft s,s)
  WriteOrderedBytesLeft e bytes -> extent e $ held OrderedTreeLock ((),s {bytesLeft=bytes})
  ReportOrderedAccountingError e _ -> extent e ((),s {accountingWarnings=accountingWarnings s+1})
  SetOrderedIODone e -> extent e $ held OrderedTreeLock ((),s {ioDone=True})
  ConditionalWakeOrdered e -> extent e ((),s {conditionalWakeCalls=conditionalWakeCalls s+1})
  GetOrderedExtent e -> extent e ((),s {extentRefs=extentRefs s+1})
  ReadOrderedNoCow e -> extent e (noCow s,s)
  SetInodeCowWriteError -> ((),s {cowWriteError=True})
  QueueOrderedWorker e -> extent e ((),s {queuedWorkers=queuedWorkers s+1})
  LockOrderedObject lock
    | S.member lock (locks s) -> error "recursive model lock"
    | otherwise -> ((),s {locks=S.insert lock (locks s)})
  UnlockOrderedObject lock -> held lock ((),s {locks=S.delete lock (locks s)})
  DecrementOutstandingExtents -> held InodeAccountingLock ((),s {outstanding=outstanding s-1})
  IsTreeRoot -> (False,s)
  ReadOrderedEncoded e -> extent e (encodedIO s,s)
  ReadOrderedDiskBytes e -> extent e (4096,s)
  ReadOrderedBounds e -> extent e ((0,4096),s)
  ReadOrderedIOError e -> extent e (orderedFailed s,s)
  ReleaseDelallocMetadata bytes failed -> ((),s {releasedMetadata=releasedMetadata s++[(bytes,failed)]})
  SubtractOrderedBytes bytes -> ((),s {orderedBytes=orderedBytes s-bytes})
  EraseOrderedTreeEntry e -> extent e $ held OrderedTreeLock ((),s {inTree=False})
  ClearOrderedTreeNode e -> extent e $ held OrderedTreeLock ((),s {nodeClear=True})
  ClearOrderedLastIfMatching e -> extent e $ held OrderedTreeLock ((),s {lastMatches=False})
  SetOrderedComplete e -> extent e $ held OrderedTreeLock ((),s {complete=True})
  TestClearOrderedPending e -> extent e $ held OrderedTreeLock (pending s,s {pending=False})
  ReadRunningTransaction -> held TransactionLock (Just (RunningTransaction 1),s)
  GetRunningTransaction t -> transaction t $ held TransactionLock ((),s {transactionRefs=transactionRefs s+1})
  DecrementPendingOrdered t -> transaction t
    (pendingCount s==1,s {pendingCount=pendingCount s-1})
  WakePendingOrdered t -> transaction t ((),s {transactionWake=True})
  PutRunningTransaction t -> transaction t ((),s {transactionRefs=transactionRefs s-1})
  RemoveRootExtentEntry e -> extent e $ held RootExtentLock ((),s {inRoot=False})
  DecrementRootOrderedCount -> held RootExtentLock ((),s {rootCount=rootCount s-1})
  ReadRootOrderedCount -> held RootExtentLock (rootCount s,s)
  RemoveOrderedRoot -> held OrderedRootsLock ((),s {rootListed=False})
  WakeOrderedWaiters e -> extent e ((),s {extentWake=True})
  TestSetOrderedIOError e -> extent e (orderedFailed s,s {orderedFailed=True})
  RecordMappingError _ -> ((),s {publishedErrors=publishedErrors s+1})
  _ -> error "operation outside ordered-removal object"
  where
    held :: OrderedLock -> b -> b
    held lock answer | S.member lock (locks s) = answer
                     | otherwise = error ("missing lock: "++show lock)
    extent :: OrderedExtent -> b -> b
    extent e answer | e == OrderedExtent 1 = answer
                    | otherwise = error "unknown extent identity"
    transaction :: RunningTransaction -> b -> b
    transaction t answer | t == RunningTransaction 1 = answer
                         | otherwise = error "unknown transaction identity"

data Execution a = Finished a Object | Suspended OrderedExtent Object (Program a)

-- A pure execution driver, with suspension as a result rather than an error.
run :: Object -> Program a -> Execution a
run s (Done a) = Finished a s
run s program@(Request op k) = case meaning s op of
  Answer answer s' -> run s' (k answer)
  AwaitingComplete extent -> Suspended extent s program

untilComplete :: Object -> Program a -> (Object,Program a)
untilComplete s program | complete s = (s,program)
untilComplete _ (Done _) = error "returned before publishing COMPLETE"
untilComplete s (Request op k) = case meaning s op of
  Answer answer s' -> untilComplete s' (k answer)
  AwaitingComplete _ -> error "producer suspended before publishing COMPLETE"
