-- Author: Carter Schonwald
-- Pinned ordered-data.c: btrfs_mark_ordered_extent_error and
-- btrfs_remove_ordered_extent. Trace/lockdep annotations omitted; assertions
-- assumed (missing running transaction only admissible with filesystem error).
-- Metadata finalization before removal and post-removal reference drops remain
-- outside this component. A COMPLETE flag is not a reference release.
module BtrfsCompletion where
import FileWriteback
import qualified Errseq as E

markError :: OrderedExtent -> Program ()
markError extent = Request (TestSetOrderedIOError extent) $ \already ->
  if already then Done () else Request (RecordMappingError code) Done
  where code = case E.errorCode 5 of
          Just e -> e
          Nothing -> error "EIO outside errseq domain"

removeExtent :: OrderedExtent -> Program ()
removeExtent extent =
  Request (LockOrderedObject InodeAccountingLock) $ \() ->
  Request DecrementOutstandingExtents $ \() ->
  Request (UnlockOrderedObject InodeAccountingLock) $ \() ->
  releaseMetadata `andThen` \() ->
  Request (ReadOrderedBounds extent) $ \(_,bytes) ->
  Request (SubtractOrderedBytes bytes) $ \() ->
  Request (LockOrderedObject OrderedTreeLock) $ \() ->
  Request (EraseOrderedTreeEntry extent) $ \() ->
  Request (ClearOrderedTreeNode extent) $ \() ->
  Request (ClearOrderedLastIfMatching extent) $ \() ->
  Request (SetOrderedComplete extent) $ \() ->
  Request (TestClearOrderedPending extent) $ \pending ->
  Request (UnlockOrderedObject OrderedTreeLock) $ \() ->
  (if pending then releasePending else Done ()) `andThen` \() ->
  Request (LockOrderedObject RootExtentLock) $ \() ->
  Request (RemoveRootExtentEntry extent) $ \() ->
  Request DecrementRootOrderedCount $ \() ->
  Request ReadRootOrderedCount $ \remaining ->
  (if remaining == 0 then
    Request (LockOrderedObject OrderedRootsLock) $ \() ->
    Request RemoveOrderedRoot $ \() ->
    Request (UnlockOrderedObject OrderedRootsLock) Done
   else Done ()) `andThen` \() ->
  Request (UnlockOrderedObject RootExtentLock) $ \() ->
  Request (WakeOrderedWaiters extent) Done
  where
    releaseMetadata = Request IsTreeRoot $ \tree -> if tree then Done () else
      Request (ReadOrderedEncoded extent) $ \encoded ->
      (if encoded then Request (ReadOrderedDiskBytes extent) Done
       else Request (ReadOrderedBounds extent) (Done . snd)) `andThen` \bytes ->
      Request (ReadOrderedIOError extent) $ \failed ->
      Request (ReleaseDelallocMetadata bytes failed) Done
    releasePending = Request (LockOrderedObject TransactionLock) $ \() ->
      Request ReadRunningTransaction $ \trans ->
      (case trans of
        Nothing -> Done ()
        Just t -> Request (GetRunningTransaction t) Done) `andThen` \() ->
      Request (UnlockOrderedObject TransactionLock) $ \() -> case trans of
        Nothing -> Done ()
        Just t -> Request (DecrementPendingOrdered t) $ \zero ->
          (if zero then Request (WakePendingOrdered t) Done else Done ()) `andThen` \() ->
          Request (PutRunningTransaction t) Done
