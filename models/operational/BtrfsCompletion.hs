-- Author: Carter Schonwald
-- Pinned ordered-data.c: btrfs_mark_ordered_extent_error and
-- btrfs_remove_ordered_extent. Trace/lockdep annotations omitted; assertions
-- assumed (missing running transaction only admissible with filesystem error).
-- Metadata finalization before removal and post-removal reference drops remain
-- outside this component. A COMPLETE flag is not a reference release.
module BtrfsCompletion where
import FileWriteback
import qualified Errseq as E
import Control.Monad (when, unless)

markError :: OrderedExtent -> Program ()
markError extent = do
  already <- perform (TestSetOrderedIOError extent)
  unless already (perform (RecordMappingError code))
  where code = case E.errorCode 5 of
          Just e -> e
          Nothing -> error "EIO outside errseq domain"

removeExtent :: OrderedExtent -> Program ()
removeExtent extent = do
  releaseAccounting extent
  pending <- publishComplete extent
  when pending dischargeTransaction
  removeRootMembership extent
  perform (WakeOrderedWaiters extent)

-- These names expose composition; every perform remains a suspension point.
releaseAccounting :: OrderedExtent -> Program ()
releaseAccounting extent = do
  perform (LockOrderedObject InodeAccountingLock)
  perform DecrementOutstandingExtents
  perform (UnlockOrderedObject InodeAccountingLock)
  tree <- perform IsTreeRoot
  unless tree $ do
    encoded <- perform (ReadOrderedEncoded extent)
    bytes <- if encoded then perform (ReadOrderedDiskBytes extent)
             else snd <$> perform (ReadOrderedBounds extent)
    failed <- perform (ReadOrderedIOError extent)
    perform (ReleaseDelallocMetadata bytes failed)
  (_,bytes) <- perform (ReadOrderedBounds extent)
  perform (SubtractOrderedBytes bytes)

publishComplete :: OrderedExtent -> Program Bool
publishComplete extent = do
  perform (LockOrderedObject OrderedTreeLock)
  perform (EraseOrderedTreeEntry extent)
  perform (ClearOrderedTreeNode extent)
  perform (ClearOrderedLastIfMatching extent)
  perform (SetOrderedComplete extent)
  pending <- perform (TestClearOrderedPending extent)
  perform (UnlockOrderedObject OrderedTreeLock)
  pure pending

dischargeTransaction :: Program ()
dischargeTransaction = do
  perform (LockOrderedObject TransactionLock)
  trans <- perform ReadRunningTransaction
  case trans of
    Nothing -> pure ()
    Just t -> perform (GetRunningTransaction t)
  perform (UnlockOrderedObject TransactionLock)
  case trans of
    Nothing -> pure ()
    Just t -> do
      zero <- perform (DecrementPendingOrdered t)
      when zero (perform (WakePendingOrdered t))
      perform (PutRunningTransaction t)

removeRootMembership :: OrderedExtent -> Program ()
removeRootMembership extent = do
  perform (LockOrderedObject RootExtentLock)
  perform (RemoveRootExtentEntry extent)
  perform DecrementRootOrderedCount
  remaining <- perform ReadRootOrderedCount
  when (remaining == 0) $ do
    perform (LockOrderedObject OrderedRootsLock)
    perform RemoveOrderedRoot
    perform (UnlockOrderedObject OrderedRootsLock)
  perform (UnlockOrderedObject RootExtentLock)
