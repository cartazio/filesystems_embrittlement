-- Author: Carter Schonwald
-- Linux fa4ad798, tree-log.c btrfs_log_changed_extents, one iteration
-- of its final ordered-context loop (5412-5425). Earlier logging must have
-- succeeded. Caller owns context membership and a reference to this extent.
module BtrfsLogAttachment where
import FileWriteback
import Control.Monad (unless)

attachEntry :: RunningTransaction -> OrderedExtent -> Program ()
attachEntry transaction extent = do
  perform (UnlinkOrderedLogEntry extent)
  perform (SetOrderedLogged extent)
  completed <- perform (ReadOrderedComplete extent)
  unless completed $ do
    perform (LockOrderedObject OrderedTreeLock)
    completedUnderLock <- perform (ReadOrderedComplete extent)
    unless completedUnderLock $ do
      perform (SetOrderedPending extent)
      perform (IncrementPendingOrdered transaction)
    perform (UnlockOrderedObject OrderedTreeLock)
  perform (PutOrderedExtent extent)
