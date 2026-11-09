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

data Object = Object
  { locks :: S.Set OrderedLock, outstanding :: Int, orderedBytes :: Word64
  , inTree :: Bool, nodeClear :: Bool, lastMatches :: Bool
  , complete :: Bool, pending :: Bool, orderedFailed :: Bool
  , pendingCount :: Int, transactionRefs :: Int, transactionWake :: Bool
  , inRoot :: Bool, rootCount :: Word64, rootListed :: Bool, extentWake :: Bool
  , releasedMetadata :: [(Word64,Bool)], publishedErrors :: Int
  } deriving (Eq,Show)

initial :: Object
initial = Object S.empty 1 4096 True False True False True False
  1 1 False True 1 True False [] 0

-- Fixed context: extent 1, transaction 1, ordinary unencoded file extent.
-- 'meaning' is deliberately pure: aliases consult the same current Object.
meaning :: Object -> Op a -> (a,Object)
meaning s op = case op of
  LockOrderedObject lock
    | S.member lock (locks s) -> error "recursive model lock"
    | otherwise -> ((),s {locks=S.insert lock (locks s)})
  UnlockOrderedObject lock -> held lock ((),s {locks=S.delete lock (locks s)})
  DecrementOutstandingExtents -> held InodeAccountingLock ((),s {outstanding=outstanding s-1})
  IsTreeRoot -> (False,s)
  ReadOrderedEncoded e -> extent e (False,s)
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
  WaitOrderedComplete e -> extent e $ if complete s then ((),s) else error "wait blocked"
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

-- Execution can stop at any request and retain its continuation. No state
-- copying is implied by obtaining another handle to the same extent.
run :: Object -> Program a -> (a,Object)
run s (Done a) = (a,s)
run s (Request op k) = let (answer,s')=meaning s op in run s' (k answer)

untilComplete :: Object -> Program a -> (Object,Program a)
untilComplete s program | complete s = (s,program)
untilComplete _ (Done _) = error "returned before publishing COMPLETE"
untilComplete s (Request op k) = let (answer,s')=meaning s op in untilComplete s' (k answer)
