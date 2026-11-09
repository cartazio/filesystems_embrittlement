{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald
-- Selected SC scenario: one failed buffered COW extent; no further dirty or
-- writeback folios; ordinary non-zoned inode, no full-sync flag. The
-- extent-map fixture lies wholly within the failed extent, so dropping it
-- requires no boundary split and does not set NEEDS_FULL_SYNC.
-- Helper-level projections for inode locks, log-context capture/release and tree lookup.
-- The schedule does not interleave inside those projected helper calls.
module Main where
import FileWriteback
import BtrfsOrdered (expandOrdered)
import BtrfsCompletion
import qualified BtrfsFsync as B
import qualified OrderedErrorObject as W
import qualified OrderedRemovalObject as O
import qualified ErrorMachine as E
import LinuxResult
import Control.Monad (unless)

data Context = Context {world :: W.World, inodeLocked :: Bool, captured :: Bool}
data Execution a
  = Finished a Context
  | Blocked Context (Program a)
  | BeforeLookup Context (Program a)
  | UnexpandedLogging Context (Program a)

drive :: Context -> Program a -> Execution a
drive = driveWith False

-- A scheduler cut before lookup; pausing does not answer the request.
driveWith :: Bool -> Context -> Program a -> Execution a
driveWith _ s (Done a) = Finished a s
driveWith pauseLookup s program@(Request op k) = case op of
  BtrfsCall B.IsDioWriteStub -> next s False
  BtrfsCall B.InitLogContext -> next s ()
  BtrfsCall (B.LockInodeAndMmap False) -> next (s {inodeLocked=True}) ()
  BtrfsCall (B.UnlockInodeAndMmap False) -> requireLock $ next (s {inodeLocked=False}) ()
  BtrfsCall B.NeedsFullSync -> requireLock $ next s False
  BtrfsCall B.IsZoned -> next s False
  BtrfsCall B.GetOrderedExtentsForLogging -> requireLock $
    if captured s then error "duplicate log context capture"
    else next ((change (\o -> o {O.extentRefs=O.extentRefs o+1})) {captured=True}) ()
  BtrfsCall B.ReleaseLogExtents -> requireLock $
    if captured s then next ((change (\o -> o {O.extentRefs=O.extentRefs o-1})) {captured=False}) ()
    else next s ()
  BtrfsCall B.TestAndClearCowWriteError ->
    next (change (\o -> o {O.cowWriteError=False})) (O.cowWriteError object)
  BtrfsCall B.FreeScratch -> next s () -- no logging path allocated scratch
  BtrfsCall B.SkipInodeLogging -> requireLock $
    if captured s then next s False
    else error "empty-context skip decision requires inode transaction state"
    -- file.c skip_inode_logging: nonempty context and !NEEDS_FULL_SYNC
    -- make both skip clauses false, regardless of inode transaction values.
  BtrfsCall B.InitScratch -> UnexpandedLogging s program
  StartBlockPlug -> next s ()
  FinishBlockPlug -> next s ()
  BtrfsFdatawrite _ -> next s (Right ()) -- stipulated no dirty pages
  MappingFdatawrite _ -> next s (Right ())
  WaitRange _ -> next s () -- stipulated no writeback folios
  LookupFirstOrdered _ | pauseLookup -> BeforeLookup s program
  LookupFirstOrdered _ -> if O.inTree object
    then next (change (\o -> o {O.extentRefs=O.extentRefs o+1})) (Just (OrderedExtent 1))
    else next s Nothing
  _ -> case W.meaning (E.Actor 2) (Just (E.FileId 1)) (world s) op of
    Nothing -> Blocked s program
    Just (answer,w) -> next (s {world=w}) answer
  where
    object = W.extent (world s)
    change f = s {world=(world s) {W.extent=f object}}
    next s' a = driveWith pauseLookup s' (k a)
    requireLock answer | inodeLocked s = answer
                       | otherwise = error "missing inode lock"

must :: Maybe a -> a
must = maybe (error "unexpected blocked producer") id

main :: IO ()
main = do
  let e = OrderedExtent 1
      -- O.initial is a removal fixture with an existing logging obligation.
      -- This caller fixture is unlogged, so it has no pending obligation yet.
      unlogged = W.initial {W.extent=(W.extent W.initial)
        {O.pending=False,O.pendingCount=0}}
      ((),failed) = must (W.run (E.Actor 1) Nothing unlogged
        (expandErrorRecording (finishIO e 4096 False)))
      fsync = expandErrorObservation (expandMappingWait (expandOrdered (expandBtrfs B.btrfsSyncFile)))
      check label ok = unless ok (error label)
  -- Without intervening consumption the mapping error exits before COW test.
  afterFirst <- case drive (Context failed False False) fsync of
    Finished result s -> do
      check "mapping-error exit leaves worker pending"
        (result==Left EIO && not (O.complete (W.extent (world s)))
          && O.cowWriteError (W.extent (world s)) && not (inodeLocked s) && not (captured s)
          && O.extentRefs (W.extent (world s))==2
          && O.extentMapsPresent (W.extent (world s)))
      pure s
    _ -> error "mapping EIO should return before ordered wait"
  let (consumed,cleared) = must (W.run (E.Actor 3) (Just (E.FileId 1)) failed observeError)
  check "intervening observer consumed published EIO" (consumed==Left EIO)
  -- The full first fsync supplies exactly the same modeled state as the bare
  -- error observer. Reuse its actual state for a second call on the same file;
  -- no fresh error, write, open, or object-state reset occurs between calls.
  check "first fsync realizes the observer's state transformation"
    (world afterFirst==cleared)
  case drive afterFirst fsync of
    Blocked s continuation -> do
      check "COW flag forces wait and both references are retained"
        (not (O.cowWriteError (W.extent (world s))) && inodeLocked s && captured s
          && O.extentRefs (W.extent (world s))==4)
      let (finalized,w') = must (W.run (E.Actor 1) Nothing (world s)
            (expandErrorRecording (finishIfAlreadyFailed e)))
      check "failed finalizer executed" (finalized==Just (Left EIO))
      check "unlogged finalization does not discharge a transaction obligation"
        (O.pendingCount (W.extent w')==0 && not (O.transactionWake (W.extent w')))
      case drive (s {world=w'}) continuation of
        Finished result final -> check "ordered IOERR survives consumed mapping/cursor errors"
          (result==Left EIO && not (inodeLocked final) && not (captured final)
            && O.extentRefs (W.extent (world final))==0
            && not (O.extentMapsPresent (W.extent (world final))))
        _ -> error "ordered completion failed to release waiter"
    _ -> error "COW-error path must wait for unfinished ordered extent"
  -- Same starting state, but dispatch the worker before traversal acquires
  -- its reference. The log context keeps the removed object alive.
  case driveWith True afterFirst fsync of
    BeforeLookup s continuation -> do
      check "capture precedes lookup; COW flag consumed"
        (captured s && inodeLocked s && O.extentRefs (W.extent (world s))==3
          && not (O.cowWriteError (W.extent (world s))))
      let (finalized,w') = must (W.run (E.Actor 1) Nothing (world s)
            (expandErrorRecording (finishIfAlreadyFailed e)))
      check "only context reference survives early finalization"
        (finalized==Just (Left EIO) && O.extentRefs (W.extent w')==1
          && not (O.inTree (W.extent w')) && O.complete (W.extent w')
          && O.pendingCount (W.extent w')==0 && not (O.transactionWake (W.extent w')))
      case drive (s {world=w'}) continuation of
        UnexpandedLogging final _ -> check "lookup misses live context-held IOERR object"
          (captured final && inodeLocked final && O.extentRefs (W.extent (world final))==1
            && O.orderedFailed (W.extent (world final))
            && not (O.extentMapsPresent (W.extent (world final))))
        _ -> error "empty ordered traversal should reach logging, not return EIO"
    _ -> error "second caller did not reach pre-lookup scheduling cut"
  putStrLn "Btrfs successive fsyncs: first EIO leaves finalizer pending; second waits for cleanup and returns ordered IOERR as EIO without a new write or error publication."
  putStrLn "Earlier finalization: tree lookup misses the context-held failed extent; caller reaches unexpanded logging. No final fsync result claimed for this branch."
