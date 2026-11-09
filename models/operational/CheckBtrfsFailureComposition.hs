{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald
-- Selected SC scenario: one failed buffered COW extent; no further dirty or
-- writeback folios; ordinary non-zoned inode, no full-sync flag. Helper-level
-- projections for inode locks, log-context capture/release and tree lookup.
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
data Execution a = Finished a Context | Blocked Context (Program a)

drive :: Context -> Program a -> Execution a
drive s (Done a) = Finished a s
drive s program@(Request op k) = case op of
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
  StartBlockPlug -> next s ()
  FinishBlockPlug -> next s ()
  BtrfsFdatawrite _ -> next s (Right ()) -- stipulated no dirty pages
  MappingFdatawrite _ -> next s (Right ())
  WaitRange _ -> next s () -- stipulated no writeback folios
  LookupFirstOrdered _ -> if O.inTree object
    then next (change (\o -> o {O.extentRefs=O.extentRefs o+1})) (Just (OrderedExtent 1))
    else next s Nothing
  _ -> case W.meaning (E.Actor 2) (Just (E.FileId 1)) (world s) op of
    Nothing -> Blocked s program
    Just (answer,w) -> next (s {world=w}) answer
  where
    object = W.extent (world s)
    change f = s {world=(world s) {W.extent=f object}}
    next s' a = drive s' (k a)
    requireLock answer | inodeLocked s = answer
                       | otherwise = error "missing inode lock"

must :: Maybe a -> a
must = maybe (error "unexpected blocked producer") id

main :: IO ()
main = do
  let e = OrderedExtent 1
      ((),failed) = must (W.run (E.Actor 1) Nothing W.initial
        (expandErrorRecording (finishIO e 4096 False)))
      fsync = expandErrorObservation (expandMappingWait (expandOrdered (expandBtrfs B.btrfsSyncFile)))
      check label ok = unless ok (error label)
  -- Without intervening consumption the mapping error exits before COW test.
  afterFirst <- case drive (Context failed False False) fsync of
    Blocked _ _ -> error "mapping EIO should return before ordered wait"
    Finished result s -> do
      check "mapping-error exit leaves worker pending"
        (result==Left EIO && not (O.complete (W.extent (world s)))
          && O.cowWriteError (W.extent (world s)) && not (inodeLocked s) && not (captured s)
          && O.extentRefs (W.extent (world s))==2
          && O.extentMapsPresent (W.extent (world s)))
      pure s
  let (consumed,cleared) = must (W.run (E.Actor 3) (Just (E.FileId 1)) failed observeError)
  check "intervening observer consumed published EIO" (consumed==Left EIO)
  -- The full first fsync supplies exactly the same modeled state as the bare
  -- error observer. Reuse its actual state for a second call on the same file;
  -- no fresh error, write, open, or object-state reset occurs between calls.
  check "first fsync realizes the observer's state transformation"
    (world afterFirst==cleared)
  case drive afterFirst fsync of
    Finished _ _ -> error "COW-error path must wait for unfinished ordered extent"
    Blocked s continuation -> do
      check "COW flag forces wait and both references are retained"
        (not (O.cowWriteError (W.extent (world s))) && inodeLocked s && captured s
          && O.extentRefs (W.extent (world s))==4)
      let (finalized,w') = must (W.run (E.Actor 1) Nothing (world s)
            (expandErrorRecording (finishIfAlreadyFailed e)))
      check "failed finalizer executed" (finalized==Just (Left EIO))
      case drive (s {world=w'}) continuation of
        Blocked _ _ -> error "ordered completion failed to release waiter"
        Finished result final -> check "ordered IOERR survives consumed mapping/cursor errors"
          (result==Left EIO && not (inodeLocked final) && not (captured final)
            && O.extentRefs (W.extent (world final))==0
            && not (O.extentMapsPresent (W.extent (world final))))
  putStrLn "Btrfs successive fsyncs: first EIO leaves finalizer pending; second waits for cleanup and returns ordered IOERR as EIO without a new write or error publication."
