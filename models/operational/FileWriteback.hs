{-# LANGUAGE GADTs #-}

-- Author: Carter Schonwald
-- Linux fa4ad798f6f681031775266044ba1b0cf3c670bd: mm/filemap.c,
-- file_write_and_wait_range. Helper bodies remain explicit interactions.
-- This defines call composition, not an atomic writeback implementation.
module FileWriteback where

import Data.Int (Int64)
import Data.Word (Word32, Word64)
import qualified Ext4Fsync as E
import qualified Errseq as ES

data Range = Range { start :: Int64, end :: Int64 } deriving (Eq, Show)

data Op a where
  NeedsWriteback :: Op Bool
  ReadMappingPageCount :: Op Word64
  SubmitRange :: Range -> Op E.Result
  WaitRange :: Range -> Op ()
  ObserveError :: Op E.Result
  ReadCursor :: Op Word32
  WriteCursor :: Word32 -> Op ()
  ReadErrorWord :: Op Word32
  CompareExchangeError :: Word32 -> Word32 -> Op Word32
  LockFile :: Op ()
  UnlockFile :: Op ()
  ClearLegacyEIO :: Op ()
  ClearLegacyENOSPC :: Op ()
  Ext4Call :: E.Call a -> Op a

-- The file and its mapping are still implicit. LockFile can resume only when
-- this invocation owns the file lock. Error-word writers need not take it.
-- CAS returns the value actually encountered, whether or not it exchanges.
-- These are SC interaction points, not an LKMM model.
advanceError :: ES.AdvancePC -> Program Int
advanceError pc = case pc of
  ES.AdvanceRead _ -> Request ReadErrorWord $ \shared ->
    advanceError (snd (ES.stepAdvance shared pc))
  ES.AdvanceCAS old new -> Request (CompareExchangeError old new) $ \actual ->
    advanceError (snd (ES.stepAdvance actual pc))
  ES.AdvanceStore new -> Request (WriteCursor new) $ \() ->
    -- This transition uses no shared-word input.
    advanceError (snd (ES.stepAdvance 0 pc))
  ES.AdvanceDone result _ -> Done result

errorResult :: Int -> E.Result
errorResult 0 = Right ()
errorResult n = Left $ case negate n of
  5 -> E.EIO
  12 -> E.ENOMEM
  28 -> E.ENOSPC
  30 -> E.EROFS
  code -> E.OtherErrno code

observeError :: Program E.Result
observeError = Request ReadCursor $ \old ->
  Request ReadErrorWord $ \shared ->
    if ES.check shared old == 0 then finish 0
    else Request LockFile $ \() ->
      Request ReadCursor $ \cursor ->
        advanceError (ES.AdvanceRead cursor) `andThen` \result ->
          Request UnlockFile $ \() -> finish result
  where
    finish result = Request ClearLegacyEIO $ \() ->
      Request ClearLegacyENOSPC $ \() -> Done (errorResult result)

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
