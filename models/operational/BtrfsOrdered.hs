{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald
-- Pinned Linux fa4ad798: file.c start_ordered_ops; ordered-data.c
-- btrfs_wait_ordered_range and btrfs_start_ordered_extent_nowriteback.
-- Specialization to fsync's [0,LLONG_MAX], len=2^63; not arbitrary ranges.
-- Lookup returns a referenced extent. Bounds remain valid while held.
-- Lookup/put, actual write submission and COMPLETE waiting remain interactions.
module BtrfsOrdered where

import FileWriteback
import qualified BtrfsFsync as B
import LinuxResult
import Data.Word (Word64)

wholeFile :: Range
wholeFile = Range 0 maxBound

startOrderedOps :: Program Result
startOrderedOps = Request StartBlockPlug $ \() ->
  Request (BtrfsFdatawrite wholeFile) $ \r -> Request FinishBlockPlug (\() -> Done r)

-- The no-exclusion wrapper uses nowriteback_start=nowriteback_len=0.
-- The submission result here is deliberately discarded by the C helper.
startExtent :: OrderedExtent -> Program ()
startExtent extent = Request (ReadOrderedBounds extent) $ \(offset,bytes) ->
  Request (ReadOrderedDirect extent) $ \direct ->
    if direct then wait else
      Request (MappingFdatawrite (Range (fromIntegral offset) (fromIntegral (offset+bytes-1)))) (\_ -> wait)
  where wait = Request (WaitOrderedComplete extent) Done

waitOrderedRange :: Program Result
waitOrderedRange = Request (BtrfsFdatawrite wholeFile) $ \submitted -> case submitted of
  Left _ -> Done submitted
  Right () -> Request (MappingFdatawait wholeFile) $ \writeback ->
    scan (fromIntegral (maxBound :: Word64) `div` 2) (Right ()) `andThen`
      (\ordered -> Done (firstError writeback ordered))
  where
    scan upper result = Request (LookupFirstOrdered upper) $ \found -> case found of
      Nothing -> Done result
      Just extent -> Request (ReadOrderedBounds extent) $ \(offset,bytes) ->
        if offset > fromIntegral (maxBound :: Word64) `div` 2 || offset+bytes <= 0
        then Request (PutOrderedExtent extent) (\() -> Done result)
        else startExtent extent `andThen` \() ->
          -- C reads file_offset again after waiting; retain that interaction.
          Request (ReadOrderedBounds extent) $ \(nextOffset,_) ->
            Request (ReadOrderedIOError extent) $ \failed ->
              Request (PutOrderedExtent extent) $ \() ->
                let result' = if failed then Left EIO else result
                in if nextOffset == 0 then Done result' else scan (nextOffset-1) result'

expandOrdered :: Program a -> Program a
expandOrdered (Done a) = Done a
expandOrdered (Request (BtrfsCall B.StartOrderedOps) k) = startOrderedOps `andThen` (expandOrdered . k)
expandOrdered (Request (BtrfsCall B.WaitOrderedRange) k) = waitOrderedRange `andThen` (expandOrdered . k)
expandOrdered (Request (BtrfsCall B.WaitMappingWriteback) k) =
  Request (MappingFdatawait wholeFile) (expandOrdered . k)
expandOrdered (Request op k) = Request op (expandOrdered . k)
