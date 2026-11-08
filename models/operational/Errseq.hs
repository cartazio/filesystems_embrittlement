-- Author: Carter Schonwald
-- Linux fa4ad798f6f681031775266044ba1b0cf3c670bd, lib/errseq.c.
-- Explicit shared-word reads and compare/exchanges. Sequentially consistent
-- interleavings only; not a Linux memory-model proof. Caller serializes access
-- to each cursor, as required by errseq_check_and_advance.
module Errseq
  ( ErrorCode, errorCode, errorNumber, SetPC (..), AdvancePC (..), View (..)
  , sample, check, startSet, stepSet, stepAdvance, view
  ) where

import Data.Bits ((.&.), (.|.), complement, shiftR)
import Data.Word (Word32)

newtype ErrorCode = ErrorCode Word32 deriving (Eq, Ord, Show)

errorNumber :: ErrorCode -> Word32
errorNumber (ErrorCode n) = n

errorCode :: Word32 -> Maybe ErrorCode
errorCode n | n > 0 && n <= 4095 = Just (ErrorCode n)
            | otherwise = Nothing

seenBit, errnoMask, counterIncrement :: Word32
seenBit = 4096
errnoMask = 4095
counterIncrement = 8192

data View = View { counter :: Word32, seen :: Bool, errno :: Word32 }
  deriving (Eq, Show)

view :: Word32 -> View
view word = View (word `shiftR` 13) (word .&. seenBit /= 0) (word .&. errnoMask)

sample :: Word32 -> Word32
sample word = if word .&. seenBit == 0 then 0 else word

check :: Word32 -> Word32 -> Int
check shared cursor = if shared == cursor then 0 else negativeErrno shared

negativeErrno :: Word32 -> Int
negativeErrno word = negate (fromIntegral (word .&. errnoMask))

-- SetDone carries the C function's debugging return, not an observer cursor.
data SetPC = SetRead ErrorCode | SetCAS ErrorCode Word32 Word32 | SetDone Word32
  deriving (Eq, Ord, Show)

startSet :: ErrorCode -> SetPC
startSet = SetRead

prepareSet :: ErrorCode -> Word32 -> SetPC
prepareSet code@(ErrorCode e) old =
  let base = (old .&. complement (errnoMask .|. seenBit)) .|. e
      new = if old .&. seenBit /= 0 then base + counterIncrement else base
  in if new == old then SetDone new else SetCAS code old new

stepSet :: Word32 -> SetPC -> (Word32, SetPC)
stepSet shared pc = case pc of
  SetRead code -> (shared, prepareSet code shared)
  SetCAS code old new
    | shared == old -> (new, SetDone shared)
    | shared == new -> (shared, SetDone shared)
    | otherwise -> (shared, prepareSet code shared)
  SetDone _ -> (shared, pc)

-- The reader keeps its observed value even if its compare/exchange loses.
-- AdvanceStore is separate: the shared word and the caller cursor are distinct.
data AdvancePC
  = AdvanceRead Word32
  | AdvanceCAS Word32 Word32
  | AdvanceStore Word32
  | AdvanceDone Int Word32
  deriving (Eq, Ord, Show)

stepAdvance :: Word32 -> AdvancePC -> (Word32, AdvancePC)
stepAdvance shared pc = case pc of
  AdvanceRead cursor
    | shared == cursor -> (shared, AdvanceDone 0 cursor)
    | otherwise ->
        let new = shared .|. seenBit
        in (shared, if new == shared then AdvanceStore new else AdvanceCAS shared new)
  AdvanceCAS old new -> (if shared == old then new else shared, AdvanceStore new)
  AdvanceStore new -> (shared, AdvanceDone (negativeErrno new) new)
  AdvanceDone _ _ -> (shared, pc)
