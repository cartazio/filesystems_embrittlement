-- Author: Carter Schonwald
-- Linux fa4ad798f6f681031775266044ba1b0cf3c670bd:
-- blk-core.c flush-BIO filter; blk-flush.c blk_insert_flush and
-- blk_flush_complete_seq. Per-request control, not the shared flush queue or
-- device persistence semantics. Kernel flags not mentioned here are preserved.
module BlockFlush where

import Data.List (find)
import qualified Data.Set as S
import Data.Word (Word8)
import LinuxResult

data Flags = Flags { preflush :: Bool, fua :: Bool, synchronous :: Bool }
  deriving (Eq, Ord, Show)
data Features = Features { writeCache :: Bool, nativeFua :: Bool }
  deriving (Eq, Ord, Show)
data Phase = Preflush | DataWrite | Postflush deriving (Eq, Ord, Show)
newtype Status = Status Word8 deriving (Eq, Ord, Show)

-- blk-core.c blk_errors uses DESIGNATED status indices, not table order.
-- Numeric errno values here use the inspected asm-generic/x86 ABI. Index 18
-- is an unassigned, zero-initialized slot in this revision, so it maps to 0;
-- this is not a claim that a driver may legitimately return that status.
-- Out-of-range statuses warn and return EIO in C; diagnostics are omitted.
statusResult :: Status -> Result
statusResult (Status status) = case status of
  0 -> Right ()
  1 -> Left (OtherErrno 95)
  2 -> Left (OtherErrno 110)
  3 -> Left ENOSPC
  4 -> Left (OtherErrno 67)
  5 -> Left (OtherErrno 121)
  6 -> Left (OtherErrno 52)
  7 -> Left (OtherErrno 61)
  8 -> Left (OtherErrno 84)
  9 -> Left ENOMEM
  10 -> Left EIO
  11 -> Left (OtherErrno 78)
  12 -> Left (OtherErrno 11)
  13 -> Left (OtherErrno 16)
  14 -> Left (OtherErrno 109)
  15 -> Left (OtherErrno 75)
  16 -> Left (OtherErrno 19)
  17 -> Left (OtherErrno 62)
  18 -> Right ()
  19 -> Left (OtherErrno 22)
  _ -> Left EIO

-- This filter is reached only after earlier submission validation succeeds,
-- for a WRITE or ZONE_APPEND bio. An actual REQ_OP_FLUSH bio is rejected
-- elsewhere: the block flush queue synthesizes that operation as a request.
data BioFilter = CompleteBio Status | ContinueBio Flags deriving (Eq, Show)

filterFlushBio :: Bool -> Bool -> Flags -> BioFilter
filterFlushBio cache hasData flags
  | (preflush flags || fua flags) && not cache =
      if hasData then ContinueBio (flags {preflush = False, fua = False})
      else CompleteBio (Status 0)
  | otherwise = ContinueBio flags

data Sequence = Sequence { completed :: S.Set Phase } deriving (Eq, Ord, Show)
data Action = QueueFlush Phase Sequence | QueueData Sequence | EndRequest Status
  deriving (Eq, Ord, Show)
data Insertion
  = EndImmediately Flags Status
  | DirectData Flags
  | StartDataWithPostflush Flags Sequence
  | StartSequence Flags Action
  deriving (Eq, Show)

actions :: [Phase]
actions = [Preflush, DataWrite, Postflush]

-- Pure control decision from blk_insert_flush. StartDataWithPostflush means
-- initialize the sequence handler, count a data request in flight, and let
-- the caller continue dispatch. StartSequence consumes the request.
insertFlush :: Features -> Bool -> Flags -> Insertion
insertFlush features hasData flags =
  let policy = S.fromList $
        [DataWrite | hasData]
        ++ [Preflush | writeCache features && preflush flags]
        ++ [Postflush | writeCache features && fua flags && not (nativeFua features)]
      driver = flags {preflush = False, fua = fua flags && nativeFua features, synchronous = True}
      disabled = S.fromList actions S.\\ policy
      state = Sequence disabled
  in case S.toAscList policy of
    [] -> EndImmediately driver (Status 0)
    [DataWrite] -> DirectData driver
    [DataWrite, Postflush] -> StartDataWithPostflush driver state
    _ -> StartSequence driver (nextAction state (Status 0))

-- The kernel BUG_ON forbids completing an already-completed phase. Invalid
-- caller transitions are surfaced rather than silently admitted to the graph.
completePhase :: Phase -> Status -> Sequence -> Either String Action
completePhase phase status state
  | S.member phase (completed state) = Left "phase already completed or disabled"
  | currentPhase state /= Just phase = Left "completion does not match current phase"
  | otherwise = Right (nextAction (Sequence (S.insert phase (completed state))) status)

currentPhase :: Sequence -> Maybe Phase
currentPhase state = find (`S.notMember` completed state) actions

nextAction :: Sequence -> Status -> Action
nextAction state status
  | status /= Status 0 = EndRequest status
  | otherwise = case currentPhase state of
      Nothing -> EndRequest (Status 0)
      Just DataWrite -> QueueData state
      Just phase -> QueueFlush phase state
