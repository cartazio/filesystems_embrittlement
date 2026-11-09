-- Author: Carter Schonwald
-- Linux fa4ad798f6f681031775266044ba1b0cf3c670bd block/blk-flush.c.
-- Queue-role projection of the two physical lists. Each public transition
-- covers a mq_flush_lock critical section; ordered emitted effects are queue
-- insertions / request endings, NOT completed device operations. Dispatch,
-- driver tags, request reference lifetimes, BIO restoration, and persistence
-- are outside this projection. finishFlush receives the final-reference status
-- after flush_end_io has applied fq->rq_status, not an arbitrary callback.
module BlockFlushQueue where

import qualified BlockFlush as B
import Control.Monad (foldM)
import Data.Int (Int64)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Word (Word64)

newtype RequestId = RequestId Int deriving (Eq, Ord, Show)
data Effect = IssueFlush [(RequestId,B.Phase)] | QueueData RequestId
  | ContinueData RequestId B.Flags | Finish RequestId B.Status
  deriving (Eq, Ord, Show)

data Queue = Queue
  { pending :: [RequestId]
  , running :: Maybe [RequestId]
  , pendingSince :: Word64
  , timeout :: Word64
  , dataInFlight :: S.Set RequestId
  , sequences :: M.Map RequestId B.Sequence
  } deriving (Eq, Ord, Show)

-- timeout is 5*HZ in the source. Target: 64-bit unsigned long jiffies.
-- As with time_before, comparisons assume separations below half the modulus.
empty :: Word64 -> Queue
empty ticks = Queue [] Nothing 0 ticks S.empty M.empty

timeBefore :: Word64 -> Word64 -> Bool
timeBefore a b = (fromIntegral (a-b) :: Int64) < 0

phaseOf :: Queue -> RequestId -> Either String B.Phase
phaseOf q request = case M.lookup request (sequences q) >>= B.currentPhase of
  Nothing -> Left "missing live sequence phase"
  Just phase -> Right phase

kick :: Word64 -> Queue -> Either String (Queue,[Effect])
kick now q
  | running q /= Nothing || null (pending q) = Right (q,[])
  | not (S.null (dataInFlight q)) && timeBefore now (pendingSince q + timeout q) = Right (q,[])
  | otherwise = do
      members <- traverse (\r -> do p <- phaseOf q r; pure (r,p)) (pending q)
      if any ((== B.DataWrite) . snd) members then Left "data phase in flush list"
      else Right (q {pending = [], running = Just (pending q)},[IssueFlush members])

-- blk_flush_complete_seq always kicks, including after finishing a request.
applyAction :: Word64 -> RequestId -> B.Action -> Queue -> Either String (Queue,[Effect])
applyAction now request action q = do
  let (changed,effects) = case action of
        B.QueueFlush _ state ->
          (q {pending = pending q ++ [request]
             ,pendingSince = if null (pending q) then now else pendingSince q
             ,sequences = M.insert request state (sequences q)},[])
        B.QueueData state ->
          (q {dataInFlight = S.insert request (dataInFlight q)
             ,sequences = M.insert request state (sequences q)},[QueueData request])
        B.EndRequest status ->
          (q {sequences = M.delete request (sequences q)},[Finish request status])
  (next,issued) <- kick now changed
  pure (next,effects ++ issued)

insert :: Word64 -> RequestId -> B.Insertion -> Queue -> Either String (Queue,[Effect])
insert now request insertion q
  | M.member request (sequences q) = Left "request already in flush sequence"
  | otherwise = case insertion of
      B.EndImmediately _ status -> Right (q,[Finish request status])
      B.DirectData flags -> Right (q,[ContinueData request flags])
      -- This special source branch increments data-in-flight without kicking.
      B.StartDataWithPostflush flags state -> Right
        (q {dataInFlight = S.insert request (dataInFlight q)
           ,sequences = M.insert request state (sequences q)},[ContinueData request flags])
      B.StartSequence _ action -> applyAction now request action q

advance :: Word64 -> RequestId -> B.Phase -> B.Status -> Queue -> Either String (Queue,[Effect])
advance now request phase status q = case M.lookup request (sequences q) of
  Nothing -> Left "completion for missing request"
  Just state -> do
    action <- B.completePhase phase status state
    applyAction now request action q

finishData :: Word64 -> RequestId -> B.Status -> Queue -> Either String (Queue,[Effect])
finishData now request status q
  | not (S.member request (dataInFlight q)) = Left "completion without sequenced data in flight"
  | otherwise = advance now request B.DataWrite status
      (q {dataInFlight = S.delete request (dataInFlight q)})

finishFlush :: Word64 -> B.Status -> Queue -> Either String (Queue,[Effect])
finishFlush now status q = case running q of
  Nothing -> Left "completion without running flush"
  Just members ->
    -- Source toggles running_idx BEFORE iterating the old running list.
    -- Each member can kick a new flush within this same locked transition.
    foldM finish (q {running = Nothing},[]) members
  where
    finish (current,emitted) request = do
      phase <- phaseOf current request
      if phase == B.DataWrite then Left "running flush contains data phase"
      else do
        (next,effects) <- advance now request phase status current
        pure (next,emitted ++ effects)
