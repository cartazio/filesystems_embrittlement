{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald
-- Restricted composition: empty, unchained flush BIOs on one device/queue;
-- successful submission validation/allocation, fixed live stack objects, SC.
-- Reuses BioFlush.flushStep and BlockFlushQueue, rather than prescribing
-- callback timing. Device completion remains an external action. Queue Finish
-- projects restore_request -> blk_mq_end_request -> blk_update_request ->
-- bio_endio -> bio_wait_end_io -> complete. No integrity/crypto/cgroup work.
-- Submission is one transition: inline no-cache completion is represented;
-- reentrant cached-device completion inside submit is not separately exposed.
module BioFlushMachine where

import qualified Data.Map.Strict as M
import Data.Word (Word64)
import qualified BioFlush as F
import qualified BlockFlush as B
import qualified BlockFlushQueue as Q
import FileWriteback (Bio(..),Completion(..),Device(..),Op(..),Program(..))

newtype Actor = Actor Word64 deriving (Eq,Ord,Show)
data BioState = BioState
  { flags :: B.Flags, private :: Maybe Completion, callback :: Bool
  , status :: B.Status, submitted :: Bool, ended :: Bool, waited :: Bool
  } deriving (Eq,Ord,Show)
data World = World
  { actors :: M.Map Actor F.FlushPC, bios :: M.Map Bio BioState
  , notifications :: M.Map Completion Bool, queue :: Q.Queue
  , features :: B.Features
  } deriving (Eq,Ord,Show)

initial :: B.Features -> [Actor] -> World
initial caps ids = World (M.fromList [(a,F.InitBio (Device 0)) | a <- ids])
  M.empty M.empty (Q.empty 500) caps

requestId :: Bio -> Q.RequestId
requestId (Bio n) = Q.RequestId (fromIntegral n)

finishBio :: Bio -> B.Status -> World -> World
finishBio bio code w
  | ended b = error "duplicate BIO callback"
  | not (callback b) = error "missing BIO callback"
  | otherwise = case private b of
      Nothing -> error "missing completion object"
      Just c -> w {bios = M.insert bio (b {ended = True, status = if code == B.Status 0 then status b else code}) (bios w)
                  ,notifications = M.insert c True (notifications w)}
  where b = bios w M.! bio

applyEffects :: World -> [Q.Effect] -> World
applyEffects = foldl apply
  where
    apply w (Q.Finish (Q.RequestId n) code) = finishBio (Bio (fromIntegral n)) code w
    apply w (Q.IssueFlush _) = w
    apply _ _ = error "data effect in empty flush composition"

completeDeviceFlush :: B.Status -> World -> World
completeDeviceFlush code w = case Q.finishFlush 0 code (queue w) of
  Left reason -> error reason
  Right (q,effects) -> applyEffects (w {queue = q}) effects

stepActor :: Actor -> World -> Maybe World
stepActor actor w = case actors w M.! actor of
  F.FlushReturned _ -> Nothing
  pc -> case F.flushStep pc of
    Done _ -> error "unexpected local flush step"
    Request op k -> do
      (w',answer) <- primitive actor w op
      case k answer of
        Done pc' -> Just (w' {actors = M.insert actor pc' (actors w')})
        _ -> error "more than one primitive in flush step"

primitive :: Actor -> World -> Op a -> Maybe (World,a)
primitive (Actor n) w op = case op of
  InitializeFlushBio (Device 0) ->
    Just (w {bios = M.insert (Bio n) (BioState (B.Flags True False False) Nothing False (B.Status 0) False False False) (bios w)},Bio n)
  InitializeBioCompletion _ -> Just (w {notifications = M.insert (Completion n) False (notifications w)},Completion n)
  SetBioPrivateCompletion bio c -> changed bio (\b -> b {private = Just c})
  SetBioWaitCallback bio -> changed bio (\b -> b {callback = True})
  SetBioSynchronous bio -> changed bio (\b -> b {flags = (flags b) {B.synchronous = True}})
  SubmitBio bio ->
    let b = bios w M.! bio
        submittedWorld = w {bios = M.insert bio (b {submitted = True}) (bios w)}
    in if submitted b || not (callback b && B.synchronous (flags b)) then error "invalid BIO submission"
       else case B.filterFlushBio (B.writeCache (features w)) False (flags b) of
         B.CompleteBio code -> Just (finishBio bio code submittedWorld,())
         B.ContinueBio filtered -> case Q.insert 0 (requestId bio) (B.insertFlush (features w) False filtered) (queue w) of
           Left reason -> error reason
           Right (q,effects) -> Just (applyEffects (submittedWorld {queue = q}) effects,())
  WaitBioCompletion c -> case M.lookup c (notifications w) of
    Just True -> Just (w {notifications = M.insert c False (notifications w)
                        ,bios = M.adjust (\b -> b {waited = True}) (Bio n) (bios w)},())
    Just False -> Nothing
    Nothing -> error "wait on uninitialized completion"
  ReadBioStatus bio -> let b = bios w M.! bio in
    if waited b && ended b then Just (w,status b) else error "status read before completion wait"
  _ -> error "operation outside single-device empty-flush machine"
  where
    changed bio f = Just (w {bios = M.adjust f bio (bios w)},())
