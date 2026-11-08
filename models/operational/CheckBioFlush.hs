{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald
-- Composed wrapper witnesses. Submission validation succeeds; device completion
-- timing/status are supplied, while filtering and request policy use BlockFlush.
-- This is not a full submit_bio/flush-queue or physical-device interpreter.
module Main where

import BioFlush
import FileWriteback
import qualified BlockFlush as B
import qualified Ext4Fsync as E
import qualified XfsFsync as X
import LinuxResult

data Mode = NoCache | DuringSubmit B.Status | AfterSubmit B.Status deriving Show
data S = S
  { device :: Maybe Device, flags :: B.Flags, privateSet :: Bool, callbackSet :: Bool
  , completionReady :: Bool, returnedFromSubmit :: Bool, waited :: Bool
  , status :: B.Status, pending :: Maybe (B.Sequence, B.Status)
  } deriving Show

initial :: S
initial = S Nothing (B.Flags False False False) False False False False False (B.Status 0) Nothing

complete :: S -> B.Status -> S
complete s code
  | privateSet s && callbackSet s = s {status = code, completionReady = True, pending = Nothing}
  | otherwise = error "completion callback used before setup"

finishSequence :: S -> B.Sequence -> B.Status -> S
finishSequence s sequenceState code = case B.completePhase B.Preflush code sequenceState of
  Right (B.EndRequest result) -> complete s result
  _ -> error "empty flush did not finish after preflush"

run :: Mode -> S -> Program Result -> ([String], S, Result)
run _ s (Done a) = ([], s, a)
run mode s (Request op k) = case op of
  Ext4FilesystemDevice -> next s (Device 7) ["ext4 target"]
  XfsFileDataDevice -> next s (Device 9) ["XFS data target"]
  InitializeFlushBio dev -> next (s {device = Just dev, flags = B.Flags True False False}) (Bio 0) ["init BIO"]
  InitializeBioCompletion _ -> next s (Completion 0) ["init completion"]
  SetBioPrivateCompletion _ _ -> next (s {privateSet = True}) () ["install private"]
  SetBioWaitCallback _ -> next (s {callbackSet = True}) () ["install callback"]
  SetBioSynchronous _ -> next (s {flags = (flags s) {B.synchronous = True}}) () ["set sync"]
  SubmitBio _
    | not (privateSet s && callbackSet s && B.synchronous (flags s)) -> error "submit before setup"
    | otherwise ->
        let cache = case mode of NoCache -> False; _ -> True
        in case B.filterFlushBio cache False (flags s) of
          B.CompleteBio result -> next ((complete s result) {returnedFromSubmit = True}) () ["submit", "inline callback"]
          B.ContinueBio filtered -> case B.insertFlush (B.Features cache True) False filtered of
            B.StartSequence _ (B.QueueFlush B.Preflush sequenceState) -> case mode of
              NoCache -> error "no-cache flush unexpectedly dispatched"
              DuringSubmit code -> next ((finishSequence s sequenceState code) {returnedFromSubmit = True}) ()
                ["submit", "queue preflush", "inline callback"]
              AfterSubmit code -> next (s {returnedFromSubmit = True, pending = Just (sequenceState,code)}) ()
                ["submit", "queue preflush"]
            _ -> error "unexpected empty-flush policy"
  WaitBioCompletion _
    | not (returnedFromSubmit s) -> error "wait before submit"
    | completionReady s -> next (s {completionReady = False, waited = True}) () ["consume completion"]
    | otherwise -> case pending s of
        Just (sequenceState,code) -> next ((finishSequence s sequenceState code) {completionReady = False, waited = True}) ()
          ["later callback", "consume completion"]
        Nothing -> error "wait has no completion producer"
  ReadBioStatus _
    | waited s -> next s (status s) ["read final status"]
    | otherwise -> error "status observed before completion wait"
  NeedsWriteback -> next s False []
  ObserveError -> next s (Right ()) []
  Ext4Call E.EmergencyState -> next s (Right ()) []
  Ext4Call E.ReadOnlyMount -> next s False []
  Ext4Call E.HasJournal -> next s True []
  Ext4Call E.SyncJournal -> next s (Right (), True) []
  XfsCall X.IsShutdown -> next s False []
  XfsCall X.ClearTruncatedFlag -> next s () []
  XfsCall X.HasLogItem -> next s False []
  _ -> error "unexpected or unexpanded interaction"
  where next s' answer events = let (rest, final, result) = run mode s' (k answer) in (events ++ rest, final, result)

main :: IO ()
main = do
  let check name ok = if ok then pure () else error name
      ext4 = expandDeviceFlush (expand (Range 0 4095) E.ext4SyncFile)
      xfs = expandDeviceFlush (expandXfs (Range 0 4095) (X.xfsSyncFile False))
      (early, se, re) = run NoCache initial ext4
      (late, sl, rl) = run (AfterSubmit (B.Status 10)) initial xfs
      (inline, _, ri) = run (DuringSubmit (B.Status 3)) initial ext4
  check "no-cache completion before submission returns, without a flush command"
    (re == Right () && "inline callback" `elem` early && not ("queue preflush" `elem` early)
     && device se == Just (Device 7) && waited se)
  check "XFS data-target flush observes later device error"
    (rl == Left EIO && "later callback" `elem` late && device sl == Just (Device 9) && waited sl)
  check "inline device completion propagates ENOSPC"
    (ri == Left ENOSPC && "inline callback" `elem` inline)
  check "block status is not errno" (B.statusResult (B.Status 5) == Left (OtherErrno 121))
  check "device timeout status survives wrapper" (B.statusResult (B.Status 2) == Left (OtherErrno 110))
  check "pinned C table reserved hole and out-of-range behavior"
    (B.statusResult (B.Status 18) == Right () && B.statusResult (B.Status 255) == Left EIO)
  putStrLn "Filesystem-to-BIO flush witnesses passed: target selection, inline/later completion, filtering and errors."
