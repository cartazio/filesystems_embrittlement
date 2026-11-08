{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald
-- Controlled traversal/restart witnesses, not a reachable CIL writer model.
module Main where

import FileWriteback
import XfsLog

data Frame = Frame
  { current :: CheckpointSequence, empty :: Bool, shutdown :: Bool
  , contexts :: [(CilContext, CheckpointSequence, LogSequence)] }
  deriving Show

run :: Frame -> [Frame] -> Bool -> Program a -> ([String], a)
run _ remaining held (Done a)
  | held = error "CIL lock leaked"
  | not (null remaining) = error "unused supplied push state"
  | otherwise = ([], a)
run frame remaining held (Request op k) = case op of
  RequestCilPush target
    | held -> error "push requested with traversal lock held"
    | otherwise -> case remaining of
        nextFrame : rest -> add ("push " ++ show target) (run nextFrame rest held (k ()))
        [] -> error "unbounded or unexpected restart"
  LockCilPush
    | held -> error "recursive CIL lock"
    | otherwise -> add "lock" (run frame remaining True (k ()))
  UnlockCilPush -> owned $ add "unlock" (run frame remaining False (k ()))
  WaitCilCommitAndUnlock -> owned $ add "wait commit" (run frame remaining False (k ()))
  ReadCommittingContexts -> owned $ next "read list" [c | (c,_,_) <- contexts frame]
  ReadContextSequence ctx -> owned $ next ("sequence " ++ show ctx) (fst (findContext ctx))
  ReadContextCommitLSN ctx -> owned $ next ("LSN " ++ show ctx) (snd (findContext ctx))
  ReadCurrentCilSequence -> next "read current" (current frame)
  ReadCilEmpty -> owned $ next "read empty" (empty frame)
  ReadLogShutdown -> owned $ next "read shutdown" (shutdown frame)
  _ -> error "unexpected or unexpanded interaction"
  where
    next label answer = add label (run frame remaining held (k answer))
    owned value | held = value
                | otherwise = error "traversal without CIL lock"
    findContext ctx = case [(seqno, lsn) | (c,seqno,lsn) <- contexts frame, c == ctx] of
      [value] -> value
      _ -> error "invalid context identity"
    add label (labels, a) = (label : labels, a)

main :: IO ()
main = do
  let context n lsn = (CilContext n, CheckpointSequence n, LogSequence lsn)
      frame n cs = Frame (CheckpointSequence n) False False cs
      perform target frames = case frames of
        first : _ -> run first frames False
          (expandCilForce (Request (PushCilSequence (CheckpointSequence target)) Done))
        [] -> error "no fixture frames"
      check name ok = if ok then pure () else error name
      older = perform 7 [frame 8 [context 6 0], frame 8 [context 7 100]]
      future = perform 7 [frame 9 [context 8 0]]
      pending = perform 7 [frame 7 [], frame 8 [context 7 100]]
      noWork = perform 7 [(frame 7 []) {empty = True}]
      stopped = perform 7 [(frame 8 [context 7 0]) {shutdown = True}]
      stoppedEmpty = perform 7 [(frame 8 []) {shutdown = True}]
      selectCurrent = perform 0 [(frame 7 []) {empty = True}]
      -- Deliberately a control-flow fixture: writer ordering/reachability is
      -- not established for a selected target followed by an unfinished older
      -- context. It checks C's local-variable retention across goto restart.
      retained = perform 7 [frame 8 [context 7 100, context 6 0], frame 8 []]
  check "older unfinished checkpoint causes wait and fresh traversal"
    (snd older == Just (LogSequence 100) && "wait commit" `elem` fst older
     && filter (== "read list") (fst older) == ["read list", "read list"])
  check "newer checkpoint skipped without reading its unfinished LSN"
    (snd future == Nothing && not ("LSN CilContext 8" `elem` fst future)
     && not ("wait commit" `elem` fst future))
  check "not-yet-started dirty push retries without commit wait"
    (snd pending == Just (LogSequence 100) && not ("wait commit" `elem` fst pending))
  check "unchanged empty CIL has no commit LSN" (snd noWork == Nothing)
  check "shutdown inside traversal returns zero LSN" (snd stopped == Just (LogSequence 0))
  check "empty list does not execute per-context shutdown check"
    (snd stoppedEmpty == Nothing && not ("read shutdown" `elem` fst stoppedEmpty))
  check "zero requested sequence samples current sequence"
    (snd selectCurrent == Nothing && "push CheckpointSequence 7" `elem` fst selectCurrent)
  check "selected LSN local survives restart" (snd retained == Just (LogSequence 100))
  putStrLn "CIL traversal witnesses passed: older/future contexts, restart, sentinel and captured-local behavior."
