{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald
-- Branch witnesses, not a differential check against compiled Linux C.
module Main where

import qualified Ext4Fsync as E
import qualified XfsFsync as X
import FileWriteback

run :: Bool -> E.Result -> E.Result -> Program E.Result -> ([String], E.Result)
run needed submission observed = go
  where
    go (Done result) = ([], result)
    go (Request op resume) = case op of
      NeedsWriteback -> add "needs" (go (resume needed))
      ReadMappingPageCount -> add "resident-pages" (go (resume (if needed then 1 else 0)))
      SubmitRange _ -> add "submit" (go (resume submission))
      WaitRange _ -> add "wait" (go (resume ()))
      ObserveError -> add "observe" (go (resume observed))
      Ext4Call E.EmergencyState -> go (resume (Right ()))
      Ext4Call E.ReadOnlyMount -> go (resume False)
      Ext4Call _ -> error "unexpected metadata/flush call on failed writeback"
      _ -> error "expanded error interaction in branch-only interpreter"
    add label (events, result) = (label : events, result)

main :: IO ()
main = do
  let range = Range 0 4095
      observed = Left E.ENOMEM
      check label actual expected =
        if actual == expected then pure () else error (label ++ show actual)
  check "empty" (run True (Left E.EIO) observed (writeAndWait (Range 1 0)))
    ([], Right ())
  check "clean mapping observes errors" (run False (Right ()) observed (writeAndWait range))
    (["needs", "observe"], observed)
  check "EIO skips wait" (run True (Left E.EIO) observed (writeAndWait range))
    (["needs", "submit", "observe"], Left E.EIO)
  check "ENOSPC still waits" (run True (Left E.ENOSPC) observed (writeAndWait range))
    (["needs", "submit", "wait", "observe"], Left E.ENOSPC)
  check "success observes" (run True (Right ()) observed (writeAndWait range))
    (["needs", "submit", "wait", "observe"], observed)
  check "caller checks observer again" (run True (Left E.EIO) observed
    (expand range E.ext4SyncFile))
    (["needs", "submit", "observe", "observe"], Left E.EIO)
  check "XFS returns after writeback error without another observer check"
    (run True (Left E.EIO) observed (expandXfs range (X.xfsSyncFile False)))
    (["needs", "submit", "observe"], Left E.EIO)
  check "resident mapping enters submission" (run True (Right ()) (Right ())
    (expandMappingQuery (writeAndWait range)))
    (["resident-pages", "submit", "wait", "observe"], Right ())
  check "empty mapping still observes errors" (run False (Right ()) observed
    (expandMappingQuery (writeAndWait range)))
    (["resident-pages", "observe"], observed)
  putStrLn "File writeback branch and caller-composition witnesses passed."
