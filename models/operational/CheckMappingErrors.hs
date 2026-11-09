{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald
-- Error-object schedules with an explicitly empty writeback range fixture.
module Main where
import FileWriteback
import qualified ErrorMachine as E
import qualified OrderedErrorObject as O
import qualified Errseq
import qualified Data.Map.Strict as M
import LinuxResult
import Control.Monad (unless)

run :: E.World -> Program a -> (a,E.World)
run w (Done a) = (a,w)
run w (Request (WaitRange _) k) = run w (k ()) -- fixture: no pending folios
run w (Request op k) = case E.evaluate (E.Actor 1) (E.MappingId 1) (Just (E.FileId 1)) w op of
  Nothing -> error "unexpected file-lock contention"
  Just (_,w',answer) -> run w' (k answer)

main :: IO ()
main = do
  let code = case Errseq.errorCode 5 of Just c -> c; Nothing -> error "bad errno"
      initial = O.errors O.initial
      ((),published) = run initial (recordMappingError code)
      (mappingResult,cleared) = run published
        (expandMappingWait (perform (MappingFdatawait (Range 0 4095))))
      (fileResult,_) = run cleared observeError
      (fileFirst,consumed) = run published observeError
      (mappingAfterFile,_) = run consumed checkMappingErrors
      check label ok = unless ok (error label)
  check "mapping check consumes flags but not file cursor"
    (mappingResult==Left EIO && fileResult==Left EIO
      && E.cursor (E.files cleared M.! E.FileId 1)==0)
  check "file observation also clears mapping flags"
    (fileFirst==Left EIO && mappingAfterFile==Right ())
  let both = published {E.mappings=M.adjust (\mapping -> mapping {E.legacyENOSPC=True}) (E.MappingId 1) (E.mappings published)}
      (precedence,afterBoth) = run both checkMappingErrors
      m = E.mappings afterBoth M.! E.MappingId 1
  check "EIO takes precedence while both flags are cleared"
    (precedence==Left EIO && not (E.legacyEIO m) && not (E.legacyENOSPC m))
  -- Reader A sees ENOSPC, pauses before test-and-clear. B consumes both.
  case checkMappingErrors of
    Request op k -> case E.evaluate (E.Actor 1) (E.MappingId 1) Nothing both op of
      Just (_,paused,present) -> do
        let (winner,later) = run paused checkMappingErrors
            (loser,_) = run later (k present)
        check "preliminary read does not reserve an error" (winner==Left EIO && loser==Right ())
      Nothing -> error "flag read blocked"
    Done _ -> error "missing flag read"
  putStrLn "Mapping flags and file cursor differ: mapping-first reports EIO twice, file-first clears flags; EIO precedence and competing clear checked."
