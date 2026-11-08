{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald
-- Checks the mapping_set_error composition, including an observer interposed
-- between errseq publication and legacy-flag publication. SC only.
module Main where

import Data.Word (Word32)
import qualified Errseq as ES
import qualified Ext4Fsync as E
import FileWriteback

data S = S { mappingWord :: Word32, superWord :: Word32, cursor :: Word32
           , eio :: Bool, enospc :: Bool, hostPresent :: Bool }
  deriving (Eq, Show)

eval :: S -> Op a -> (S, a)
eval s op = case op of
  ReadErrorWord -> (s, mappingWord s)
  CompareExchangeError old new ->
    (s {mappingWord = if mappingWord s == old then new else mappingWord s}, mappingWord s)
  MappingHasHost -> (s, hostPresent s)
  ReadSuperblockError -> (s, superWord s)
  CompareExchangeSuperblockError old new ->
    (s {superWord = if superWord s == old then new else superWord s}, superWord s)
  ReadCursor -> (s, cursor s)
  WriteCursor word -> (s {cursor = word}, ())
  LockFile -> (s, ()) -- only one observer in this witness
  UnlockFile -> (s, ())
  SetLegacyEIO -> (s {eio = True}, ())
  SetLegacyENOSPC -> (s {enospc = True}, ())
  ClearLegacyEIO -> (s {eio = False}, ())
  ClearLegacyENOSPC -> (s {enospc = False}, ())
  _ -> error "unexpanded interaction"

run :: S -> Program a -> (S, a)
run s (Done a) = (s, a)
run s (Request op k) = let (s', a) = eval s op in run s' (k a)

-- Pause exactly after mapping errseq publication and before host query.
pause :: S -> Program () -> (S, Program ())
pause s p@(Request MappingHasHost _) = (s, p)
pause s (Request op k) = let (s', a) = eval s op in pause s' (k a)
pause _ (Done ()) = error "publication ended before expected suspension"

main :: IO ()
main = do
  let zero = S 0 0 0 False False True
      code n = case ES.errorCode n of Just e -> e; Nothing -> error "invalid fixture errno"
      check label ok = if ok then pure () else error label
      (published, ()) = run zero (recordMappingError (code 28))
  check "both sequences receive ENOSPC before legacy flag"
    (mappingWord published == 28 && superWord published == 28 && enospc published && not (eio published))
  let (noHost, ()) = run (zero {hostPresent = False}) (recordMappingError (code 5))
  check "hostless mapping skips superblock" (superWord noHost == 0 && mappingWord noHost == 5 && eio noHost)
  let (partial, remaining) = pause zero (recordMappingError (code 5))
      (observed, first) = run partial observeError
      (finished, ()) = run observed remaining
      (lastState, second) = run finished observeError
  check "observer can consume mapping notification before legacy publication"
    (first == Left E.EIO && second == Right () && eio finished && not (eio lastState))
  check "superblock has independent unconsumed error"
    (ES.check (superWord lastState) 0 == -5)
  putStrLn "Error publication: distinct mapping/superblock sequences and interposed observer passed."
