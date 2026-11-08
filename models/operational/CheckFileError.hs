{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald
-- SC component witnesses. No claim of exhaustive concurrency or LKMM coverage.
module Main where

import Data.Word (Word32)
import qualified Ext4Fsync as E
import FileWriteback

data State = State
  { sharedWord :: Word32, cursorWord :: Word32, locked :: Bool
  , legacyEIO :: Bool, legacyENOSPC :: Bool
  } deriving (Eq, Show)

data Interference = None | OtherObserver | WriterBeforeCAS deriving (Eq)

run :: Interference -> State -> Program a -> (State, a)
run _ s (Done a) = (s, a)
run interference s (Request op k) = case op of
  ReadCursor -> next s (cursorWord s)
  WriteCursor word
    | locked s -> next (s {cursorWord = word}) ()
    | otherwise -> error "cursor store without file lock"
  ReadErrorWord -> next s (sharedWord s)
  CompareExchangeError old new ->
    let actual = if interference == WriterBeforeCAS then 28 else sharedWord s
        updated = if actual == old then new else actual
    in run None (s {sharedWord = updated}) (k actual)
  LockFile
    | locked s -> error "unexpected recursive acquisition"
    | interference == OtherObserver ->
        -- Another invocation acquired and released this same file lock first,
        -- marked errno 5 seen, and advanced the shared file cursor.
        run None (s {sharedWord = 4101, cursorWord = 4101, locked = True}) (k ())
    | otherwise -> next (s {locked = True}) ()
  UnlockFile
    | locked s -> next (s {locked = False}) ()
    | otherwise -> error "unlock without ownership"
  ClearLegacyEIO -> next (s {legacyEIO = False}) ()
  ClearLegacyENOSPC -> next (s {legacyENOSPC = False}) ()
  _ -> error "unexpanded or unrelated interaction"
  where next s' a = run interference s' (k a)

main :: IO ()
main = do
  let initial = State 5 0 False True True
      twice = expandErrorObservation $
        Request ObserveError $ \a -> Request ObserveError $ \b -> Done (a,b)
      check label condition = if condition then pure () else error label
      (consumed, pair) = run None initial twice
  check "first observation consumes notification" (pair == (Left E.EIO, Right ()))
  check "flags cleared and lock released"
    (not (locked consumed || legacyEIO consumed || legacyENOSPC consumed))
  let (_, independent) = run None (consumed {cursorWord = 0}) observeError
  check "independent old cursor still observes" (independent == Left E.EIO)
  let (_, competed) = run OtherObserver initial observeError
  check "slow path rereads cursor after lock acquisition" (competed == Right ())
  let (raced, racePair) = run WriterBeforeCAS initial twice
  check "lost CAS preserves first observation and subsequent error"
    (racePair == (Left E.EIO, Left E.ENOSPC) && cursorWord raced == sharedWord raced)
  let (_, clean) = run None (State 0 0 False True True) observeError
  check "fast path returns success" (clean == Right ())
  putStrLn "File error observation: consumption, independent cursor, lock race, CAS race passed."
