{-# LANGUAGE GADTs, RankNTypes #-}
-- Author: Carter Schonwald
-- A file description is presented by what it answers and its continuation.
-- The finite representation is for this experiment, not an API for Linux.
module Observations
  ( World(..), worlds, Op(..), File(..), initialFile, Status(..), Bytes(..),
    State, initial, step, Action(..), actionName, parseAction, answer, transition,
    follow, validReply, scope ) where

import Data.List (intercalate)
import KernelAppend
import Text.Read (readMaybe)

data World = World { dataError :: Bool, early :: Bool, evicts :: Bool }
  deriving (Eq,Ord,Show)
worlds :: [World]
worlds = [World f b e | f <- bs, b <- bs, e <- bs] where bs = [False,True]

data Status = OK | EIO deriving (Eq,Show)
data Bytes = Empty | AtEOF | Bytes [(Char,Integer)] deriving (Eq,Show)
data Op a where
  AppendB :: Op Integer             -- one buffered pwrite at original EOF
  StatSize :: Op Integer
  Pread :: Integer -> Integer -> Op Bytes
  Fsync :: Op Status
  DontNeed :: Op Status              -- advisory; eviction is not implied by success
  FinishWriteback :: Op ()           -- environment step, not an application syscall
  CleanRemount :: Op ()              -- close, clean unmount, mount and reopen

newtype File = File { observe :: forall a. Op a -> Either String (a,File) }

data Phase = Original | PendingWriteback | Finished deriving (Eq,Ord,Show)
data Backing = HoleOrUnwritten | ContainsB | Unspecified deriving (Eq,Ord,Show)
data State = S { phase :: Phase, visible :: Integer, recordSize :: Integer,
                 cachedB :: Bool, backing :: Backing, notice :: Notice,
                 canRemount :: Bool } deriving (Eq,Ord,Show)
initial :: State
initial = S Original block block False HoleOrUnwritten Clean True

initialFile :: Book -> Path -> World -> File
initialFile book path world = unfold initial where
  unfold s = File $ \op -> do
    (r,t) <- step book path world s op
    pure (r,unfold t)

-- This is the named application/environment boundary. The recorded-size,
-- conversion and notification functions below come from the parsed C.
step :: Book -> Path -> World -> State -> Op a -> Either String (a,State)
step book path world s op = case op of
  AppendB | phase s /= Original -> Left "only one append in this slice"
          | otherwise -> let t = s {phase=PendingWriteback,visible=2*block,cachedB=True,canRemount=False}
                         in Right (block, if early world then finish t else t)
  StatSize -> Right (visible s,s)
  Pread offset count
    | offset < 0 || count < 0 -> Left "outside the nonnegative pread range"
    | count == 0 -> Right (Empty,s)
    | offset >= visible s -> Right (AtEOF,s)
    | otherwise ->
        let end = min (offset+count) (visible s)
            prefix = max 0 (min block end - offset)
            tailLen = max 0 (end - max block offset)
            tailByte = if cachedB s || backing s == ContainsB then 'B' else '0'
        in if tailLen > 0 && not (cachedB s) && backing s == Unspecified
           then Left "mapped bytes after failed completion have no specified contents"
           else Right (Bytes (filter ((>0) . snd) [('A',prefix),(tailByte,tailLen)]),s)
  FinishWriteback -> Right ((),finish s)
  Fsync -> let t = finish s
               (rc,n) = observeNotice book (notice t)
           in case rc of
                0  -> Right (OK, t {notice=n,canRemount=True})
                -5 -> Right (EIO,t {notice=n,canRemount=False})
                _  -> Left ("unexpected observer return " ++ show rc)
  DontNeed -> Right (OK, if evicts world && phase s == Finished then s {cachedB=False} else s)
  CleanRemount | not (canRemount s) -> Left "clean publication/reopen only modeled after a successful sync"
               | otherwise -> Right ((),s {visible=recordSize s,cachedB=False,notice=Clean})
  where
    finish t | phase t /= PendingWriteback = t
             | otherwise = let d = delta book path (dataError world)
                               after | not (tailInstalled d) = HoleOrUnwritten
                                     | dataError world = Unspecified
                                     | otherwise = ContainsB
                           in t {phase=Finished,recordSize=recorded d,backing=after,
                                 notice=if completionError d == 0 then Clean else PendingEIO}

-- CLI/wire vocabulary. Typed observations above do not depend on text or TLC.
data Action = Append | Stat | ReadAt Integer Integer | Sync | Advise | Settle | Remount
  deriving (Eq,Ord,Show)
actionName :: Action -> String
actionName a = case a of
  Append -> "append"; Stat -> "stat"; Sync -> "sync"; Advise -> "advise"; Settle -> "settle"
  Remount -> "remount"; ReadAt x n -> "read:" ++ show x ++ ":" ++ show n
parseAction :: String -> Either String Action
parseAction a = case a of
  "append" -> pure Append; "stat" -> pure Stat; "sync" -> pure Sync; "advise" -> pure Advise
  "settle" -> pure Settle; "remount" -> pure Remount; "read" -> pure (ReadAt block block)
  _ | ("read",':':r) <- break (==':') a, (x,':':n) <- break (==':') r,
      Just o <- readMaybe x, Just c <- readMaybe n, o >= 0, c >= 0 -> pure (ReadAt o c)
    | otherwise -> Left ("unknown action: " ++ a)

data SomeOp where Some :: Op a -> (a -> String) -> SomeOp
action :: Action -> SomeOp
action a = case a of
  Append -> Some AppendB show; Stat -> Some StatSize show; Sync -> Some Fsync show
  Advise -> Some DontNeed show; Settle -> Some FinishWriteback (const "done")
  Remount -> Some CleanRemount (const "reopened"); ReadAt x n -> Some (Pread x n) bytes
  where
    bytes Empty = "empty"; bytes AtEOF = "EOF"
    bytes (Bytes runs) = intercalate "+" [[b] ++ ":" ++ show n | (b,n) <- runs]

answer :: File -> Action -> Either String (String,File)
answer f a = case action a of Some op pr -> do (r,t) <- observe f op; pure (pr r,t)

transition :: Book -> Path -> World -> State -> Action -> Either String (String,State)
transition b p w s a = case action a of Some op pr -> do (r,t) <- step b p w s op; pure (pr r,t)

follow :: File -> [Action] -> Either String [String]
follow _ [] = Right []
follow f (a:as) = do (r,t) <- answer f a; (r:) <$> follow t as

validReply :: Action -> String -> Bool
validReply a x = case a of
  Append -> nat x; Stat -> nat x; Sync -> x `elem` ["OK","EIO"]; Advise -> x == "OK"
  Settle -> x == "done"; Remount -> x == "reopened"
  ReadAt _ _ -> x `elem` ["EOF","empty"] || runs x
  where
    nat v = maybe False (>= (0::Integer)) (readMaybe v)
    runs v = let (part,rest) = break (=='+') v in
      case part of c:':':n -> c `elem` "AB0" && nat n && (null rest || runs (drop 1 rest))
                   _ -> False

scope :: String
scope = unlines
  ["Domain: one previously synced 4096-byte A prefix; one accepted aligned 4096-byte B extension.",
   "Same open description, no other writers or observers. One whole data completion; metadata helpers succeed.",
   "data-error: this append's data completion is EIO instead of OK. No automatic resubmission, other errors or crash.",
   "early: completion runs between append and the next command; otherwise sync/settle drives it.",
   "evicts: advice drops the completed clean tail from cache; otherwise it leaves the cache alone.",
   "read = pread at 4096 for 4096. read:OFFSET:COUNT returns byte runs (0:4096 means 4096 zero-valued bytes).",
   "Before conversion, a nonresident new range below EOF reads zero (hole/unwritten); success makes B available.",
   "sync reports this file's sole notification, with all other fsync work successful; clean remount publishes",
   "the recorded inode size and mappings, discards cache, then reopens. Neither publication nor recovery is derived.",
   "ext4-bh: one full buffer-head folio submitted; ext4-iomap: ordinary non-grow unwritten ioend, old recorded size;",
   "xfs: nonshared, nonzoned buffered unwritten ioend; btrfs: ordinary COW, no file_extent_tree (NO_HOLES path).",
   "Unsupported histories are OUTSIDE, not Linux errors or negative evidence. settle/remount are environmental actions."]
