-- Author: Carter Schonwald
-- Inverse image of a predicate on answers of one object (or their product).
-- An out-of-domain history is neither an agreement nor a disagreement.
module Queries
  ( classify, Verdict(..), outcome, disagree, cubeCover, conditions, matches,
    bits, worldText, selfTest, Distinction(..), distinguish ) where

import Control.Monad (unless, forM_,foldM)
import Data.List (intercalate, nub, subsequences)
import KernelAppend
import Observations
import qualified Data.Set as S
import qualified Data.Sequence as Q

data Verdict = Yes | No | Outside String deriving (Eq,Ord,Show)
type Cube = [Maybe Bool]

bits :: World -> [Bool]
bits w = [dataError w,early w,evicts w]
names :: [String]
names = ["data-error","early-completion","effective-advice"]
worldText :: World -> String
worldText = printCube . map Just . bits

matches :: Cube -> World -> Bool
matches c w = and (zipWith (\m v -> maybe True (== v) m) c (bits w))

cubeCover :: [World] -> [Cube]
cubeCover target =
  let implies c = all (\w -> not (matches c w) || w `elem` target) worlds
      weaken c = [take i c ++ [Nothing] ++ drop (i+1) c | (i,Just _) <- zip [0..] c]
  in [c | c <- sequence (replicate (length names) [Nothing,Just False,Just True]),
          implies c, not (any implies (weaken c))]

printCube :: Cube -> String
printCube c = case [if v then k else "not " ++ k | (k,Just v) <- zip names c] of
  [] -> "always"; xs -> intercalate " AND " xs
conditions :: [World] -> String
conditions ws = case map printCube (cubeCover ws) of
  [] -> "never"; xs -> intercalate " OR " xs

outcome :: Book -> Path -> [Action] -> World -> Either String String
outcome book path acts w = do
  rs <- follow (initialFile book path w) acts
  case reverse rs of r:_ -> pure r; [] -> Left "empty history"

classify :: Either String Bool -> Verdict
classify (Left msg) = Outside msg
classify (Right b) = if b then Yes else No

disagree :: Book -> Path -> Path -> [Action] -> World -> Verdict
disagree book p q as w = classify ((/=) <$> outcome book p as w <*> outcome book q as w)

data Distinction = Gap String | Equivalent | Witness [Action] String String deriving (Eq,Show)

-- Search the product of continuations, not a database of named protocols.
-- Equal answer at one step need not imply equal successor objects. Keep the
-- pair and explore again. Erase a branch if either object is outside scope.
distinguish :: Book -> Path -> Path -> World -> [Action] -> Either String Distinction
distinguish book p q w prefix = case foldM advance (initial,initial) prefix of
  Left msg -> Right (Gap msg)
  Right pair -> search (Q.singleton (pair,[])) (S.singleton pair)
  where
    side path = transition book path w
    advance (s,t) a = (,) <$> (snd <$> side p s a) <*> (snd <$> side q t a)
    alphabet = [Append,Sync,Advise,Settle,Remount,Stat,ReadAt block block]
    search queue seen
      | S.size seen > 512 = Left "product-state search budget exceeded, no equivalence result"
      | otherwise = case Q.viewl queue of
        Q.EmptyL -> Right Equivalent
        ((s,t),rev) Q.:< rest ->
          let next = [(a,l,r,(u,v)) | a <- alphabet, Right (l,u) <- [side p s a],
                                                    Right (r,v) <- [side q t a]]
              add (todo,visited) (a,_,_,pair)
                | S.member pair visited = (todo,visited)
                | otherwise = (todo Q.|> (pair,a:rev),S.insert pair visited)
          in case [Witness (reverse (a:rev)) l r | (a,l,r,_) <- next, l /= r] of
            x:_ -> Right x
            [] -> uncurry search (foldl add (rest,seen) next)

selfTest :: Book -> Either String Int
selfTest book = do
  -- All 256 subsets, including the empty and universal predicates. Equality
  -- is tested in BOTH directions; every retained literal must be necessary
  -- for sufficiency of that cube (not a claim of minimal Linux assumptions).
  let allSets = subsequences worlds
  forM_ allSets $ \ws -> do
    let cs = cubeCover ws
        erasures c = [take i c ++ [Nothing] ++ drop (i+1) c | (i,Just _) <- zip [0..] c]
    check ([w | w <- worlds, any (`matches` w) cs] == ws) "inexact cube cover"
    check (all (\c -> all (\d -> any (\w -> matches d w && w `notElem` ws) worlds) (erasures c)) cs)
          "unnecessary literal"
  let rd = ReadAt block block
      protocol = [Append,Sync,Sync,Remount,rd]
      observed w = [w | dataError w]
  forM_ paths $ \p -> forM_ worlds $ \w -> do
    let f = dataError w
        pre = follow (initialFile book p w)
        d = delta book p f
        tailResult | not f = "B:4096" | p == Ext4BH = "0:4096" | otherwise = "EOF"
        sync1 = if f then "EIO" else "OK"
    check (recorded d == (if not f || p == Ext4BH then 8192 else 4096)
           && tailInstalled d == not f && completionError d == (if f then -5 else 0)) "C transfer regression"
    check (pre protocol == Right ["4096",sync1,"OK","reopened",tailResult]) "post-remount read"
    check (pre [Append,Sync,rd] == Right ["4096",sync1,"B:4096"]) "resident tail"
    check (pre [Append,Sync,Advise,rd] == Right ["4096",sync1,"OK",if f && evicts w then "0:4096" else "B:4096"])
          "advisory eviction"
    check (pre [ReadAt block 0,ReadAt 0 block,rd] == Right ["empty","A:4096","EOF"]) "original file"
    check (outcome book p [Append,Sync,Sync,Remount,ReadAt (block-2) 4] w
           == Right (if not f then "A:2+B:2" else if p == Ext4BH then "A:2+0:2" else "A:2")) "straddling pread"
    let v = disagree book Ext4BH Xfs protocol w
    check ((if v == Yes then [w] else []) == observed w) "differential inverse image"
    check (case pre [Append,Remount] of Left _ -> True; _ -> False) "scope leaked as a result"
  forM_ worlds $ \w -> do
    same <- distinguish book Xfs Btrfs w []
    check (same == Equivalent) "observationally equal pair not exhausted"
    sep <- distinguish book Ext4BH Xfs w []
    case sep of
      Witness word l r -> check (dataError w && length word == 5
                                 && outcome book Ext4BH word w == Right l
                                 && outcome book Xfs word w == Right r && l /= r) "separating experiment"
      _ -> check (not (dataError w) && sep == Equivalent) "missing distinguishing experiment"
  check (map (observeNotice book) [Clean,PendingEIO,Consumed] == [(0,Clean),(-5,Consumed),(0,Consumed)])
        "C cursor projection"
  check (length (nub (map bits worlds)) == length worlds) "duplicate worlds"
  pure (length allSets)
  where check ok msg = unless ok (Left msg)
