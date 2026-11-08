-- Author: Carter Schonwald
-- One EIO publisher, two concurrent file observers, fixed/live objects, SC.
-- Explore all enabled interleavings, distinguishing aliasing from independent
-- open-file descriptions. No supplied per-operation return-value schedule.
module Main where

import Control.Monad (unless)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Errseq as E
import ErrorMachine
import qualified FileWriteback as F
import qualified LinuxResult as L
import StateGraph

initial :: Bool -> World
initial aliases = World
  (M.singleton mid (Mapping 0 (Just sid) False False))
  (M.fromList [(FileId 1, File mid 0 Nothing), (FileId 2, File mid 0 Nothing)])
  (M.singleton sid 0)
  (M.fromList [(Actor 0, Publish mid code (F.MappingSequence (E.startSet code))),
               (Actor 1, Observe (FileId 1) F.ObserveCursor),
               (Actor 2, Observe (if aliases then FileId 1 else FileId 2) F.ObserveCursor)])
  where
    mid = MappingId 1
    sid = SuperId 1
    code = case E.errorCode 5 of Just c -> c; Nothing -> error "invalid fixture"

resultPair :: World -> (Int, Int)
resultPair w = (result (Actor 1), result (Actor 2))
  where result actor = case tasks w M.! actor of
          Finished n -> n
          _ -> error "observer not finished"

-- Replay graph schedules through the ordinary, higher-order Program. The
-- graph's local/return edges have no primitive effect and are skipped here.
-- Check every terminal state's shortest witness, including final object data.
replay :: World -> [(Actor, String)] -> World -> Bool
replay origin trace target = go origin programs trace
  where
    programs = M.map program (tasks origin)
    program (Publish _ code _) = F.recordMappingError code `F.andThen` (\() -> F.Done 0)
    program (Observe _ _) = F.observeError `F.andThen` (F.Done . encode)
    program (Finished n) = F.Done n
    encode (Right ()) = 0
    encode (Left err) = negate $ case err of
      L.EIO -> 5
      L.ENOSPC -> 28
      L.EROFS -> 30
      L.ENOMEM -> 12
      L.OtherErrno n -> n
    context actor = case tasks origin M.! actor of
      Publish mid _ _ -> (mid, Nothing)
      Observe fid _ -> (mappingId (files origin M.! fid), Just fid)
      Finished _ -> error "finished actor has no primitive context"
    go w remaining [] =
      mappings w == mappings target && files w == files target && superblocks w == superblocks target
      && all (matches remaining) (M.toList (tasks target))
    go w remaining ((actor,label) : rest)
      | label == "local" = go w remaining rest
      | label == "publisher return" || label == "observer return" =
          case remaining M.! actor of
            F.Done _ -> go w remaining rest
            _ -> False
      | otherwise = case remaining M.! actor of
          F.Done _ -> False
          F.Request op k ->
            let (mid, fid) = context actor
            in case evaluate actor mid fid w op of
              Nothing -> False
              Just (actual, w', answer) -> actual == label &&
                go w' (M.insert actor (k answer) remaining) rest
    matches remaining (actor, Finished expected) = case remaining M.! actor of
      F.Done actual -> expected == actual
      _ -> False
    matches _ _ = False

checkGraph :: Bool -> IO (Graph World (Actor, String), [World])
checkGraph aliases = do
  graph <- either fail pure (explore 250000 successors (initial aliases))
  let terminals = [w | (w, outgoing) <- M.toList (edges graph), null outgoing]
      outcomes = S.fromList (map resultPair terminals)
      expected = S.fromList (if aliases then [(0,0),(-5,0),(0,-5)]
                            else [(0,0),(-5,0),(0,-5),(-5,-5)])
  unless (all finished terminals) $ fail "blocked unfinished execution"
  unless (outcomes == expected) $ fail ("unexpected observations: " ++ show outcomes)
  unless (all (all ((== Nothing) . lockOwner) . files) terminals) $ fail "leaked file lock"
  unless (all ((== 5) . (M.! SuperId 1) . superblocks) terminals) $ fail "missing superblock publication"
  unless (all (\w -> replay (initial aliases) (witness graph w) w) terminals) $
    fail "graph witness disagrees with ordinary Program execution"
  putStrLn (if aliases then "Shared file cursor:" else "Independent file cursors:")
  print (S.toList outcomes)
  pure (graph, terminals)

main :: IO ()
main = do
  -- Ensure an exploration cutoff cannot be mistaken for a finished graph.
  case explore 1 successors (initial False) of
    Left _ -> pure ()
    Right _ -> fail "budget cutoff incorrectly reported completion"
  _ <- checkGraph True
  (graph, terminals) <- checkGraph False
  case filter ((== (-5,-5)) . resultPair) terminals of
    [] -> fail "missing independent-observer witness"
    target : _ -> do
      putStrLn "Witness for both independent observers receiving EIO (actor 0 publishes):"
      mapM_ print (witness graph target)
  putStrLn "0 means no newly observed error; -5 means EIO. Both zero is possible when both observers finish before publication."
