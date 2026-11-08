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
import StateGraph

initial :: Bool -> World
initial aliases = World
  (M.singleton mid (Mapping 0 (Just sid) False False))
  (M.fromList [(FileId 1, File mid 0 Nothing), (FileId 2, File mid 0 Nothing)])
  (M.singleton sid 0)
  (M.fromList [(Actor 0, Publish mid code (MappingSequence (E.startSet code))),
               (Actor 1, Observe (FileId 1) ReadCursor),
               (Actor 2, Observe (if aliases then FileId 1 else FileId 2) ReadCursor)])
  where
    mid = MappingId 1
    sid = SuperId 1
    code = case E.errorCode 5 of Just c -> c; Nothing -> error "invalid fixture"

resultPair :: World -> (Int, Int)
resultPair w = (result (Actor 1), result (Actor 2))
  where result actor = case tasks w M.! actor of
          Finished n -> n
          _ -> error "observer not finished"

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
