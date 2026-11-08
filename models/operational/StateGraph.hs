-- Author: Carter Schonwald
-- Explicit finite-state exploration. Exhausting a budget is failure to finish,
-- never evidence that unexplored states satisfy a property.
module StateGraph where

import qualified Data.Map.Strict as M
import qualified Data.Sequence as Q

data Graph s e = Graph
  { edges :: M.Map s [(e,s)], parents :: M.Map s (Maybe (s,e)) }

explore :: Ord s => Int -> (s -> [(e,s)]) -> s -> Either String (Graph s e)
explore limit next initial = go (Q.singleton initial) M.empty (M.singleton initial Nothing)
  where
    go queue graph discovered = case Q.viewl queue of
      Q.EmptyL -> Right (Graph graph discovered)
      s Q.:< rest ->
        let outgoing = next s
            add (q, seen) (label, target)
              | M.member target seen = (q, seen)
              | otherwise = (q Q.|> target, M.insert target (Just (s,label)) seen)
            (queue', discovered') = foldl add (rest, discovered) outgoing
        in if M.size discovered' > limit then Left "state budget exhausted; graph incomplete"
           else go queue' (M.insert s outgoing graph) discovered'

-- BFS parent links yield a shortest edge-count witness. Caller supplies a
-- state in this graph; missing states are errors, not empty witnesses.
witness :: Ord s => Graph s e -> s -> [e]
witness graph target = reverse (go target)
  where
    go s = case M.lookup s (parents graph) of
      Nothing -> error "witness target absent from graph"
      Just Nothing -> []
      Just (Just (prior, label)) -> label : go prior
