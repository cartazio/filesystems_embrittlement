-- Author: Carter Schonwald
-- Finite environment: two or three one-shot requests; completions return OK
-- or IOERR; successful submission/dispatch; no time advance. No claim about
-- device persistence, fairness, weak memory, tags, or callback reference races.
module Main where

import qualified BlockFlush as B
import qualified BlockFlushQueue as Q
import qualified StateGraph as G
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Control.Monad (forM_, unless)
import Data.List (minimumBy)
import Data.Ord (comparing)

data World = World
  { queue :: Q.Queue, unsubmitted :: S.Set Q.RequestId
  , direct :: S.Set Q.RequestId, results :: M.Map Q.RequestId B.Status
  } deriving (Eq, Ord, Show)
data Event = Insert Q.RequestId | FlushDone B.Status
  | DataDone Q.RequestId B.Status | DirectDone Q.RequestId B.Status
  deriving (Eq, Ord, Show)
type Label = (Event,[Q.Effect])

must :: Either String a -> a
must = either error id

-- ContinueData may denote ordinary data OR data-with-postflush. Only the
-- former belongs to this environment's direct-completion set.
applyEffects :: World -> [Q.Effect] -> World
applyEffects = foldl apply
  where
    apply w (Q.Finish r status)
      | M.member r (results w) = error "duplicate request completion"
      | otherwise = w {results = M.insert r status (results w)}
    apply w (Q.ContinueData r _)
      | M.member r (Q.sequences (queue w)) = w
      | otherwise = w {direct = S.insert r (direct w)}
    apply w _ = w

next :: M.Map Q.RequestId B.Insertion -> World -> [(Label,World)]
next policies w = insertions ++ flushes ++ writes ++ ordinary
  where
    transition event w0 answer =
      let (q,effects) = must answer
      in ((event,effects),applyEffects (w0 {queue = q}) effects)
    insertions =
      [transition (Insert r) (w {unsubmitted = S.delete r (unsubmitted w)})
        (Q.insert 0 r (policies M.! r) (queue w)) | r <- S.toList (unsubmitted w)]
    flushes = case Q.running (queue w) of
      Nothing -> []
      Just _ -> [transition (FlushDone status) w (Q.finishFlush 0 status (queue w))
                | status <- statuses]
    writes = [transition (DataDone r status) w (Q.finishData 0 r status (queue w))
             | r <- S.toList (Q.dataInFlight (queue w)), status <- statuses]
    ordinary = [((DirectDone r status,[Q.Finish r status]),
                  applyEffects (w {direct = S.delete r (direct w)}) [Q.Finish r status])
               | r <- S.toList (direct w), status <- statuses]
    statuses = [B.Status 0,B.Status 10]

-- Every request occupies exactly one externally observable lifecycle position.
-- Within the queue, every sequence occupies exactly one phase location.
valid :: S.Set Q.RequestId -> World -> Bool
valid allRequests w =
  partition allRequests [unsubmitted w,direct w,M.keysSet (results w),M.keysSet (Q.sequences q)]
  && partition (M.keysSet (Q.sequences q)) [S.fromList pending,S.fromList running,Q.dataInFlight q]
  && length pending == S.size (S.fromList pending)
  && length running == S.size (S.fromList running)
  && Q.running q /= Just []
  && all ((/= B.DataWrite) . must . Q.phaseOf q) (pending ++ running)
  && all ((== B.DataWrite) . must . Q.phaseOf q) (S.toList (Q.dataInFlight q))
  where
    q = queue w
    pending = Q.pending q
    running = maybe [] id (Q.running q)
    partition universe parts = S.unions parts == universe
      && sum (map S.size parts) == S.size universe

build :: [B.Insertion] -> G.Graph World Label
build policies = must (G.explore 250000 (next table) initial)
  where
    table = M.fromList (zip (map Q.RequestId [1..]) policies)
    initial = World (Q.empty 500) (M.keysSet table) S.empty M.empty

check :: [B.Insertion] -> IO (G.Graph World Label)
check policies = do
  let graph = build policies
      allRequests = S.fromList (map Q.RequestId [1..length policies])
  forM_ (M.toList (G.edges graph)) $ \(w,outgoing) -> do
    unless (valid allRequests w) (error ("invalid lifecycle: " ++ show (G.witness graph w)))
    unless (not (null outgoing) || M.keysSet (results w) == allRequests)
      (error ("unfinished dead end: " ++ show (G.witness graph w)))
    forM_ outgoing $ \((event,effects),_) -> case event of
      FlushDone status | status /= B.Status 0 -> do
        let members = maybe [] id (Q.running (queue w))
            ended = [(r,s) | Q.Finish r s <- effects]
        unless (ended == [(r,status) | r <- members])
          (error ("failed flush did not end exactly its ordered batch: " ++ show (G.witness graph w)))
        unless (null [r | Q.QueueData r <- effects, r `elem` members])
          (error "failed flush advanced a member to data")
      _ -> pure ()
  pure graph

mixed :: World -> Bool
mixed w = case Q.running (queue w) of
  Nothing -> False
  Just members -> S.fromList (map (must . Q.phaseOf (queue w)) members)
    == S.fromList [B.Preflush,B.Postflush]

main :: IO ()
main = do
  let policy cache native hasData pre fua =
        B.insertFlush (B.Features cache native) hasData (B.Flags pre fua False)
      prePost = policy True False True True True
      -- Queue features are fixed across every request in an exploration.
      classes cache native =
        [policy cache native True pre fua | (pre,fua) <- [(True,True),(True,False),(False,True)]]
        ++ [policy cache native False True False]
  forM_ [(cache,native) | cache <- [False,True], native <- [False,True]] $ \(cache,native) ->
    forM_ [(a,b) | a <- classes cache native,b <- classes cache native] $ \(a,b) -> do
      _ <- check [a,b]
      pure ()
  graph <- check [prePost,prePost,prePost]
  let candidates = [G.witness graph w | w <- M.keys (G.edges graph), mixed w]
  unless (not (null candidates)) (error "mixed-phase batch unreachable")
  let path = minimumBy (comparing length) candidates
  putStrLn "Shortest mixed-phase batch witness (three-request environment):"
  mapM_ print path
  let two = build [prePost,prePost]
      outcomes = S.fromList [M.elems (results w) | (w,es) <- M.toList (G.edges two), null es]
  unless (outcomes == S.fromList [[a,b] | a <- [B.Status 0,B.Status 10], b <- [B.Status 0,B.Status 10]])
    (error "unexpected two-request terminal outcome space")
  putStrLn ("Two pre/data/post requests, terminal status space: " ++ show (S.toList outcomes))
  putStrLn "All explored states conserve requests and phase membership; no duplicate completions or unfinished dead ends."
  putStrLn "Every failed flush ends exactly its ordered batch with that status, without advancing members to data."
