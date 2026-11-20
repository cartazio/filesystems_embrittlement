{-# LANGUAGE DeriveFunctor #-}
-- Author: Carter Schonwald.
-- Control/effect overapproximation, NOT a feasible-execution or storage model.
-- All-top and selected boolean-region interpretations share the same driver.
module Main where
import CNames (loadUnit)
import CFrontend (Op, reifyNamed, functionSignatures)
import qualified CFrontend as F
import qualified CPretty
import qualified CPSPretty
import qualified Text.PrettyPrint as D
import qualified LocalANF as A
import qualified LocalCPS as C
import CPSStateKey (ControlKey,controlKey)
import CPSIndex (indexJumps)
import qualified CPSMachine as K
import qualified CBooleanCells as B
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Sequence as Q
import Data.Foldable (toList)
import Control.Monad (unless, foldM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
import Control.Monad.Trans.Writer.Strict (WriterT(..), tell)
import System.Environment (getArgs)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import Text.Read (readMaybe)

data View = Flushes | Atomics deriving (Eq,Show)
data Precision = Forget | BooleanCells | Outcomes deriving (Eq,Show)
data Origin = Origin A.Symbol K.Point deriving (Eq,Ord,Show)
data End = Live | Assertion deriving (Eq,Ord,Show)
type Event = (String,String)
type Choices = ExceptT String (WriterT [Event] [])
type State = (End,B.Store)
type Datum = B.Value Origin
type Config = (K.Control Op Datum,State)

-- Code is identified by validated unique owner/position. Captures remain in
-- the key: omitting them would conflate different return continuations.
-- indexJumps below checks global binder/owner identities before exploration.
type Key = (ControlKey Datum,State)
key :: Config -> Key
key (control,end) = (controlKey id control,end)

domain :: M.Map A.Symbol A.Sig -> Precision -> View -> K.Domain Choices Op Datum State
domain signatures precision view = K.Domain
  { K.literal = \lit -> pure (if precision==Forget then B.Unknown else B.literal lit)
  , K.coerce = \ty v -> if precision==Forget then pure B.Unknown else checked (B.coerce ty v)
  , K.operation = \point _ op values (end,store) ->
      if precision==Forget then pure (B.Unknown,(end,store)) else do
        (value,store') <- checked (B.operation point op values store)
        pure (value,(end,store'))
  , K.condition = \point value state -> lift $ WriterT
      [((b,state),[("branch",show (point,b)),("guard-value",show value)])
        | b <- maybe [False,True] (:[]) (B.truth value)]
  , K.chooseOperand = \point slots state -> lift $ WriterT
      [((i,state),[("par-let",show(point,i))]) | i<-slots]
  , K.selection = \point value cases state -> lift $ WriterT
      [((arm,state),[("case",show (point,arm))]) | arm <- arms value cases]
  , K.global = \point name args definition state -> do
      let observation = case (view,name) of
            (Flushes,A.External "blkdev_issue_flush") -> Just "flush"
            (Flushes,A.External "file_check_and_advance_wb_err") -> Just "observer"
            (Atomics,A.External "cmpxchg") -> Just "cmpxchg"
            _ -> Nothing
          opaque = view==Flushes && name==A.External "file_check_and_advance_wb_err"
      case observation of
        Nothing -> pure ()
        Just label -> lift (tell [(label,show (point,name))])
      if name==A.External "reify_assert_fail" then do
        lift (tell [("assertion",show point)])
        pure (K.Terminate B.Unknown,(Assertion,snd state))
      else if name==A.External "__reify_read_once_errseq" then do
        -- A marked read is not an opaque mutating call or an error return.
        -- These sequential views forget its data just as for an ordinary load.
        actuals <- case reverse args of
          _:rest -> either (throwE . show) pure (mapM K.datum (reverse rest))
          [] -> throwE "marked read has no continuation"
        (value,store) <- if precision==Forget then pure (B.Unknown,snd state)
          else checked (B.operation point (F.Load (A.Bits 32) F.VolatileAccess) actuals (snd state))
        choice <- either (throwE . show) pure (K.returning args value)
        pure (choice,(fst state,store))
      else case definition of
        Just _ | not opaque -> pure (K.Expand,state)
        _ -> do
          lift (tell [("abstract-call",show (point,name))])
          actuals <- case reverse args of
            _:rest -> either (throwE . show) pure (mapM K.datum (reverse rest))
            [] -> throwE "opaque call has no continuation"
          value <- case (precision,M.lookup name signatures) of
            (Outcomes,Just (A.Sig _ (A.Bits width))) -> lift $ WriterT
              [( (B.Word width 0),[("opaque-zero",show (Origin name point))]),
               ( (B.Nonzero width (Origin name point)),[("opaque-nonzero",show (Origin name point))])]
            _ -> pure B.Unknown
          choice <- either (throwE . show) pure (K.returning args value)
          pure (choice,(fst state,B.opaque actuals (snd state)))
  }
  where
    checked = either throwE pure
    arms (B.Word width n) cases = case filter (\k->k `mod` (2^width)==n) (S.toList cases) of
      [] -> [Nothing]
      matches -> map Just matches
    arms (B.Nonzero width _) cases = Nothing:map Just (filter (\k->k `mod` (2^width)/=0) (S.toList cases))
    arms _ cases = Nothing:map Just (S.toList cases)

successors :: M.Map A.Symbol A.Sig -> Precision -> View -> K.Program Op -> Config -> Either String [([Event],Config)]
successors _ _ _ _ (K.Finished _,_) = Right []
successors signatures precision view book config = mapM checked
  (runWriterT (runExceptT (K.step (domain signatures precision view) book config)))
  where
    checked (result,events) = do
      inner <- result
      next <- either (Left . show) Right inner
      pure (events,next)

data Graph = Graph (M.Map Key (Int,Config)) [(Int,Int,[Event])] [Int]

-- Bound EXPANSIONS, not paths. Remaining work is exported as a frontier;
-- exhaustion is never relabelled as successful termination or fixed point.
explore :: M.Map A.Symbol A.Sig -> Int -> Precision -> View -> K.Program Op -> Config -> Either String Graph
explore signatures limit precision view book initial = visit 0 (M.singleton (key initial) (1,initial))
                                        (Q.singleton initial) [] where
  visit count nodes queue edges
    | count>=limit = pure (Graph nodes (reverse edges) [number nodes c | c<-toList queue])
    | otherwise = case Q.viewl queue of
        Q.EmptyL -> pure (Graph nodes (reverse edges) [])
        config Q.:< rest -> do
          next <- successors signatures precision view book config
          (nodes',queue',edges') <- foldM (add (number nodes config)) (nodes,rest,edges) next
          visit (count+1) nodes' queue' edges'
  number nodes config = fst (nodes M.! key config)
  add source (nodes,queue,edges) (events,config) = case M.lookup (key config) nodes of
    Just (target,_) -> pure (nodes,queue,(source,target,events):edges)
    Nothing -> let target=M.size nodes+1 in
      pure (M.insert (key config) (target,config) nodes,queue Q.|> config,(source,target,events):edges)

writeGraph :: FilePath -> Graph -> IO ()
writeGraph folder (Graph nodes edges frontier) = do
  createDirectoryIfMissing True folder
  writeFile (folder</>"nodes.tsv") (unlines [row [show n,status c,location c] | (n,c)<-M.elems nodes])
  writeFile (folder</>"edges.tsv") (unlines [row [show i,show a,show b,show es] | (i,(a,b,es))<-zip [(1::Int)..] edges])
  writeFile (folder</>"events.tsv") (unlines
    [row [show i,kind,detail] | (i,(_,_,es))<-zip [(1::Int)..] edges,(kind,detail)<-es])
  writeFile (folder</>"frontier.tsv") (unlines (map show frontier))
  writeFile (folder</>"abstract-state.tsv")
    (unlines [row [show n,show state] | (n,(_,state))<-M.elems nodes])
  writeFile (folder</>"returns.tsv") (unlines
    [row [show n,classification value,provenance value] | (n,(K.Finished value,(Live,_)))<-M.elems nodes])
  putStrLn (folder++": nodes="++show(M.size nodes)++" edges="++show(length edges)++
            " frontier="++show(length frontier))
  where
    row = foldr1 (\a b->a++"\t"++b)
    status (K.Finished _,(Assertion,_)) = "assertion"
    status (K.Finished _,(Live,_)) = "returned"
    status _ = "running"
    location (K.Running point _ _,_) = show point
    location (K.Calling point _ _,_) = show point
    location (K.Finished _,_) = "terminal"
    classification (B.Word _ 0) = "zero"
    classification B.Word {} = "nonzero"
    classification B.Nonzero {} = "nonzero"
    classification _ = "unknown"
    provenance (B.Nonzero _ origin) = show origin
    provenance (B.Word _ n) = "constant "++show n
    provenance _ = "unknown"

-- The erasure is structural and parametric in values, not a second traversal
-- of op-specific syntax. The Python consumer checks EVERY refined edge against
-- the coarse graph, not just the selected witness.
writeErasure :: FilePath -> Graph -> Graph -> IO ()
writeErasure folder (Graph coarse _ _) (Graph refined _ _) = do
  rows <- mapM erase (M.toList refined)
  writeFile (folder</>"erasure.tsv") (unlines rows)
  where
    erase ((control,(end,_)),(number,_)) =
      case M.lookup (fmap (const B.Unknown) control,(end,B.empty)) coarse of
        Nothing -> fail "refined configuration erases outside coarse reachable graph"
        Just (target,_) -> pure (show number++"\t"++show target)

main :: IO ()
main = do
  args <- getArgs
  case args of
    folder:boundText:paths | not(null paths), Just bound<-readMaybe boundText, bound>0 -> do
      units <- mapM (\p->loadUnit p p) paths
      (source,hints) <- either fail pure (reifyNamed units)
      sigs <- either fail pure (functionSignatures units)
      (cps,names) <- either fail pure (C.normalizeNamed hints sigs source)
      (normalized,_) <- either fail pure (indexJumps cps)
      book <- either (fail . show) pure (K.program normalized)
      createDirectoryIfMissing True folder
      either fail (writeFile (folder</>"program.cps"))
        (CPSPretty.renderProgram 100 (D.text . CPretty.primitive) names normalized)
      let entry=A.External "ext4_sync_file"
      unless (any (\(C.Function name _ _)->name==entry) normalized) (fail "missing ext4_sync_file")
      coarseGraphs <- mapM (\(label,view)->do
          coarse <- either fail pure (explore sigs bound Forget view book initial)
          refined <- either fail pure (explore sigs bound BooleanCells view book initial)
          let refinedFolder=folder</>("boolean-"++label)
          writeGraph (folder</>label) coarse
          writeGraph refinedFolder refined
          writeErasure refinedFolder coarse refined
          pure (label,coarse))
        [("flushes",Flushes),("atomics",Atomics)]
      outcomes <- either fail pure (explore sigs bound Outcomes Flushes book initial)
      writeGraph (folder</>"outcomes") outcomes
      coarse <- maybe (fail "missing coarse flush graph") pure (lookup "flushes" coarseGraphs)
      writeErasure (folder</>"outcomes") coarse outcomes
    _ -> fail "usage: explore_c_effects output-folder expansion-bound inputs.i"
  where
    initial = (K.start (A.External "ext4_sync_file") (replicate 4 B.Unknown),(Live,B.empty))
