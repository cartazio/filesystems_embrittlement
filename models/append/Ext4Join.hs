-- Author: Carter Schonwald
-- Lift one real loop iteration to its exits (including the backedge), and
-- one suffix to the continuation shared by its incoming methods. This is
-- conditional on arrival at the iteration; fresh helper results per round.
module Ext4Join
  ( Model, build, fieldReport, whyReport, rawReport, runReport, exportChecks, exportTlc, testJoin,
    parseDemand, readInputs, oracleRows ) where

import Control.Monad (foldM,unless)
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.List (intercalate,isInfixOf,nub)
import Language.C
import Text.PrettyPrint (render)
import Text.Read (readMaybe)
import System.Directory (copyFile,createDirectoryIfMissing)
import System.FilePath ((</>))
import CProjection (Program,Body(..),Instr(..))
import JoinFields
import JoinRender

data Input = Old | Live | Offset | Dirty | MapRC | SubmitRC | PartialRC
           | Progress | Emergency | FreeClusters | Remaining | EntryPos | SubmitPos | PartialPos
  deriving (Eq,Ord,Show,Enum,Bounded)
inputs :: [Input]
inputs = [minBound..maxBound]
inputName :: Input -> String
inputName k = case k of
  Old -> "old"; Live -> "live"; Offset -> "offset"; Dirty -> "dirty_rc"
  MapRC -> "map_rc"; SubmitRC -> "submit_rc"; PartialRC -> "partial_rc"
  Progress -> "progress"; Emergency -> "emergency"; FreeClusters -> "free_clusters"
  Remaining -> "more"; EntryPos -> "entry_pos"; SubmitPos -> "submit_pos"; PartialPos -> "partial_pos"

data Capture = OldSize | LiveSize | DirtyResult | ReadOffset deriving (Eq,Show)
data Param = IncomingError | ReachedPosition deriving (Eq,Show)
type Formal = Slot Capture Param
capt :: Capture -> I Input
capt c = V $ case c of OldSize -> Old; LiveSize -> Live; DirtyResult -> Dirty; ReadOffset -> Offset
data Cut v = AtJoin String (I v) (I v) | Returned (Reply (I v)) | Again (I v) (I v)
data Fork v a = End a | Fork (B v) (Fork v a) (Fork v a)
type Env v = M.Map String (I v)
data Schema v = Schema { physical :: String -> Maybe (I v),
  primitive :: String -> Env v -> Either String (Maybe (I v),Env v) }
type J = Join Input Capture Param
data Model = Model J [(B Input,Cut Input)]

-- Normalize only names of known C places. Argument shapes below are matched
-- on the parsed C tree via its prettyprinter, not on raw Git text.
key :: CExpr -> String
key = filter (`notElem` " \t\n\r") . render . pretty
recordKey, posKey :: String
recordKey = "EXT4_I(inode)->i_disksize"
posKey = "mpd->start_pos"

need :: String -> Maybe a -> Either String a
need k = maybe (Left ("unknown demanded input: " ++ k)) Right

-- C expressions in this projection have at most one relevant effect.
-- Never eagerly run the right-hand effect of && or ||: those guards must
-- be pure in the projected state (a query of free clusters is permitted).
expression :: Eq v => Schema v -> Env v -> CExpr -> Either String (Maybe (I v),Env v)
expression sc env e = case e of
  CConst (CIntConst n _) -> val (K (getCInteger n))
  CVar {} -> atom
  CMember {} -> atom
  CUnary CNegOp a _ -> unary (flag . neg . nonzero) a
  CUnary CMinOp a _ -> unary Neg a
  CBinary op a b _ -> do
    x <- pureValue a; y <- pureValue b
    z <- case op of
      CLeOp -> pure (Lt x y); CGrOp -> pure (Lt y x); CEqOp -> pure (EqI x y)
      CLndOp -> pure (nonzero x .&&. nonzero y); CLorOp -> pure (nonzero x .||. nonzero y)
      _ -> Left ("unsupported operator: " ++ show op)
    val (flag z)
  CCall _ _ _ | key e == "READ_ONCE(EXT4_I(inode)->i_disksize)" ->
    need recordKey (M.lookup recordKey env) >>= val
  CCall _ _ _ -> primitive sc (key e) env
  CAssign CAssignOp dst src _ -> do
    (v,t) <- expression sc env src
    let k = key dst
    -- Local bindings are frame-private. Only two writable memory places
    -- can occur here. Reject new indirect stores rather than framing them.
    case dst of
      CVar {} -> pure ()
      _ | k `elem` [recordKey,"*give_up_on_write"] -> pure ()
        | otherwise -> Left ("unknown write: " ++ k)
    case v of
      Just x -> Right (v,M.insert k x t)
      Nothing -> Left ("opaque RHS for " ++ k)
  _ -> Left ("unsupported expression: " ++ key e)
  where
    atom = case M.lookup (key e) env of
      Just x -> val x
      Nothing -> pure (physical sc (key e),env)
    val x = pure (Just x,env)
    unary f a = pureValue a >>= val . f
    pureValue a = do
      (mv,t) <- expression sc env a
      unless (t == env) (Left ("unsequenced/projected effect in " ++ key a))
      need (key a) mv

prefixSchema :: Schema Input
prefixSchema = Schema value call where
  value k = case k of
    "true" -> Just (K 1); "ENOMEM" -> Just (K 12); "EAGAIN" -> Just (K 11); "ENOSPC" -> Just (K 28)
    _ -> Nothing
  call k e = case k of
    "mpage_map_one_extent(handle,mpd)" -> out MapRC e
    "ext4_emergency_state(sb)" -> out Emergency e
    "ext4_count_free_clusters(sb)" -> out FreeClusters e
    "mpage_submit_partial_folio(mpd)" -> do
      entryPos <- need posKey (M.lookup posKey e)
      out PartialRC (M.insert posKey (ite (EqI (V PartialRC) (K 0)) (V PartialPos) entryPos) e)
    "mpage_map_and_submit_buffers(mpd)" -> out SubmitRC (M.insert "map->m_len" (V Remaining) (M.insert posKey (V SubmitPos) e))
    "ext4_print_free_blocks(inode)" -> Right (Nothing,e)
    _ -> Left ("missing iteration boundary: " ++ k)
  out k e = Right (Just (V k),e)

suffixSchema :: Schema Formal
suffixSchema = Schema (const Nothing) call where
  call k e = case k of
    "i_size_read(inode)" -> give (Captured LiveSize)
    "ext4_mark_inode_dirty(handle,inode)" -> give (Captured DirtyResult)
    "down_write(&EXT4_I(inode)->i_data_sem)" -> frame
    "up_write(&EXT4_I(inode)->i_data_sem)" -> frame
    _ -> Left ("missing suffix boundary: " ++ k)
    where give x = Right (Just (V x),e); frame = Right (Nothing,e)

type ProgramCounter = Int
type Stop v = ProgramCounter -> String -> Env v -> Either String (Maybe (Cut v))

walk :: Eq v => Body -> Schema v -> Stop v -> ProgramCounter -> Env v -> Either String (Fork v (Cut v))
walk (Body _ code labs) sc cut entry = go True S.empty entry "entry" where
  go first active pc predEdge env = do
    stop <- if first then pure Nothing else cut pc predEdge env
    case stop of
      Just z -> pure (End z)
      Nothing -> do
        unless (S.notMember pc active) (Left "cycle outside declared iteration cut")
        let at = go False (S.insert pc active)
            next = at (pc+1)
            jump k edge t = maybe (Left ("missing label " ++ k)) (\j -> at j edge t) (M.lookup k labs)
        case IM.lookup pc code of
          Just (Mark _) -> next predEdge env
          Just (Jump k) -> jump k predEdge env
          Just (SourceGoto site k) -> jump k ("goto " ++ site) env
          Just (Unless e k) -> do
            (mv,t) <- expression sc env e; x <- need (key e) mv
            let site = show (posOf e)
            Fork (nonzero x) <$> next ("true " ++ site) t <*> jump k ("false " ++ site) t
          Just (Local n Nothing) -> next predEdge (M.delete n env)
          Just (Local n (Just e)) -> do
            (mv,t) <- expression sc env e
            next predEdge (maybe (M.delete n t) (\v -> M.insert n v t) mv)
          Just (Act e) -> do
            (_,t) <- case e of
              -- Diagnostic calls frame the tracked projection. Require their
              -- arguments to have no nested call, assignment or increment.
              CCall (CVar fn _) args _ | identToString fn `elem` ["ext4_msg","ext4_error_err"]
                                        && all simpleDiag args -> Right (Nothing,env)
              _ -> expression sc env e
            next predEdge t
          Just (Ret (Just e)) -> do
            (mv,t) <- expression sc env e; r <- need (key e) mv
            s <- need recordKey (M.lookup recordKey t)
            pure (End (Returned (Reply r s)))
          _ -> Left ("unsupported control exit at " ++ show pc)
  simpleDiag x = case x of
    CVar {} -> True; CConst {} -> True; CMember a _ _ _ -> simpleDiag a
    CCast _ a _ -> simpleDiag a; CUnary CMinOp a _ -> simpleDiag a; _ -> False

leaves :: Eq v => Fork v a -> [(B v,a)]
leaves = run (T True) where
  run g (End a) = [(g,a)]
  run g (Fork p a b) = run (g .&&. p) a ++ run (g .&&. neg p) b

-- Compile the common suffix ONCE over bound method parameters. Both
-- projections of a reply use the same branch test; the heap is not copied
-- into the prebranch closure. Its old scalar is stable only under the frame.
replyOf :: Eq v => Fork v (Cut v) -> Either String (Reply (I v))
replyOf (End (Returned r)) = Right r
replyOf (End _) = Left "method continuation did not return"
replyOf (Fork p a b) = do
  Reply x s <- replyOf a; Reply y t <- replyOf b
  pure (Reply (ite p x y) (ite p s t))

build :: Program -> Either String Model
build pg = do
  body@(Body _ code ls) <- need "mpage_map_and_submit_extent" (M.lookup "mpage_map_and_submit_extent" pg)
  j <- need "update_disksize" (M.lookup "update_disksize" ls)
  header <- case [pc | (pc,Act (CAssign CAssignOp _ (CCall (CVar fun _) _ _) _)) <- IM.toList code,
                      identToString fun == "mpage_map_one_extent"] of
    [pc] -> Right pc; _ -> Left "iteration head is not unique"
  let frame e n = need n (M.lookup n e)
      cut pc edge e
        | pc == j = Just <$> (AtJoin edge <$> frame e "err" <*> frame e posKey)
        | pc == header = Just <$> (Again <$> frame e "progress" <*> frame e posKey)
        | otherwise = Right Nothing
      pre = M.fromList [(recordKey,V Old),(posKey,V EntryPos),("progress",V Progress)]
      ent = M.fromList [(recordKey,V (Captured OldSize)),(posKey,V (Parameter ReachedPosition)),
                        ("err",V (Parameter IncomingError))]
  outcomes <- leaves <$> walk body prefixSchema cut header pre
  result <- walk body suffixSchema (\_ _ _ -> pure Nothing) j ent >>= replyOf
  let edges = [(site,g,r,s) | (g,AtJoin site r s) <- outcomes]
      methods = M.fromList [(site,Field site result) | (site,_,_,_) <- edges]
      enters = [Invoke (methods M.! site) g (onPath g . (\p -> case p of IncomingError -> r; ReachedPosition -> s))
               | (site,g,r,s) <- edges]
  unless (not (null enters)) (Left "join has no invocations")
  pure (Model (Join capt enters) outcomes)

-- One step at the iteration boundary. Again is an answer (not "no
-- behavior"): the caller can supply a new packet of helper outcomes.
type Inputs = Input -> Integer
data Answer = Via String Integer Integer (Reply Integer)
            | Early (Reply Integer) | Next Integer Integer deriving (Eq,Show)

step :: Model -> Inputs -> Either String Answer
step (Model j outs) env = case ([a | (g,a) <- outs, evalB env g],
                                [(m,r) | m <- calls j,Just r <- [forward env j m]]) of
  ([AtJoin site _ _],[(m,r)]) | site == origin (method m) ->
    Right (Via site (arg m IncomingError) (arg m ReachedPosition) r)
  ([Returned r],[]) -> Right (Early (mapReply (evalI env) r))
  ([Again p s],[]) -> Right (Next (evalI env p) (evalI env s))
  _ -> Left "not a single consistent exit"
  where arg m = evalI env . arguments m

data Demand = Error | Eof | Crosses | ErrorCrosses deriving (Eq,Enum,Bounded)
demandName :: Demand -> String
demandName d = case d of Error -> "error"; Eof -> "eof"; Crosses -> "crosses"; ErrorCrosses -> "error-crosses"
parseDemand :: String -> Either String Demand
parseDemand s = need ("demand " ++ s ++ "; expected error/eof/crosses/error-crosses")
  (lookup s [(demandName d,d) | d <- [minBound..maxBound]])

predicate :: Eq v => I v -> I v -> Demand -> Reply (I v) -> B v
predicate off old d r = case d of
  Error -> failed; Eof -> neg inRange; Crosses -> crosses; ErrorCrosses -> failed .&&. crosses
  where failed = Lt (rc r) (K 0); inRange = Lt off (size r); crosses = neg (Lt off old) .&&. inRange
selected :: Demand -> Reply (I Formal) -> B Formal
selected = predicate (V (Captured ReadOffset)) (V (Captured OldSize))

defaults :: Inputs
defaults k = case k of
  Old -> 4096; Live -> 8192; Offset -> 4096; EntryPos -> 4096
  SubmitPos -> 8192; PartialPos -> 6144; _ -> 0

readInputs :: [String] -> Either String Inputs
readInputs kv = do
  table <- foldM one M.empty kv
  pure (\k -> M.findWithDefault (defaults k) k table)
  where
    one table pair = case break (=='=') pair of
      (n,'=':v) -> do
        k <- need n (lookup n [(inputName i,i) | i <- inputs])
        x <- need ("integer for " ++ n) (readMaybe v)
        unless (M.notMember k table) (Left ("duplicate " ++ n))
        let valid = case k of
              Progress -> elem x [0,1]; Emergency -> elem x [0,1]
              _ | elem k [Dirty,MapRC,SubmitRC,PartialRC] -> -4095 <= x && x <= 0
                | otherwise -> x >= 0 && x <= 9223372036854775807
        unless valid (Left ("out of projection domain: " ++ pair))
        pure (M.insert k x table)
      _ -> Left ("expected name=value: " ++ pair)

fieldReport :: Model -> String
fieldReport (Model j _) = unlines $
  ["update_disksize: one continuation, one method per incoming C edge.",
   "Shared inode/handle projection: framed old; live and dirty_rc are answers if sampled. Offset is the observer's input.",
   "Packet: (incoming_error, reached_position); positions are helper POST-state, not frozen heap."] ++
  [origin (method m) ++ "  when " ++ readB inputName (enabled m) ++
   "\n  packet = (" ++ term (arguments m IncomingError) ++ ", " ++ term (arguments m ReachedPosition) ++ ")"
   | m <- calls j] ++ ["Other exits: early return or another iteration; neither invokes this join."]
  where term = readI inputName

-- Separately specified compact oracle for the pinned source; never used to
-- produce a forward result or the extracted preimage. exportChecks compares
-- it with the C-derived IR (including each predecessor guard).
data Kind = Partial | SubmitError | Exhausted deriving (Eq,Show,Enum,Bounded)
specKind :: String -> Either String Kind
specKind site = case [k | (s,k) <- [("2622",Partial),("2649",SubmitError),("2650",Exhausted)], isInfixOf s site] of
  [k] -> Right k; _ -> Left ("unrecognized pinned C edge in independent spec: " ++ site)

specGuard :: Kind -> B Input
specGuard k = case k of
  Partial -> badMap .&&. zero Emergency .&&. transient .&&. nonzero (V Progress) .&&. zero PartialRC
  SubmitError -> neg badMap .&&. badSubmit
  Exhausted -> neg badMap .&&. neg badSubmit .&&. zero Remaining
  where
    zero i = EqI (V i) (K 0)
    badMap = Lt (V MapRC) (K 0); badSubmit = Lt (V SubmitRC) (K 0)
    err n = EqI (V MapRC) (K n)
    transient = err (-12) .||. err (-11) .||. (err (-28) .&&. nonzero (V FreeClusters))

specPacket :: Kind -> (Input,Input)
specPacket Partial = (MapRC,PartialPos)
specPacket _ = (SubmitRC,SubmitPos)

specReply :: Kind -> Reply (I Input)
specReply k = Reply err new where
  (e,p) = specPacket k; a = V e; s = V p; old = V Old; live = V Live
  clipped = ite (Lt live s) live s; new = ite (Lt old clipped) clipped old
  err = ite (Lt old s .&&. EqI a (K 0)) (V Dirty) a

-- Human-readable, factored form of the *specific* demands. Independently
-- check the crossing simplification instead of relying on pretty syntax.
specDemand :: Kind -> Demand -> B Input
specDemand k d = case d of
  ErrorCrosses -> crosses .&&. (Lt a (K 0) .||. (EqI a (K 0) .&&. Lt (V Dirty) (K 0)))
  Crosses -> crosses
  Eof -> neg (Lt (V Offset) (V Old)) .&&. (neg (Lt (V Offset) (V p)) .||. neg (Lt (V Offset) (V Live)))
  Error -> predicate (V Offset) (V Old) d (specReply k)
  where
    (e,p) = specPacket k; a = V e
    crosses = neg (Lt (V Offset) (V Old)) .&&. Lt (V Offset) (V p) .&&. Lt (V Offset) (V Live)

rawReport :: Model -> Demand -> String
rawReport (Model j _) d = unlines $
  ["Preimage of " ++ demandName d ++ ", conditional on entering this iteration; one row per method.",
   "C-derived guard and demand (SMT-LIB; prefix <, =, not, ite):"] ++
  [origin (method m) ++ "\n  " ++ emitB inputName (backward j (selected d) m) | m <- calls j] ++
  ["An early return/backedge does not invoke these methods. EOF here tests the size boundary, not read errors."]

-- A display rule, not a replacement semantics: recognize the exact parsed
-- suffix terms. A source change that breaks the pattern falls back to the
-- actual symbolic preimage. The independent SMT challenge checks the rule.
recognized :: Reply (I Formal) -> Bool
recognized r = r == Reply err new where
  old = V (Captured OldSize); live = V (Captured LiveSize); dirty = V (Captured DirtyResult)
  e = V (Parameter IncomingError); p = V (Parameter ReachedPosition)
  err = ite (Lt old p) (ite (EqI e (K 0)) dirty e) e
  bump v = ite (Lt old v) v old
  new = ite (Lt old p) (ite (Lt live p) (bump live) (bump p)) old

whyReport :: Model -> Demand -> String
whyReport model@(Model j _) d
  | not (all (recognized . fieldBody . method) (calls j)) = rawReport model d
  | otherwise = unlines $
      ["What must hold for " ++ demandName d ++ " on an invocation of update_disksize?",
       "1. The invocation must satisfy its C guard and bind its (e, p) together:"] ++
      ["  " ++ origin (method m) ++ ": " ++ readB inputName (enabled m)
           ++ " -> (" ++ readI inputName (arguments m IncomingError)
           ++ ", " ++ readI inputName (arguments m ReachedPosition) ++ ")" | m <- calls j] ++
      ["2. With THAT packet: " ++ condition,
       "Here e=incoming errno, p=helper post-position, old=prior recorded size, live=sampled i_size.",
       "Use join-raw for the unreduced preimage. Early returns and backedges do not invoke a field."]
  where
    crossing = "old <= offset and offset < p and offset < live"
    condition = case d of
      Error -> "(if p > old and e = 0 then dirty_rc else e) < 0"
      Eof -> "old <= offset and (p <= offset or live <= offset)"
      Crosses -> crossing
      ErrorCrosses -> crossing ++ " and (e < 0 or (e = 0 and dirty_rc < 0))"

runReport :: Model -> Inputs -> Either String String
runReport model env = do
  a <- step model env
  let exposure r =
        let off = env Offset; classify s = if off < s then "in-range" else "EOF-boundary"
        in ["helper return=" ++ show (rc r) ++ "; recorded inode size=" ++ show (size r),
            "positive-length read at " ++ show off ++ ": " ++ classify (env Old) ++ " -> " ++ classify (size r)
              ++ " IF this size is published and later reopened; no payload or read errno inferred."]
  pure (unlines (case a of
    Via site err pos r -> ["method: " ++ site, "packet: incoming_error=" ++ show err ++
                          ", reached_position=" ++ show pos] ++ exposure r
    Early r -> ["early return; update_disksize not invoked"] ++ exposure r
    Next p s -> ["backedge; no helper return yet: progress=" ++ show p ++ ", start_pos=" ++ show s]))

exportChecks :: Model -> Either String (IO ())
exportChecks (Model j outs) = do
  let ms = calls j
  ks <- mapM (specKind . origin . method) ms
  unless (S.size (S.fromList (map fromEnum ks)) == 3 && length ks == 3)
    (Left "independent spec expects three distinct fields")
  let eb = emitB inputName; ei = emitI inputName
      equal x y = "(= " ++ x ++ " " ++ y ++ ")"
      eqb x y = equal (eb x) (eb y)
      eqi x y = equal (ei x) (ei y)
      fieldChecks (m,k) =
        let (e,p) = specPacket k
            got = mapReply (plugI (bindings j m)) (fieldBody (method m))
            want = specReply k
        in [eqb (enabled m) (specGuard k),eqi (arguments m IncomingError) (V e),
            under m (eqi (arguments m ReachedPosition) (V p)),
            under m (eqi (rc got) (rc want)),under m (eqi (size got) (size want))] ++
           [eqb (backward j (selected d) m) (specGuard k .&&. specDemand k d) | d <- [minBound..maxBound]]
      under m p = "(=> " ++ eb (enabled m) ++ " " ++ p ++ ")"
      gs = map fst outs
      exactlyOne = equal ("(+ " ++ unwords ["(ite " ++ eb g ++ " 1 0)" | g <- gs] ++ ")") "1"
      checks = exactlyOne : concatMap fieldChecks (zip ms ks)
      contents = unlines $ ["; Author: Carter Schonwald", "; Negation of all obligations, over arbitrary Int inputs.",
                             "(set-logic QF_LIA)"] ++
        ["(declare-const " ++ inputName k ++ " Int)" | k <- inputs] ++
        ["(assert (not (and " ++ unwords checks ++ ")))","(check-sat)"]
      dir = ".generated" </> "append" </> "join"; file = dir </> "JoinObligations.smt2"
  pure $ do createDirectoryIfMissing True dir; writeFile file contents
            putStrLn (file ++ " -- " ++ show (length checks) ++ " obligations; expect unsat")

-- Boundary test vectors for forward/backward adjunction and a compiled-C
-- differential oracle. The matrix pairs each control pattern with five
-- size regimes (including a partial cutoff and live shrinking below old).
vectors :: [Inputs]
vectors =
  [env | m <- [0,-5,-11,-12,-28], s <- [0,-5], p <- [0,-5], pr <- [0,1],
         em <- [0,1], free <- [0,3], more <- [0,1], dirty <- [0,-30],
         (old,live,off,entry,sub,part) <- [(0,0,0,0,0,0),(4096,8192,4096,4096,8192,6144),
           (4096,6144,6144,4096,8192,6144),(8192,4096,5000,8192,12288,10240),
           (4096,8192,7000,4096,8192,6144)],
         let env k = case k of MapRC -> m; SubmitRC -> s; PartialRC -> p; Progress -> pr
                               Emergency -> em; FreeClusters -> free; Remaining -> more; Dirty -> dirty
                               Old -> old; Live -> live; Offset -> off; EntryPos -> entry
                               SubmitPos -> sub; PartialPos -> part]

testJoin :: Model -> Either String String
testJoin model@(Model j _) = do
  rs <- mapM check vectors
  let tags = nub rs; n = length vectors
  unless (length tags == 5) (Left ("missing method or nonjoin exit in matrix: " ++ show tags))
  pure ("PASS: " ++ show n ++ " boundary worlds; all 3 methods, early return and backedge; " ++
        show (n * length (calls j) * 4) ++ " forward/inverse-image comparisons")
  where
    check env = do
      a <- step model env
      let actual d r = evalB env (predicate (V Offset) (V Old) d (mapReply K r))
          holds m d = case forward env j m of Nothing -> False; Just r -> actual d r
      unless (and [evalB env (backward j (selected d) m) == holds m d
                  | m <- calls j, d <- [minBound..maxBound]]) (Left "forward/preimage mismatch")
      pure (case a of Via site _ _ _ -> site; Early _ -> "early"; Next _ _ -> "again")

-- Machine protocol: 14 integer inputs in the enumerated order, then
-- return|again, and two results. return=rc,size; again=progress,start_pos.
oracleRows :: Model -> Either String String
oracleRows model = unlines <$> mapM row vectors where
  row env = do
    a <- step model env
    let pair tag x y = unwords [tag,show x,show y]
        ret r = pair "return" (rc r) (size r)
        result = case a of Via _ _ _ r -> ret r; Early r -> ret r; Next p s -> pair "again" p s
    pure (unwords (map (show . env) inputs) ++ " " ++ result)

-- Hand TLC the guards and reply expressions, not an enumerated table of
-- Haskell answers. The finite fixture and invariants live in the target.
exportTlc :: Model -> IO ()
exportTlc (Model j outs) = do
  let root = ".generated" </> "append" </> "join" </> "tlc"
      mroot = "models" </> "append"
      var k = "a." ++ inputName k
      ti = tlaI var; tb = tlaB var
      row g tag site x y = "(IF " ++ tb g ++ " THEN {[tag |-> " ++ show tag ++
        ", edge |-> " ++ show site ++ ", x |-> " ++ ti x ++ ", y |-> " ++ ti y ++ "]} ELSE {})"
      via m = let Reply e s = mapReply (plugI (bindings j m)) (fieldBody (method m))
              in row (enabled m) "via" (origin (method m)) e s
      rows = map via (calls j) ++ [row g "early" "" e s | (g,Returned (Reply e s)) <- outs] ++
             [row g "again" "" p s | (g,Again p s) <- outs]
      inv = foldr (.||.) (T False) [backward j (selected ErrorCrosses) m | m <- calls j]
  createDirectoryIfMissing True root
  writeFile (root </> "ExtractedJoin.tla") $ unlines
    ["---- MODULE ExtractedJoin ----","EXTENDS Integers",
     "\\* Generated from the C-linked field bodies, invocations and other exits.",
     "Exits(a) == " ++ intercalate "\n  \\cup " rows, "Back(a) == " ++ tb inv, "===="]
  mapM_ (\n -> copyFile (mroot </> n) (root </> n)) ["ExploreJoin.tla","JoinExact.cfg","JoinError.cfg"]
  putStrLn (root ++ " : ExploreJoin.tla; JoinExact.cfg checks both directions; JoinError.cfg seeks a counterexample")
