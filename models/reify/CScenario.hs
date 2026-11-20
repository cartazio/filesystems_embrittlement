{-# LANGUAGE RankNTypes #-}
-- Author: Carter Schonwald. Application scenarios over imported functions.
-- No filesystem transition equations live here. Calls execute the supplied IR.
module CScenario
  ( Expr(..), Step(..), Predicate(..), Scenario(..), Runner(..), emitSMT, evaluate,
    Projection(..), declarations ) where
import qualified CFlow as C
import LocalANF (Symbol,Ty(..),Sig(..))
import Numeric.Natural (Natural)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Control.Monad (unless)
import Data.Char (isAsciiLower,isAsciiUpper,isDigit)

data Expr = Word Natural Integer | Input String | Address String
          | Result String | Cell String deriving (Eq,Show)
data Step = Call String Symbol [Expr] | Store String Expr deriving (Eq,Show)
data Predicate = Equal Expr Expr | Different Expr Expr | Nonzero Expr
               | All [Predicate] | Any [Predicate] | Not Predicate deriving (Eq,Show)
data Scenario = Scenario
  { inputs :: [(String,Natural)]
  , initial :: [(String,Expr)]
  , steps :: [Step]
  , observations :: [(String,Natural,Expr)]
  } deriving (Eq,Show)
data Projection = Observe Natural Expr | Demand Predicate | ConcreteTrace [String] | ConcreteValues [Expr]
  deriving (Eq,Show)
type Answer = Either String String
newtype Runner = Runner (forall r. C.Branch r -> Int -> Symbol -> [C.Val] -> C.Heap
                        -> (C.Val -> C.Heap -> Either String r) -> Either String r)
type Results = M.Map String C.Val

unique :: Ord a => String -> [a] -> Either String ()
unique what xs=unless(length xs==S.size(S.fromList xs))(Left("duplicate "++what))
identifier :: String -> Bool
identifier []=False
identifier(x:xs)=letter x && all(\c->letter c || isDigit c || c=='_')xs where
  letter c=isAsciiLower c || isAsciiUpper c || c=='_'
validate :: Scenario -> Either String ()
validate s=do
  unique "input"(map fst(inputs s))
  unique "initial cell"(map fst(initial s))
  unique "result name"[n | Call n _ _<-steps s]
  unique "observation"[n | (n,_,_)<-observations s]
  unless(all(identifier . fst)(inputs s))(Left "SMT input labels must be ASCII identifiers")
  unless(all(\(n,_,_)->identifier n)(observations s))(Left "SMT observation labels must be ASCII identifiers")
  unless(all(\w->w>0 && w<=128)(map snd(inputs s)++[w | (_,w,_)<-observations s]))
    (Left "scenario scalar widths must be between 1 and 128")
lookupE :: String -> M.Map String a -> Either String a
lookupE name=maybe(Left("unknown scenario name/cell: "++name))Right . M.lookup name
resolve :: M.Map String C.Val -> Results -> C.Heap -> Expr -> Either String C.Val
resolve _ _ _ (Word w n)
  | w>0 && w<=128=pure(C.value w n)
  | otherwise=Left "literal width outside 1..128"
resolve ins _ _ (Input n)=lookupE n ins
resolve _ rs _ (Result n)=lookupE n rs
resolve _ _ h (Cell n)=lookupE n h
resolve _ _ _ (Address n)=pure(C.P n)
bitTerm :: Natural -> C.Val -> Either String String
bitTerm expected(C.B width term _)
  | expected==width=pure term
  | otherwise=Left "observation width mismatch"
bitTerm _ _=Left "observation is not a bitvector"
predTerm :: (Expr -> Either String C.Val) -> Predicate -> Answer
predTerm val p=case p of
  Equal a b->equality a b
  Different a b->wrap "not" . (:[]) <$> equality a b
  Nonzero a->do
    v<-val a
    case v of
      C.B w x _->pure(wrap "distinct"[x,"(_ bv0 "++show w++")"])
      _->Left "nonzero expects a bitvector"
  All ps->combine "and" "true" ps
  Any ps->combine "or" "false" ps
  Not q->wrap "not" . (:[]) <$> predTerm val q
  where
    equality a b=do
      x<-val a; y<-val b
      case(x,y)of
        (C.B w t _,C.B v u _) | w==v->pure(wrap "="[t,u])
        (C.P x',C.P y')->pure(if x'==y' then "true" else "false")
        _->Left "equality requires matching scalar widths or abstract addresses"
    combine op empty ps=if null ps then pure empty else wrap op <$> mapM(predTerm val)ps
wrap :: String -> [String] -> String
wrap op args="("++unwords(op:args)++")"

-- Inputs omitted from assignments remain symbolic. Explicit assignments are
-- bit patterns at the declared width. Results and memory are threaded through
-- the IR continuation, so branch-local state is never flattened prematurely.
evaluate :: M.Map Symbol Sig -> Runner -> Int -> Scenario -> M.Map String Integer
         -> Projection -> Answer
evaluate sigs (Runner invoke) fuel s assignments projection=do
  validate s
  unless(all(\name->elem name(map fst(inputs s)))(M.keys assignments))(Left "assignment names an undeclared input")
  -- Reject incomplete concrete inputs up front. The concrete branch handler
  -- also rejects symbolic choices introduced later by external interpretations.
  case projection of
    ConcreteTrace _->requireConcrete
    ConcreteValues _->requireConcrete
    _->pure ()
  let ins=M.fromList[(name,maybe(C.B width("input_"++name)Nothing)(C.value width)(M.lookup name assignments))
                     | (name,width)<-inputs s]
  heap<-M.fromList <$> mapM(\(name,e)->do v<-resolve ins M.empty M.empty e; pure(name,v))(initial s)
  let run branch finish =
        let execute rs h trace rest=case rest of
              []->finish rs h trace
              Store cell e:xs->do
                old<-lookupE cell h; value<-resolve ins rs h e
                sameKind old value
                let h'=M.insert cell value h
                trace'<-snapshot ("store:"++cell) (C.U Void) h' trace
                execute rs h' trace' xs
              Call name symbol args:xs->do
                Sig types resultType<-maybe(Left("scenario call has no prototype: "++show symbol))Right(M.lookup symbol sigs)
                actuals<-mapM(resolve ins rs h)args
                unless(length types==length actuals)(Left "scenario call arity mismatch")
                sequence_[hasType t v | (t,v)<-zip types actuals]
                invoke branch fuel symbol actuals h $ \value h'->do
                  hasType resultType value
                  trace'<-snapshot name value h' trace
                  execute(M.insert name value rs)h' trace' xs
        in execute M.empty heap [] (steps s)
      snapshot name result h trace=case projection of
        ConcreteTrace cells->do
          values<-mapM(\cell->lookupE cell h >>= concrete)cells
          r<-concrete result
          pure(unwords(name:r:values):trace)
        _->pure trace
  case projection of
    Observe width e->C.renderSMT <$> run C.symbolicBranch (\rs h _->C.SMT <$> (resolve ins rs h e >>= bitTerm width))
    Demand p->C.renderSMT <$> run C.symbolicBranch (\rs h _->C.SMT <$> predTerm(resolve ins rs h)p)
    ConcreteTrace _->run C.concreteBranch (\_ _ trace->pure(unlines(reverse trace)))
    ConcreteValues es->run C.concreteBranch (\rs h _->unwords <$> mapM(\e->resolve ins rs h e >>= concrete)es)
  where
    requireConcrete=unless(all(\(name,_)->M.member name assignments)(inputs s))
      (Left "concrete projection requires assignments for every declared input")
    hasType(Bits w)(C.B v _ _)=unless(w==v)(Left "scenario argument/result width mismatch")
    hasType(Ptr _)(C.P _)=pure ()
    hasType Void(C.U Void)=pure ()
    hasType _ _=Left "scenario argument/result kind mismatch"
    sameKind(C.B w _ _)v=hasType(Bits w)v
    sameKind(C.P _)v=hasType(Ptr 0)v
    sameKind _ _=Left "scenario store requires a scalar/address cell"
    concrete(C.B w _ (Just n))=pure(show w++":"++show n)
    concrete(C.U Void)=pure "void"
    concrete(C.P p)=pure("address:"++show p)
    concrete _=Left "concrete trace requested with symbolic data"

declarations :: Scenario -> Either String [String]
declarations s=do
  validate s
  pure["(declare-const input_"++name++" (_ BitVec "++show width++"))" | (name,width)<-inputs s]
emitSMT :: M.Map Symbol Sig -> Runner -> Int -> Scenario -> [(String,Predicate)] -> Answer
emitSMT sigs invoke fuel s questions=do
  ds<-declarations s
  unique "query label"(map fst questions)
  unless(all(identifier . fst)questions)(Left "SMT query labels must be ASCII identifiers")
  obs<-mapM(\(name,width,e)->do
    term<-evaluate sigs invoke fuel s M.empty(Observe width e)
    pure("(define-fun obs_"++name++" () (_ BitVec "++show width++") "++term++")"))(observations s)
  qs<-mapM(\(name,p)->do
    term<-evaluate sigs invoke fuel s M.empty(Demand p)
    pure("(define-fun query_"++name++" () Bool "++term++")"))questions
  pure(unlines(["(set-logic QF_BV)"]++ds++obs++qs))
