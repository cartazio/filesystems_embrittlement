-- Author: Carter Schonwald. Interpret the imported fields, threading heap.
module CFlow (Val(..), Heap, Primitive, Boundary, Branch, SMT(..), concreteBranch, symbolicBranch,
              OpOn, BoundaryOn, value, run, runWith, runWithOrder, observerQueries, observerQueriesWith,
              conv, primitive, boundary, truth) where
import Control.Monad (unless)
import qualified Data.Map.Strict as M
import Data.Bits ((.&.), (.|.), complement, xor, shiftL, shiftR)
import Numeric.Natural (Natural)
import CData (fieldSpelling)
import qualified CObjectBytes as O
import qualified Language.C as C
import CFrontend
import LocalANF

data Val = B Natural String (Maybe Integer) | P String | ObjectRef O.Reference | U Ty deriving (Eq,Show)
type Heap = M.Map String Val
type Env = M.Map V Val
type Answer r = Either String r
type K r = Val -> Heap -> Answer r
type OpOn h = Op -> [Val] -> h -> Either String (Val,h)
type BoundaryOn h r = Symbol -> [Val] -> h -> (Val -> h -> Answer r) -> Answer r
type Primitive = OpOn Heap
type Boundary r = BoundaryOn Heap r
type Branch r = Val -> (Bool -> Answer r) -> Answer r

-- The interpreter cannot inspect or manufacture an answer of arbitrary r.
-- Branch interpretation belongs to the observation, not its rendered text.
newtype SMT = SMT { renderSMT :: String } deriving (Eq,Show)

concreteBranch :: Branch r
concreteBranch value' next = do
  (_,known) <- truth value'
  maybe (Left "concrete observation encountered unresolved branch") next known

symbolicBranch :: Branch SMT
symbolicBranch value' next = do
  (guard,known) <- truth value'
  case known of
    Just b -> next b
    Nothing -> do
      yes <- next True
      no <- next False
      pure (if yes==no then yes else SMT ("(ite "++guard++" "++renderSMT yes++" "++renderSMT no++")"))
value :: Natural -> Integer -> Val
value w n=B w ("(_ bv"++show v++" "++show w++")")(Just v) where v=mod n (2^w)
get :: (Ord k,Show k) => k -> M.Map k v -> Either String v
get k=maybe(Left("unbound "++show k))Right . M.lookup k
atom :: Env -> Atom -> Either String Val
atom env (Var v)=get v env
atom _ (BitLit w n)=pure(value w n)
atom _ (Addr s)=pure(P(show s))
atom _ (NullPtr _)=pure(P "null")
conv :: Bool -> Ty -> Val -> Either String Val
conv _ t (U _)=pure(U t)
conv _ (Ptr 0) p@P {}=pure p
conv _ (Ptr 0) p@ObjectRef {}=pure p
conv _ (Bits 1) (ObjectRef (O.Address _ _))=pure(value 1 1)
conv _ (Bits 1) (P p)=pure(value 1(if p=="null" then 0 else 1))
conv _ (Bits 1) (B w x n)
  | w/=1 = pure(maybe (B 1 ("(ite (= "++x++" (_ bv0 "++show w++")) #b0 #b1)") Nothing)
                          (\i->value 1(if i==0 then 0 else 1))n)
conv sg (Bits w) (B v x n)
  | w==v=pure(B v x n)
  | Just a<-n=pure(value w (if sg && w>v then asSigned v a else a))
  | w<v=pure(B w ("((_ extract "++show(w-1)++" 0) "++x++")")Nothing)
  | otherwise=pure(B w ("((_ "++(if sg then "sign_extend" else "zero_extend")++" "++show(w-v)++") "++x++")")Nothing)
conv _ t x=Left("conversion "++show(t,x))
asSigned :: Natural -> Integer -> Integer
asSigned w x=if x>=2^(w-1) then x-2^w else x
term :: Val -> Either String String
term(B _ s _)=pure s
term v=Left("not an integer: "++show v)
call2 :: String -> String -> String -> String
call2 op x y="("++unwords[op,x,y]++")"
truth :: Val -> Either String (String,Maybe Bool)
truth(B w s n)=pure("(not (= "++s++" (_ bv0 "++show w++")))",(/=0)<$>n)
truth(ObjectRef (O.Address _ _))=pure("true",Just True)
truth(P p)=pure(if p=="null" then ("false",Just False) else ("true",Just True))
truth x=Left("not a guard: "++show x)

primitive :: Op -> [Val] -> Heap -> Either String (Val,Heap)
primitive op vs h = case (op,vs) of
  (Uninitialized t,[])->pure(U t,h)
  (Convert sg t,[v])->do x<-conv sg t v; pure(x,h)
  (AddressMember n,[P p])->pure(P(p++"."++fieldSpelling n),h)
  (Member n,[P p])->pure(P(p++"."++fieldSpelling n),h)
  (Load _ _,[P p])->do x<-get p h; pure(x,h)
  (AtomicModify t mode upd,[P p,arg]) | atomicAccess mode -> do
    old<-get p h
    a<-conv False t old
    b<-conv False t arg
    (v,_)<-primitive (Binary False (updateOp upd)) [a,b] h
    pure(v,M.insert p v h)
  (Store t _,[P p,v])->do _<-get p h; x<-conv False t v; pure(x,M.insert p x h)
  (Unary C.CNegOp,[P p])->boolean (if p=="null" then "true" else "false") (Just(p=="null"))
  (Binary _ o,[P p,P q]) | elem o [C.CEqOp,C.CNeqOp]->
    let b=if o==C.CEqOp then p==q else p/=q
    in boolean (if b then "true" else "false") (Just b)
  (Unary o,[B w x n])->case o of
    C.CPlusOp->pure(B w x n,h)
    C.CMinOp->un "bvneg" negate
    C.CCompOp->un "bvnot" complement
    C.CNegOp->boolean ("(= "++x++" (_ bv0 "++show w++"))") ((==0)<$>n)
    _->bad
    where un f g=pure(maybe(B w ("("++f++" "++x++")")Nothing)(value w . g)n,h)
  (Binary sg o,[a@(B w _ nx),b@(B v _ ny)]) | elem o [C.CShlOp,C.CShrOp] -> do
    -- SMT shifts require matching widths, unlike promoted C operands.
    -- Widen the operation, never truncate the count; narrow only the result.
    let width=max w v
        arithmetic=o==C.CShrOp && sg
        opcode=if o==C.CShlOp then "bvshl" else if arithmetic then "bvashr" else "bvlshr"
        concrete n count
          | count>=toInteger w = if arithmetic && asSigned w n<0 then -1 else 0
          | o==C.CShlOp = shiftL n(fromInteger count)
          | otherwise = shiftR (if arithmetic then asSigned w n else n)(fromInteger count)
    x<-conv arithmetic (Bits width) a >>= term
    y<-conv False (Bits width) b >>= term
    result<-case concrete <$> nx <*> ny of
      Just n->pure(value w n)
      Nothing->conv False (Bits w)(B width(call2 opcode x y)Nothing)
    pure(result,h)
  (Binary sg o,[B w x nx,B v y ny]) | w==v -> case o of
    C.CAddOp->arith "bvadd" (+)
    C.CSubOp->arith "bvsub" (-)
    C.CAndOp->arith "bvand" (.&.)
    C.COrOp->arith "bvor" (.|.)
    C.CXorOp->arith "bvxor" xor
    C.CEqOp->cmp "=" (==)
    C.CNeqOp->cmp "distinct" (/=)
    C.CLeOp->order "lt" (<)
    C.CGrOp->order "gt" (>)
    C.CLeqOp->order "le" (<=)
    C.CGeqOp->order "ge" (>=)
    C.CLndOp->logic "and" (&&)
    C.CLorOp->logic "or" (||)
    _->bad
    where
      arith f g=pure(maybe(B w(call2 f x y)Nothing)(value w)(g <$> nx <*> ny),h)
      cmp f g=boolean (call2 f x y)(if x==y then Just(g 0 0) else g <$> nx <*> ny)
      order suffix g=cmp ("bv"++(if sg then "s" else "u")++suffix)
        (\a b->g (if sg then asSigned w a else a)(if sg then asSigned w b else b))
      logic f g=do
        (a,ma)<-truth(B w x nx); (b,mb)<-truth(B v y ny)
        boolean(call2 f a b)(g <$> ma <*> mb)
  _->bad
  where
    boolean s n=pure(maybe(B 32 ("(ite "++s++" (_ bv1 32) (_ bv0 32))")Nothing)
                            (\b->value 32(if b then 1 else 0))n,h)
    bad=Left("primitive outside projection: "++show(op,vs))

boundary :: Boundary r
boundary name args h k=case (name,args) of
  -- Explicit projection marker; only this sequential domain reads immediately.
  (External "__reify_read_once_errseq",[P p])->get p h >>= \v->k v h
  (External "spin_lock",[P _])->k(U Void)h
  (External "spin_unlock",[P _])->k(U Void)h
  (External "trace_file_check_and_advance_wb_err",[P _,B 32 _ _])->k(U Void)h
  (External "cmpxchg",[P p,old,new])->do
    cur<-get p h
    if cur==old then k cur(M.insert p new h) else do
      x<-term cur; a<-term old; b<-term new
      k cur(M.insert p (B 32 ("(ite "++call2 "=" x a++" "++b++" "++x++")")Nothing)h)
  (External "clear_bit",[B 32 _ (Just i),P p])->do
    unless(i<64)(Left "clear_bit index outside projected word")
    v<-get p h
    (x,_)<-primitive(Binary False C.CAndOp)[v,value 64(complement(shiftL 1(fromInteger i)))]h
    k(U Void)(M.insert p x h)
  _->Left("missing boundary "++show(name,args))

run :: [Function Op] -> Branch r -> Int -> Symbol -> [Val] -> Heap -> K r -> Answer r
run = runWith primitive boundary

-- Unexpanded callees are interpretations supplied by the application model,
-- not a hard-coded list of successful helper answers in the control evaluator.
-- This is the sequential scalar/bitvector analysis, not a universal domain.
-- Other analyses can consume the same syntax without using this evaluator.
runWith :: OpOn h -> BoundaryOn h r -> [Function Op] -> Branch r -> Int -> Symbol -> [Val] -> h -> (Val -> h -> Answer r) -> Answer r
runWith = runWithOrder choose where
  choose [x] = x
  choose _ = Left "par-let requires an order interpretation"

-- Reconsider the enabled leaves on EVERY visit (also in loops/callees).
-- The observer may enumerate, pick a compiler order, or reject ambiguity.
runWithOrder :: ([Answer r] -> Answer r) -> OpOn h -> BoundaryOn h r -> [Function Op]
             -> Branch r -> Int -> Symbol -> [Val] -> h -> (Val -> h -> Answer r) -> Answer r
runWithOrder choose operation external fs branch = invoke where
  book=M.fromList[(s,f) | f@(Function s _ _ _)<-fs]
  bind pars args=do
    unless(length pars==length args)(Left "arity")
    vals<-sequence[conv False t v | (Bind _ t,v)<-zip pars args]
    pure(M.fromList[(x,v) | (Bind x _,v)<-zip pars vals])
  invoke fuel name args h k=case M.lookup name book of
    Nothing->external name args h k
    Just(Function _ pars _ b)->do env<-bind pars args; body fuel M.empty env b h k
  body fuel groups env (Block ss ex) h k=case ss of
    ParLet _:_->case ready ss of
      []->exit fuel groups env ex h k
      paths->choose[body fuel groups env (Block(s:remaining)ex) h k | (s,remaining)<-paths]
    Let(Bind v t)r:rest->rhs fuel groups env r h $ \x h'->do
      x'<-conv False t x; body fuel groups (M.insert v x' env)(Block rest ex)h' k
    Do r:rest->rhs fuel groups env r h $ \_ h'->body fuel groups env(Block rest ex)h' k
    Define g:rest->do
      cap<-mapM(\(_,a)->atom env a)(captures(header g))
      body fuel(M.insert(self g)(g,cap)groups)env(Block rest ex)h k
    []->exit fuel groups env ex h k
  rhs fuel groups env r h k=case r of
    Prim op as->do vs<-mapM(atom env)as; (x,h')<-operation op vs h; k x h'
    Apply a->app fuel groups env a h k
  app fuel groups env (App _ target as) h k=do
    unless(fuel>0)(Left "unfolding bound reached")
    vs<-mapM(atom env)as
    case target of
      FunctionAt(Addr s)->invoke(fuel-1)s vs h k
      FieldAt(Var j)l->do
        (g,cap)<-get j groups; Field ps _ b<-get l(fields g)
        local<-bind ps vs
        body(fuel-1)groups(M.union local cap)b h k
      _->Left("unresolved target "++show target)
  exit fuel groups env ex h k=case ex of
    Ret a->maybe(pure(U Void))(atom env)a >>= \v->k v h
    Tail a->app fuel groups env a h k
    If a yes no->do
      v<-atom env a
      branch v $ \b->exit fuel groups env(if b then yes else no)h k
    Switch {}->Left "switch not implemented in flow"

observerQueries :: [Function Op] -> Either String String
observerQueries fs=observerQueriesWith(run fs symbolicBranch)

observerQueriesWith :: (Int -> Symbol -> [Val] -> Heap -> K SMT -> Answer SMT) -> Either String String
observerQueriesWith invoke=do
  let heap=M.fromList[("file.f_wb_err",B 32 "cursor" Nothing),("file.f_mapping",P "mapping"),
                     ("mapping.wb_err",B 32 "wb" Nothing),("mapping.flags",value 64 3)]
      obs=invoke 512 (External "file_check_and_advance_wb_err")[P "file"]
      both final=renderSMT <$> (obs heap $ \a h->obs h $ \b _->do x<-term a; y<-term b; pure(SMT(final x y)))
  fwd<-both(call2 "concat")
  back<-both(\a b->call2 "and" (call2 "=" a "#xfffffffb")(call2 "=" b "#x00000000"))
  pure(unlines["(set-logic QF_BV)","(declare-const wb (_ BitVec 32))",
    "(declare-const cursor (_ BitVec 32))","(define-fun answers () (_ BitVec 64) "++fwd++")",
    "(define-fun pre () Bool "++back++")"])
