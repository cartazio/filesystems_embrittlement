{-# LANGUAGE DeriveFunctor, DeriveFoldable, DeriveTraversable, TemplateHaskell, PatternSynonyms, OrPatterns #-}
-- Author: Carter Schonwald. Executable CPS normalization experiment.
-- LocalANF is the current ingestion syntax; this output has only jumps.
module LocalCPS (Type(..), pattern ControlTypeV1, Binder(..), Atom(..), Incoming(..), Group(..),
                 Field(..), Function(..), Block(..), Stmt(..), Slot(..), Structural(..), Exit(..), bindStructural, normalize, normalizeNamed) where
import ClosedCases (closedCases)
import Data.List.NonEmpty (NonEmpty((:|)))
import qualified LocalANF as A
import qualified ParLet as P
import LocalANFIndex (indexCallers)
import LocalANF (V(..), Label(..), Symbol, SiteNo(..))
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Int (Int64)
import Control.Monad.State.Strict
import Control.Monad (foldM, unless)

data Type = DataType A.Ty | Entry [Type] | Record (M.Map Label [Type])
  deriving (Eq,Show)
data Binder = Bind V Type deriving (Eq,Show)
data Atom = Var V | Scalar A.Atom | Global Symbol | Select Atom Label | Unit | ParEntry (P.Plan Type)
  deriving (Eq,Show)
data Incoming = Incoming A.Site [Atom] deriving (Eq,Show)
data Group op = Group
  { self :: V
  , captures :: M.Map V (Type,Atom)
  , callers :: M.Map Label [Incoming]
  , fields :: M.Map Label (Field op)
  } deriving (Eq,Show,Functor,Foldable,Traversable)
data Field op = Field [Binder] (Block op) deriving (Eq,Show,Functor,Foldable,Traversable)
data Function op = Function Symbol [Binder] (Block op) deriving (Eq,Show,Functor,Foldable,Traversable)
data Block op = Block [Stmt op] Exit deriving (Eq,Show,Functor,Foldable,Traversable)
-- A TupleLet is ONE simultaneous unboxed binding, including zero results.
-- These structural operations do not allocate a tuple or imply C-object frees.
data Slot = Live Binder | Dead Type deriving (Eq,Show)
data Structural = Split Atom | Drop [Atom] deriving (Eq,Show)
data Stmt op = Let A.Binder op [Atom] | Do op [Atom] | Define (Group op)
             | TupleLet [Slot] Structural
  deriving (Eq,Show,Functor,Foldable,Traversable)
data Exit = Jump SiteNo Atom [Atom] | If Atom Exit Exit | BindExit [Slot] Structural Exit
          | Switch Atom (M.Map Integer Exit) Exit deriving (Eq,Show)

-- A structural binding consumes the roots of its inputs and introduces the
-- live outputs simultaneously. Read every input in the old scope. Dead slots
-- still have a position and a type, but never acquire a name. Both scope
-- checking and execution use this operation, differing only in the payload.
bindStructural :: Monad m
               => (Atom -> m a) -> (Type -> a -> m a) -> (Int -> Int -> m ())
               -> M.Map V a -> [Slot] -> Structural -> m (M.Map V a)
bindStructural resolve check arity env slots rhs = case rhs of
  Drop inputs -> do
    mapM_ resolve inputs
    unless (null slots) (arity (length slots) 0)
    pure (foldr consume env inputs)
  Split input -> do
    x <- resolve input
    let bind scope (Live (Bind v t)) = do
          checked <- check t x
          pure (M.insert v checked scope)
        bind scope (Dead t) = check t x >> pure scope
    foldM bind (consume input env) slots
  where
    consume (Var v) = M.delete v
    consume (Select a _) = consume a
    consume (Scalar {}; Global {}; Unit; ParEntry {}) = id

$(closedCases "ControlTypeV1" ''Type ('DataType :| ['Entry,'Record]))

-- Code entries and return continuations are ordinary values. The difference
-- between a call and a return is solely which entry receives which arguments.
type Scope = M.Map V (Type,Atom)
type Build = StateT (Int64,M.Map V String) (Either String)
fresh :: Build V
fresh=do
  (n,hints)<-get
  unless(n<maxBound)(lift(Left "CPS identity supply exhausted"))
  put(n+1,hints); pure(V n)
freshNamed :: String -> Build V
freshNamed name=do
  v<-fresh
  modify(\(n,hints)->(n,M.insert v name hints))
  pure v
jump :: Atom -> [Atom] -> Build Exit
jump f args=do V n<-fresh; pure(Jump(SiteNo n)f args)
lookupE :: (Ord k,Show k) => String -> k -> M.Map k a -> Either String a
lookupE what key=maybe(Left(what++": "++show key))Right . M.lookup key
datum :: A.Ty -> Type
datum(A.Methods fs)=Record(M.map signature fs)
datum t=DataType t
signature :: A.Sig -> [Type]
signature(A.Sig args ret)=map datum args++[Entry [datum ret]]
binding :: A.Binder -> Binder
binding(A.Bind v t)=Bind v(datum t)
extend :: [Binder] -> Scope -> Scope
extend bs scope=M.union(M.fromList[(v,(t,Var v)) | Bind v t<-bs])scope
atom :: Scope -> A.Atom -> Build Atom
atom scope(A.Var v)=snd <$> lift(lookupE "unbound normalization input" v scope)
atom _ a=pure(Scalar a)
target :: Scope -> A.Target -> Build Atom
target _ (A.FunctionAt(A.Addr s))=pure(Global s)
target scope(A.FunctionAt a)=atom scope a
target scope(A.FieldAt a l)=Select <$> atom scope a <*> pure l

-- Each original binder remains unique. Fresh binders introduced for copied
-- lexical captures and continuations start above every original binder.
normalize :: M.Map Symbol A.Sig -> [A.Function op] -> Either String [Function op]
normalize external funs=fst <$> normalizeNamed M.empty external funs

normalizeNamed :: M.Map V String -> M.Map Symbol A.Sig -> [A.Function op]
               -> Either String ([Function op],M.Map V String)
normalizeNamed hints external funs
  | largest==maxBound=Left "CPS identity supply exhausted"
  | otherwise=do
      _<-indexCallers funs
      (fs,(_,names))<-runStateT(mapM function funs)(largest+1,hints)
      pure(fs,names)
  where
  ids=concatMap functionIds funs
  largest=maximum((-1):[n | V n<-ids])
  sigs=M.union(M.fromList[(s,A.Sig [t | A.Bind _ t<-ps]r) | A.Function s ps r _<-funs])external
  function(A.Function name ps ret b)=do
    k<-freshNamed "k"
    let kt=Entry[datum ret]; pars=map binding ps++[Bind k kt]
    Function name pars <$> block (extend pars M.empty) (Var k) kt b

  block env k kt (A.Block ss ex)=case ss of
    []->Block [] <$> end env k ex
    A.Let b@(A.Bind v t)(A.Prim op as):rest->do
      args<-mapM(atom env)as
      prepend(Let b op args) <$> block (M.insert v(datum t,Var v)env) k kt(A.Block rest ex)
    A.Do(A.Prim op as):rest->do
      args<-mapM(atom env)as
      prepend(Do op args) <$> block env k kt(A.Block rest ex)
    A.ParLet bs:rest->parallel env k kt bs (A.Block rest ex)
    A.Define g:rest->do
      g'<-group env g
      let t=Record(M.map(\(A.Field ps ret _)->signature(A.Sig [a | A.Bind _ a<-ps]ret))(A.fields g))
      prepend(Define g') <$> block(M.insert(A.self g)(t,Var(A.self g))env)k kt(A.Block rest ex)
    A.Let b(A.Apply call):rest->resume env k kt (Just b) call (A.Block rest ex)
    A.Do(A.Apply call):rest->resume env k kt Nothing call (A.Block rest ex)

  -- Eta reduction is valid only when no result conversion remains. This is
  -- continuation forwarding, not a special primitive kind of tail call.
  resume env k kt (Just(A.Bind v t)) (A.App _ dest actuals) (A.Block [] (A.Ret(Just(A.Var w))))
    | v==w,kt==Entry[datum t],knownReturn env dest==Just(datum t)=do
        callee<-target env dest; args<-mapM(atom env)actuals
        Block [] <$> jump callee(args++[k])
  resume env k kt result (A.App _ dest actuals) rest=do
    resultType<-case result of
      Just(A.Bind _ t)->pure t
      Nothing->returnType env dest
    parameter<-maybe (do v<-fresh; pure(A.Bind v resultType)) pure result
    j<-freshNamed "continuation"; ck<-freshNamed "k"
    copied<-mapM copy(M.toList(M.restrictKeys env(freeBlock rest)))
    let caps=M.insert ck(kt,k)(M.fromList[(inner,(t,a)) | (_,inner,t,a)<-copied])
        inside=M.fromList[(old,(t,Var inner)) | (old,inner,t,_)<-copied]
        label=Label "resume"
        pars=[binding parameter]
    body<-block(extend pars inside)(Var ck)kt rest
    callee<-target env dest; args<-mapM(atom env)actuals
    ex<-jump callee(args++[Select(Var j)label])
    let g=Group j caps M.empty(M.singleton label(Field pars body))
    -- The source call's continuation has become this record field. No Apply
    -- or return instruction survives in the output language.
    pure(Block[Define g]ex)

  -- One local entry per leaf and one join. The distinguished jump target
  -- drives the same-thread partial order; no schedule is unrolled into code.
  parallel env k kt bindings rest=do
    let leaves=P.precedence bindings
        result(A.Let(A.Bind v t)_) = Just(v,datum t)
        result(A.Define g) = Just(A.self g,Record(M.map fieldSig(A.fields g)))
        result (A.Do _) = Nothing
        result (A.ParLet _) = Nothing -- groups have no single result; precedence visits leaves
        produced=maybe (DataType A.Void) snd . result
        fieldSig(A.Field ps t _) = signature(A.Sig [a | A.Bind _ a<-ps] t)
        export=M.fromList[(v,(i,t)) | (i,(_,s))<-zip [0..] leaves,Just(v,t)<-[result s]]
        packet body=M.toList(M.restrictKeys export(freeBlock body))
        slotIds=map(fst . snd)
        label i=Label("rhs"++show (i::Int))
        joinLabel=Label "join"
        residual s=A.Block [s](A.Ret(A.Var . fst <$> result s))
        packets=[packet(residual s) | (_,s)<-leaves]
        joinPacket=packet rest
    p<-lift(P.plan (zipWith (\(deps,s) args->P.Operand deps(slotIds args)(produced s)) leaves packets)
                   (slotIds joinPacket))
    recId<-freshNamed "bindings"
    ck<-freshNamed "k"
    copied<-mapM copy(M.toList(M.restrictKeys env(freeBlock(prefix bindings rest))))
    let caps=M.insert ck(kt,k)(M.fromList[(inner,(t,a)) | (_,inner,t,a)<-copied])
        outer=M.fromList[(old,(t,Var inner)) | (old,inner,t,_)<-copied]
        params args=do
          actual<-mapM (const fresh) args
          pure(zipWith (\v (_,(_,t))->Bind v t) actual args,
               M.union (M.fromList[(old,(t,Var v)) | (v,(old,(_,t)))<-zip actual args]) outer)
    methods<-sequence [do
        (ps,inside)<-params args
        retK<-freshNamed "k"
        let t=Entry[produced s]
        b<-block inside (Var retK) t (residual s)
        pure(label i,Field(ps++[Bind retK t])b)
      | (i,((_,s),args))<-zip [0..](zip leaves packets)]
    (joinParams,joinScope)<-params joinPacket
    body<-block joinScope (Var ck) kt rest
    let fs=M.fromList((joinLabel,Field joinParams body):methods)
    ex<-jump (ParEntry p) [Select(Var recId) l | l<-map fst methods++[joinLabel]]
    pure(Block [Define(Group recId caps M.empty fs)] ex)
    where prefix bs (A.Block ss ex)=A.Block(A.ParLet bs:ss)ex

  returnType env dest=case dest of
    A.FunctionAt(A.Addr s)->do A.Sig _ ret<-lift(lookupE "missing callee signature" s sigs); pure ret
    A.FieldAt(A.Var v)l->do
      (t,_)<-lift(lookupE "missing receiver type" v env)
      case t of
        Record fs->do
          args<-lift(lookupE "missing field type" l fs)
          case reverse args of
            Entry[DataType ret]:_->pure ret
            _->lift(Left "non-data ignored result")
        _->lift(Left "ignored call on non-record")
    _->lift(Left "ignored indirect call needs a signature")

  knownReturn env dest=case dest of
    A.FunctionAt(A.Addr s)->case M.lookup s sigs of Just(A.Sig _ ret)->Just(datum ret); _->Nothing
    A.FieldAt(A.Var v)l->do
      (Record fs,_)<-M.lookup v env
      args<-M.lookup l fs
      case reverse args of Entry[ret]:_->Just ret; _->Nothing
    _->Nothing

  group env g=do
    explicit<-mapM(\(t,a)->do x<-atom env a; pure(datum t,x))(A.captures(A.header g))
    -- Parent record references were implicit in the ingestion interpreter's
    -- group environment. Make those lexical captures explicit here too.
    outer<-mapM copy[(v,ta) | (v,ta@(Record _,_))<-M.toList env,S.member v(freeGroup g)]
    let caps=M.union explicit(M.fromList[(inner,(t,a)) | (_,inner,t,a)<-outer])
        scope=M.union(M.mapWithKey(\v(t,_)->(t,Var v))explicit)
                (M.fromList[(old,(t,Var inner)) | (old,inner,t,_)<-outer])
        recordTy=Record(M.map(\(A.Field ps ret _)->signature(A.Sig[t | A.Bind _ t<-ps]ret))(A.fields g))
        recursive=M.insert(A.self g)(recordTy,Var(A.self g))scope
    fs<-mapM(\(A.Field ps ret b)->do
      k<-freshNamed "k"
      let kt=Entry[datum ret]; pars=map binding ps++[Bind k kt]
      Field pars <$> block(extend pars recursive)(Var k)kt b)(A.fields g)
    pure(Group(A.self g)caps M.empty fs)

  end env k ex=case ex of
    A.Ret a->do value<-maybe(pure Unit)(atom env)a; jump k[value]
    A.Tail(A.App _ dest as)->do f<-target env dest; args<-mapM(atom env)as; jump f(args++[k])
    A.If a y n->If <$> atom env a <*> end env k y <*> end env k n
    A.Switch a cs d->Switch <$> atom env a <*> mapM(end env k)cs <*> end env k d
  copy(old,(t,a))=do
    (_,names)<-get
    inner<-case M.lookup old names of
      Just name->freshNamed name
      Nothing->fresh
    pure(old,inner,t,a)
  prepend s(Block ss ex)=Block(s:ss)ex

functionIds :: A.Function op -> [V]
functionIds(A.Function _ ps _ b)=[v | A.Bind v _<-ps]++blockIds b
blockIds :: A.Block op -> [V]
blockIds(A.Block ss _)=concatMap one ss where
  one(A.Let(A.Bind v _)_)=[v]
  one(A.ParLet lanes)=concatMap (concatMap one) lanes
  one(A.Do _) = []
  one(A.Define g)=A.self g:M.keys(A.captures(A.header g))++concat
    [[v | A.Bind v _<-ps]++blockIds b | A.Field ps _ b<-M.elems(A.fields g)]

-- Lexical free variables determine continuation captures. Identity is the
-- resolved binder, never source spelling. Header actuals use the outer scope.
freeAtom :: A.Atom -> S.Set V
freeAtom(A.Var v)=S.singleton v
freeAtom _=S.empty
freeApp :: A.App -> S.Set V
freeApp(A.App _ dest as)=S.unions(map freeAtom(receiver:as)) where
  receiver=case dest of A.FunctionAt a->a; A.FieldAt a _->a
freeBlock :: A.Block op -> S.Set V
freeBlock(A.Block ss ex)=foldr stmt(end ex)ss where
  stmt(A.Let(A.Bind v _)r)rest=S.union(rhs r)(S.delete v rest)
  stmt(A.ParLet lanes)rest=foldr stmt rest (concat lanes) -- only on scope-checked input
  stmt(A.Do r)rest=S.union(rhs r)rest
  stmt(A.Define g)rest=S.union(freeGroup g)(S.delete(A.self g)rest)
  rhs(A.Prim _ as)=S.unions(map freeAtom as)
  rhs(A.Apply a)=freeApp a
  end(A.Ret a)=maybe S.empty freeAtom a
  end(A.Tail a)=freeApp a
  end(A.If a y n)=S.unions[freeAtom a,end y,end n]
  end(A.Switch a cs d)=S.unions(freeAtom a:end d:map end(M.elems cs))
freeGroup :: A.Group op -> S.Set V
freeGroup g=S.union actuals body where
  actuals=S.unions[freeAtom a | (_,a)<-M.elems(A.captures(A.header g))]
  locals=S.insert(A.self g)(M.keysSet(A.captures(A.header g)))
  body=S.unions[S.difference(freeBlock b)(S.union locals(S.fromList[v | A.Bind v _<-ps]))
                | A.Field ps _ b<-M.elems(A.fields g)]
