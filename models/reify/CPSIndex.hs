{-# LANGUAGE OrPatterns #-}
{-# OPTIONS_GHC -Werror=incomplete-patterns #-}
-- Author: Carter Schonwald. Lexical scope/freshness and direct jump backlinks.
-- Unknown continuation targets remain explicit; no guessed caller edges.
module CPSIndex (indexJumps, OpenJump(..)) where
import qualified ParLet as P
import LocalCPS
import qualified LocalANF as A
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Control.Monad (unless,foldM)

data OpenJump = OpenJump A.Site Atom [Atom] deriving (Eq,Show)
data Fact = Bound A.V | RecordDef A.V [A.Label] | Alias A.V Atom
          | Use A.Site Atom [Atom]
facts :: Function op -> [Fact]
facts(Function name ps b)=bound ps++block(A.InFunction name)b where
  bound bs=[Bound v | Bind v _<-bs]
  block owner(Block ss ex)=concatMap(stmt owner)ss++end owner ex
  stmt _ (Let(A.Bind v _) _ _)=[Bound v]
  stmt _ Do {}=[]
  stmt _ (TupleLet slots rhs)=structFacts slots rhs
  stmt _ (Define g)=Bound(self g):RecordDef(self g)(M.keys(fields g)):
    concat[[Bound v,Alias v a] | (v,(_,a))<-M.toList(captures g)]++
    concat[bound ps'++block(A.InField(self g)l)b' | (l,Field ps' b')<-M.toList(fields g)]
  structFacts slots rhs=concatMap one slots where
    one (Dead _)= []
    one (Live (Bind v _))=Bound v:case rhs of Split a->[Alias v a]; Drop _->[]
  end owner(BindExit slots rhs ex)=structFacts slots rhs++end owner ex
  end owner(Jump site f as)=[Use(A.Site owner site)f as]
  end owner(If _ y n)=end owner y++end owner n
  end owner(Switch _ cs d)=concatMap(end owner)(M.elems cs)++end owner d

-- Only control structure is checked here. Scalar conversions are still a
-- domain operation; there is no C calling-convention or ABI proof here.
-- An unresolved external alone may have an unknown signature. The plan's
-- declared slot types connect producers, downstream inputs and the join.
data Shape = Datum | Code (Maybe [Shape]) | Fields (M.Map A.Label Shape)
  deriving (Eq,Show)

shape :: Type -> Shape
shape(DataType _)=Datum
shape(Entry ts)=code(map shape ts)
shape(Record fs)=Fields(M.map (code . map shape) fs)

code :: [Shape] -> Shape
code=Code . Just

accepts :: Shape -> Shape -> Bool
accepts Datum Datum=True
accepts (Fields a) (Fields b)=M.keysSet a==M.keysSet b &&
  and(M.elems(M.intersectionWith accepts a b))
accepts (Code a) (Code b)=case (a,b) of
  (Just xs,Just ys)->length xs==length ys && and(zipWith accepts xs ys)
  (Nothing,_) -> True -- unknown signature, not a zero-argument function
  (Just _,Nothing) -> True
accepts Datum (Fields {}; Code {})=False
accepts (Fields {}) (Datum; Code {})=False
accepts (Code {}) (Datum; Fields {})=False

wellScoped :: M.Map A.Symbol Shape -> Function op -> Either String ()
wellScoped globals (Function name ps b)=block(A.InFunction name)(bindings ps)b where
  bindings pars=M.fromList[(v,shape t) | Bind v t<-pars]
  expect tag wanted got=unless(accepts wanted got)(Left(tag++": expected "++show wanted++", got "++show got))
  atom scope (Var v)=maybe(Left("unbound CPS atom "++show v)) Right(M.lookup v scope)
  atom _ (Scalar a)=case a of
    A.Var v -> Left("source variable in scalar atom "++show v)
    (A.Addr {}; A.BitLit {}; A.NullPtr {}) -> Right Datum
  atom scope (Select a l)=do
    r<-atom scope a
    case r of
      Fields fs->maybe(Left("missing CPS field "++show l)) Right(M.lookup l fs)
      (Datum; Code {})->Left("selection on non-record: "++show a)
  atom _ (Global s)=Right(M.findWithDefault(Code Nothing)s globals)
  atom _ (ParEntry p)=do
    (producers,join)<-P.packetTypes (fmap shape p)
    pure (code ([code (args++[code [ret]]) | (args,ret)<-producers]++[code join]))
  atom _ Unit=Right Datum
  dat scope a=atom scope a >>= expect ("not a datum: "++show a) Datum
  block owner scope(Block ss ex)=case ss of
    Let(A.Bind v _) _ args:rest->mapM_(dat scope)args >> block owner(M.insert v Datum scope)(Block rest ex)
    Do _ args:rest->mapM_(dat scope)args >> block owner scope(Block rest ex)
    TupleLet slots rhs:rest->struct scope slots rhs >>= \scope'->block owner scope' (Block rest ex)
    Define g:rest->do
      let caps=M.map(shape . fst)(captures g)
          record=Fields(M.map(\(Field pars _)->code [shape t | Bind _ t<-pars])(fields g))
          inside=M.insert(self g)record caps
      mapM_(\(v,(t,a))->atom scope a >>= expect ("capture "++show v) (shape t))(M.toList(captures g))
      mapM_(\(l,Field pars body)->block(A.InField(self g)l)(M.union(bindings pars)inside)body)(M.toList(fields g))
      block owner(M.insert(self g)record scope)(Block rest ex)
    []->end owner scope ex
  struct scope slots rhs=do
    ts<-case rhs of
      Split a->do t<-atom scope a; pure(replicate(length slots)t)
      Drop as->mapM_(atom scope)as >> pure []
    unless(length ts==length slots)(Left "structural result arity")
    let slotType (Live (Bind _ t))=shape t
        slotType (Dead t)=shape t
        live (Live (Bind v t))=[(v,shape t)]
        live (Dead _)=[]
    sequence_(zipWith (expect "structural result") (map slotType slots) ts)
    pure(M.union(M.fromList(concatMap live slots))scope)
  end owner scope(BindExit slots rhs ex)=struct scope slots rhs >>= \scope'->end owner scope' ex
  end owner scope(Jump site f args)=do
    target<-atom scope f
    actual<-mapM(atom scope)args
    let tag="jump "++show(A.Site owner site)
    case target of
      Code Nothing->pure()
      Code(Just slots)->do
        unless(length slots==length actual)(Left(tag++": expected "++show(length slots)++" arguments, got "++show(length actual)))
        sequence_(zipWith (expect tag) slots actual)
      (Datum; Fields {})->Left(tag++": target is not an entry")
  end owner scope(If a y n)=dat scope a >> end owner scope y >> end owner scope n
  end owner scope(Switch a cs d)=dat scope a >> mapM_(end owner scope)cs >> end owner scope d

indexJumps :: [Function op] -> Either String ([Function op],[OpenJump])
indexJumps fs=do
  let allFacts=concatMap facts fs
      defs=M.fromList[(v,S.fromList ls) | RecordDef v ls<-allFacts]
      aliases=M.fromList[(v,a) | Alias v a<-allFacts]
      uses=[(s,f,as) | Use s f as<-allFacts]
      unique what xs=unless(length xs==S.size(S.fromList xs))(Left("duplicate CPS "++what))
      record seen(Var v)
        | M.member v defs=Just v
        | S.member v seen=Nothing
        | otherwise=M.lookup v aliases >>= record(S.insert v seen)
      record _ (Scalar {}; Global {}; Select {}; Unit; ParEntry {})=Nothing
      collect (rev,open) (site,f,args)=case f of
        ParEntry _->pure(rev,open)
        Global _->pure(rev,open)
        Select receiver l -> case record S.empty receiver of
          Nothing -> unresolved
          Just j -> do
            unless(maybe False(S.member l)(M.lookup j defs))(Left("missing CPS field "++show(j,l)))
            pure(M.insertWith(++)(j,l)[Incoming site args]rev,open)
        Var {} -> unresolved
        (Scalar {}; Unit) -> Left ("non-entry jump target at "++show site)
        where unresolved=pure(rev,OpenJump site f args:open)
  unique "function" [s | Function s _ _<-fs]
  unique "binder" [v | Bound v<-allFacts]
  unique "jump site" [s | (s,_,_)<-uses]
  let globals=M.fromList[(s,code [shape t | Bind _ t<-ps]) | Function s ps _<-fs]
  mapM_ (wellScoped globals) fs
  (rev,open)<-foldM collect(M.empty,[])uses
  let function(Function s ps b)=Function s ps(block b)
      block(Block ss ex)=Block(map stmt ss)(end ex)
      end(Jump s f as)=Jump s f as
      end(If a y n)=If a (end y) (end n)
      end(Switch a cs d)=Switch a (M.map end cs) (end d)
      end(BindExit slots rhs ex)=BindExit slots rhs (end ex)
      stmt(Define g)=Define(g { callers=M.mapWithKey(\l _->reverse(M.findWithDefault[](self g,l)rev))(fields g),
                                 fields=M.map field(fields g) })
      stmt s@(Let {}; Do {}; TupleLet {})=s
      field(Field ps b)=Field ps(block b)
  pure(map function fs,reverse open)
