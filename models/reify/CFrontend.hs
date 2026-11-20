{-# LANGUAGE DeriveFunctor, DeriveFoldable, DeriveTraversable, OrPatterns, RankNTypes #-}
-- Author: Carter Schonwald. Resolved C -> local ANF, LP64 scalar projection.
module CFrontend (Op(..), AccessMode(..), atomicAccess, Update(..), updateOp, reify, reifyNamed, functionSignatures) where
import Control.Monad (unless, foldM)
import Control.Monad.State.Strict
import qualified Data.Map.Strict as M
import qualified Data.IntMap.Strict as IM
import qualified Data.Set as S
import Data.List (nubBy)
import Data.Foldable (toList)
import Data.Int (Int64)
import Data.Data (Data,cast,gmapQ)
import qualified Language.C as C
import qualified Language.C.Analysis as A
import qualified Language.C.Analysis.TypeUtils as TU
import Language.C.Syntax.Ops (assignBinop)
import qualified CNames as N
import qualified CData as D
import LocalANF

-- Automatic retains the source declaration and stored type. It is a request
-- for an automatic-object reference, NOT a concrete allocator/lifetime model.
-- Nested-block lifetime/re-entry information is not yet lowered here.
data Op = Uninitialized Ty | Automatic N.Name Ty | Unary C.CUnaryOp | Binary Bool C.CBinaryOp
        | Convert Bool Ty | Member D.FieldPath | AddressMember D.FieldPath | Load Ty AccessMode | Store Ty AccessMode
        | AtomicModify Ty AccessMode Update deriving Show
data Instr = Eval C.CExpr | Init N.Decl (Maybe C.CExpr) | Guard C.CExpr String
           | Jump String | Mark String | Result (Maybe C.CExpr)
type Fresh = StateT (Int64,M.Map V String) (Either String)
fresh :: Fresh V
fresh = do (i,hints)<-get
           unless (toInteger i<9223372036854775807) (lift (Left "ID supply exhausted"))
           put (i+1,hints); pure (V (fromIntegral i))
remember :: String -> Atom -> Fresh ()
remember name (Var v)=modify(\(n,hints)->(n,M.insertWith(\_ old->old)v name hints))
remember _ _=pure ()
freshNamed :: String -> Fresh V
freshNamed name=do v<-fresh; remember name(Var v); pure v
bad :: C.Pos a => a -> String -> Either String b
bad x msg = Left (show (C.posOf x)++": "++msg)
ctype :: A.Type -> Either String Ty
ctype t = case t of
  A.TypeDefType (A.TypeDefRef _ a _) _ _ -> ctype a
  A.PtrType {} -> Right (Ptr 0)
  A.DirectType A.TyVoid _ _ -> Right Void
  A.DirectType (A.TyIntegral i) _ _ -> case i of
    A.TyBool -> bits 1
    A.TyChar -> bits 8; A.TySChar -> bits 8; A.TyUChar -> bits 8
    A.TyShort -> bits 16; A.TyUShort -> bits 16
    A.TyInt -> bits 32; A.TyUInt -> bits 32
    A.TyLong -> bits 64; A.TyULong -> bits 64
    A.TyLLong -> bits 64; A.TyULLong -> bits 64
    _ -> Left ("integer outside LP64 projection: "++show i)
  -- Semantic enum definitions contain back-pointers. Never recursively show
  -- an unsupported semantic type in a diagnostic.
  _ -> Left "unsupported value type (not LP64 integer, pointer or void)"
  where bits=Right . Bits
-- Source designation, independent of an interpreter's event granularity.
data AccessMode = PlainAccess | VolatileAccess | AtomicAccess | VolatileAtomicAccess
  deriving (Eq,Ord,Show)
data Update = AddWord | SubWord | AndWord | OrWord | XorWord deriving (Eq,Ord,Show)
updateOp :: Update -> C.CBinaryOp
updateOp AddWord=C.CAddOp
updateOp SubWord=C.CSubOp
updateOp AndWord=C.CAndOp
updateOp OrWord=C.COrOp
updateOp XorWord=C.CXorOp
accessMode :: A.Type -> AccessMode
accessMode t = case (A.volatile q,A.atomic q) of
  (False,False) -> PlainAccess
  (True,False) -> VolatileAccess
  (False,True) -> AtomicAccess
  (True,True) -> VolatileAtomicAccess
  where q=TU.typeQuals t
atomicAccess :: AccessMode -> Bool
atomicAccess (AtomicAccess; VolatileAtomicAccess)=True
atomicAccess (PlainAccess; VolatileAccess)=False
signed :: A.Type -> Bool
signed = D.signedInteger
-- Expression results carry their effective interpretation, not the type of
-- the pre-promotion AST node. This annotation belongs to C lowering; the
-- underlying ANF still carries bit patterns and explicit conversion ops.
data Value = Value Ty Bool Atom
valueAtom :: Value -> Atom
valueAtom (Value _ _ a)=a
convert :: Ty -> Value -> ExprM Atom
convert dest (Value source sg a)
  | Ptr space<-dest, BitLit _ 0<-a=pure(NullPtr space)
  | dest==source=pure a
  | otherwise=emit dest(Prim(Convert sg dest)[a])
sourceValue :: N.Unit -> C.CExpr -> Atom -> ExprM Value
sourceValue u e a=do
  t<-lift(lift(N.exprType u e))
  ty<-case t of A.FunctionType {}->pure(Ptr 0); _->lift(lift(ctype t))
  pure(Value ty(signed t)a)
promote :: Value -> ExprM Value
promote v@(Value (Bits w) _ _) | w<32 = Value (Bits 32) True <$> convert (Bits 32) v
promote v=pure v
sym :: N.Name -> Either String Symbol
sym (N.Global s)=Right(External s)
sym (N.FileLocal u s)=Right(Internal(UnitId u)s)
sym n=Left("not linkable: "++show n)

-- Preserve prototype information for CPS continuation arity, including calls
-- to explicitly modeled external boundaries. Reject disagreements visible in
-- Sig instead of making input order choose a prototype. This is not full C
-- compatibility: signedness and nominal pointee types are erased by Ty.
functionSignatures :: [N.Unit] -> Either String (M.Map Symbol Sig)
functionSignatures us=do
  entries<-concat <$> mapM oneUnit us
  table<-foldM insert M.empty entries
  pure(M.map fst table)
  where
  insert table (name,signature,site)=case M.lookup name table of
    Nothing->pure(M.insert name (signature,site) table)
    Just(old,previous)
      | old==signature->pure table
      | otherwise->Left("conflicting projected prototypes for "++show name++
          "\n  "++previous++": "++show old++"\n  "++site++": "++show signature)
  oneUnit u=mapM one[d | d<-IM.elems(N.declarations u),isFunction(N.ctype d)]
  isFunction A.FunctionType {}=True
  isFunction _=False
  one d=case N.ctype d of
    A.FunctionType(A.FunType r ps False)_->do
      s<-sym(N.identity d); args<-mapM(ctype . A.declType)ps; ret<-ctype r
      pure(s,Sig args ret,N.site d)
    _->Left "unsupported function prototype in CPS signature table"

compile :: N.Unit -> Maybe (String,String) -> C.CStat -> Either String [Instr]
compile u loop s = case s of
  C.CCompound [] xs _ -> concat <$> mapM item xs
  C.CLabel n b [] _ -> (Mark(C.identToString n):) <$> go b
  C.CGoto n _ -> pure[Jump(C.identToString n)]
  C.CExpr e _ -> pure(maybe [] (pure . Eval) e)
  C.CReturn e _ -> pure[Result e]
  C.CIf e yes no _ -> do
    a<-go yes; b<-maybe(pure[])go no
    pure([Guard e alt]++a++[Jump end,Mark alt]++b++[Mark end])
  C.CWhile e b isDo _ -> do
    a<-compile u (Just(test,end)) b
    pure((if isDo then [Jump start] else [])++[Mark test,Guard e end,Mark start]++a++[Jump test,Mark end])
  C.CFor ini cond inc b _ -> do
    i<-either(pure . maybe [] (pure . Eval)) decl ini
    a<-compile u (Just(start,end)) b
    pure(i++[Mark test]++maybe [] (\e->[Guard e end])cond++a++[Mark start]
         ++maybe [] (pure . Eval)inc++[Jump test,Mark end])
  C.CBreak _ | Just(_,k)<-loop -> pure[Jump k]
  C.CCont _ | Just(k,_)<-loop -> pure[Jump k]
  _ -> bad s "statement outside supported subset"
  where
    go=compile u loop
    tag=show(C.nodeInfo s)
    alt="$else"++tag; end="$end"++tag; test="$test"++tag; start="$body"++tag
    item(C.CBlockStmt a)=go a
    item(C.CBlockDecl d)=decl d
    item _=bad s "nested function"
    decl(C.CDecl _ ds _)=mapM one ds
    decl d=bad d "unsupported declaration"
    one(Just(C.CDeclr(Just i)_ _ _ _),init',Nothing)=do
      d<-N.declared u i
      unless (case N.storage d of A.Auto _->True; _->False) (bad i "nonautomatic local")
      e<-case init' of
        Nothing->pure Nothing
        Just(C.CInitExpr x _)->pure(Just x)
        _->bad i "aggregate initializer"
      pure(Init d e)
    one _=bad s "unnamed/bitfield declaration"

-- Partition at transfer targets and after transfers. An instruction remains ordinary
-- straight-line code until control actually chooses another entry point.
-- Keep only blocks reachable from the function entry; source name resolution
-- has already happened, independently of this control-flow partition.
basicBlocks :: [Instr] -> Either String (M.Map String Int,[(Int,[(Int,Instr)])])
basicBlocks instructions=do
  let (code,labelList)=number 0(instructions++[Result Nothing])
      labels=M.fromList labelList
      destination s=maybe(Left("unknown label "++s))Right(M.lookup s labels)
  targets<-mapM destination([s | (_,Jump s)<-code]++[s | (_,Guard _ s)<-code])
  let leaders=S.fromList(0:targets++[n+1 | (n,i)<-code,transfer i])
      chunks []=[]
      chunks (x:xs)=let (body,rest)=span(\(n,_)->not(S.member n leaders))xs
                    in (fst x,x:body):chunks rest
      blocks=IM.fromList(chunks code)
      successors block=case last block of
        (_,Result _)->pure []
        (_,Jump s)->(:[]) <$> destination s
        (pc,Guard _ s)->do target<-destination s; pure[pc+1,target]
        (pc,_)->pure[pc+1]
      visit seen []=pure seen
      visit seen (pc:rest)
        | S.member pc seen=visit seen rest
        | otherwise=do
            block<-maybe(Left("missing basic block "++show pc))Right(IM.lookup pc blocks)
            next<-successors block
            visit(S.insert pc seen)(next++rest)
  reached<-visit S.empty[0]
  pure(labels,[(pc,body) | (pc,body)<-IM.toList blocks,S.member pc reached])
  where
    -- Adjacent labels name the same entry. Labels without any incoming
    -- transfer do not split otherwise straight-line code.
    number _ []=([],[])
    number pc(Mark s:rest)=let (code,labels)=number pc rest in (code,(s,pc):labels)
    number pc(i:rest)=let (code,labels)=number(pc+1)rest in ((pc,i):code,labels)
    transfer Guard {}=True
    transfer Jump {}=True
    transfer Result {}=True
    transfer _=False

-- Representation is retained at the binding; captures never rediscover it by
-- scanning all source declarations. Cell identity is an IR value, not spelling.
data Representation = ByValue Ty | ByCell Ty
data LocalBinding = LocalBinding
  { representation :: Representation, bindingAtom :: Atom, bindingHint :: String }
type Env = M.Map N.Name LocalBinding
bindingType :: LocalBinding -> Ty
bindingType b=case representation b of ByValue t->t; ByCell _->Ptr 0
type ExprM = StateT ([Stmt Op],Env,Int) Fresh
localBinding :: N.Name -> ExprM LocalBinding
localBinding n=do
  (_,env,_)<-get
  maybe(lift(lift(Left("unbound local "++show n))))pure(M.lookup n env)
emit :: Ty -> Rhs Op -> ExprM Atom
emit ty rhs = do
  v<-lift fresh; modify(\(ss,e,n)->(ss++[Let(Bind v ty)rhs],e,n)); pure(Var v)
eff :: Rhs Op -> ExprM ()
eff rhs=modify(\(ss,e,n)->(ss++[Do rhs],e,n))
resolve :: N.Unit -> C.Ident -> ExprM N.Decl
resolve u=lift . lift . N.resolve u
tyOf :: N.Unit -> C.CExpr -> ExprM Ty
tyOf u e=lift(lift(N.exprType u e >>= ctype))
load :: N.Unit -> C.CExpr -> Atom -> ExprM Atom
load u e p=do
  t<-lift(lift(N.exprType u e)); ty<-lift(lift(ctype t))
  emit ty (Prim(Load ty (accessMode t))[p])
address :: N.Unit -> C.CExpr -> ExprM Atom
address = project False
project :: Bool -> N.Unit -> C.CExpr -> ExprM Atom
project asPointer u e=case e of
  C.CUnary C.CIndOp p _ -> expr u p
  C.CMember base member arrow _ -> do
    baseTy<-lift(lift(N.exprType u base))
    unless(not(isUnion baseTy))(lift(lift(bad e "union storage view not implemented")))
    p<-if arrow then expr u base else address u base
    field<-lift(lift(D.resolveField u baseTy arrow member))
    case (asPointer,D.bitWidthExpression field) of
      (True,Just _) -> lift(lift(bad e "address of bit-field"))
      _ -> emit(Ptr 0)(Prim((if asPointer then AddressMember else Member) field)[p])
  C.CVar i _ -> do
    d<-resolve u i
    case N.identity d of
      n@N.Lexical {} -> do
        b<-localBinding n
        case representation b of
          ByCell _->pure(bindingAtom b)
          ByValue _->lift(lift(bad e "addressable binding was not classified as a cell"))
      n -> Addr <$> lift(lift(sym n))
  _ -> lift(lift(bad e "unsupported lvalue address"))
  where
    isUnion(A.TypeDefType(A.TypeDefRef _ t _) _ _)=isUnion t
    isUnion(A.PtrType t _ _)=isUnion t
    isUnion(A.DirectType(A.TyComp(A.CompTypeRef _ A.UnionTag _))_ _)=True
    isUnion _=False

-- This subset may evaluate only pure scalar operands eagerly. Reads through
-- pointers, including volatile reads, do not qualify.
pureScalar :: N.Unit -> C.CExpr -> ExprM Bool
pureScalar u e=case scalarVariables e of
  Nothing->pure False
  Just names->and <$> mapM valueOnly names
  where
    valueOnly ident=do
      d<-resolve u ident
      case N.identity d of
        n@N.Lexical {}->do
          b<-localBinding n
          pure(case representation b of ByValue _->True; ByCell _->False)
        _->pure False

-- Separate scalar syntax from whether its bindings read memory. An address
-- of a variable denotes identity without reading that variable's contents.
scalarVariables :: C.CExpr -> Maybe [C.Ident]
scalarVariables x=case x of
  C.CVar ident _->Just[ident]
  C.CConst {}->Just[]
  C.CUnary C.CAdrOp C.CVar{} _->Just[]
  C.CUnary op a _ | elem op [C.CNegOp,C.CMinOp,C.CCompOp,C.CPlusOp]->scalarVariables a
  C.CBinary _ a b _ -> (++) <$> scalarVariables a <*> scalarVariables b
  C.CCast _ a _ -> scalarVariables a
  _->Nothing
closedScalar :: C.CExpr -> Bool
closedScalar=maybe False null . scalarVariables

-- Compile unordered operands in the enclosing scope, not in the scope left by
-- the previous operand. Static fresh IDs/sites are shared; evaluation is not.
-- The result list is positional independently of which lane executes first.
-- Local SSA writes need a value packet, and unsequenced writes need a conflict
-- semantics. Neither is supplied by treating source writes as nondeterminism.
data Pair a = Pair a a deriving (Functor,Foldable,Traversable)

unordered :: Traversable t => N.Unit -> t (C.CExpr, ExprM a) -> ExprM (t a)
unordered u operands = inLanes u (map fst (toList operands)) (\lane->traverse (lane . snd) operands)

-- The applicative assembles positional results. In particular, an assignment's
-- destination (Place) and its operand (Value) need not pretend to be one type.
inLanes :: N.Unit -> [C.CExpr] ->
  (forall f. Applicative f => (forall v. ExprM v -> f v) -> f a) -> ExprM a
inLanes u operands assemble = do
  relevant<-mapM significant operands
  if length(filter id relevant)<2 then assemble id else do
    unless(not(any writes operands))
      (lift(lift(Left "unordered operand writes need conflict and local-binding semantics")))
    unless(not(any guarded operands))
      (lift(lift(Left "unordered conditional operands need resumable branch semantics")))
    (before,env,site)<-get
    let lane build=do
          (rev,k)<-get
          (v,(code,_,next))<-lift(lift(runStateT build ([],env,k)))
          put(code:rev,next)
          pure v
    (vs,(rev,next))<-runStateT (assemble lane) ([],site)
    let lanes=reverse rev
    -- Independent address formation/conversions of captured values need no
    -- choice in this LP64 projection. Never classify a load or call as pure.
    let pureStep (Let _ (Prim op _))=case op of
          (Member {}; AddressMember {}; Convert {}) -> True
          (Uninitialized {}; Automatic {}; Unary {}; Binary {}; Load {}; Store {}; AtomicModify {}) -> False
        pureStep (Let _ (Apply _))=False
        pureStep (Do {}; Define {}; ParLet {})=False
        code=if all (all pureStep) lanes then concat lanes else parLet lanes
    put(before++code,env,next)
    pure vs
  where
    significant x | closedScalar x=pure False
    significant (C.CVar i _)=do
      d<-resolve u i
      pure(case N.ctype d of A.FunctionType {}->False; _->True)
    significant _=pure True
    writes :: Data a => a -> Bool
    writes x=case (cast x :: Maybe C.CExpr) of
      Just C.CAssign {}->True
      Just(C.CUnary op _ _) | elem op [C.CPreIncOp,C.CPreDecOp,C.CPostIncOp,C.CPostDecOp]->True
      _->or(gmapQ writes x)
    guarded :: Data a => a -> Bool
    guarded x=case (cast x :: Maybe C.CExpr) of
      Just C.CCond {}->True
      Just(C.CBinary op _ _ _) | elem op [C.CLndOp,C.CLorOp]->True
      _->or(gmapQ guarded x)

isCall :: C.CExpr -> Bool
isCall C.CCall {} = True
isCall exprNode = case exprNode of
  (C.CComma {}; C.CAssign {}; C.CCond {}; C.CBinary {}; C.CCast {}; C.CUnary {};
   C.CSizeofExpr {}; C.CSizeofType {}; C.CAlignofExpr {}; C.CAlignofType {};
   C.CComplexReal {}; C.CComplexImag {}; C.CIndex {}; C.CMember {}; C.CVar {};
   C.CConst {}; C.CCompoundLit {}; C.CGenericSelection {}; C.CStatExpr {};
   C.CLabAddrExpr {}; C.CBuiltinExpr {}) -> False
   -- The C.CCall case is handled by the preceding equation.

containsCall :: Data x => x -> Bool
containsCall node=case (cast node :: Maybe C.CExpr) of
  Just e | isCall e -> True
  Just _ -> descend
  Nothing -> descend
  where descend=or (gmapQ containsCall node)

expr :: N.Unit -> C.CExpr -> ExprM Atom
expr u e=valueAtom <$> expression u e

-- An assignment destination is evaluated once. In particular, a compound
-- assignment must not recompute an effectful pointer between load and store.
data Place = Local N.Name A.Type | Memory Atom A.Type
place :: N.Unit -> C.CExpr -> ExprM Place
place u e=case e of
  C.CVar i _->do
    d<-resolve u i
    case N.identity d of
      n@N.Lexical {}->pure(Local n(N.ctype d))
      _->memory
  _->memory
  where memory=do p<-address u e; t<-lift(lift(N.exprType u e)); pure(Memory p t)
readPlace :: Place -> ExprM Value
readPlace p=case p of
  Local n t->do
    b<-localBinding n
    ty<-lift(lift(ctype t))
    a<-case representation b of
      ByValue _->pure(bindingAtom b)
      ByCell _->emit ty(Prim(Load ty(accessMode t))[bindingAtom b])
    pure(Value ty(signed t)a)
  Memory ptr t->do
    ty<-lift(lift(ctype t))
    Value ty(signed t) <$> emit ty(Prim(Load ty(accessMode t))[ptr])
writePlace :: Place -> Value -> ExprM Value
writePlace p value=do
  let t=case p of Local _ typ->typ; Memory _ typ->typ
  ty<-lift(lift(ctype t)); v<-convert ty value
  result<-case p of
    Local n _->do
      -- Prefer the source spelling for a newly computed SSA value, without
      -- renaming an existing binder merely because another local aliases it.
      b<-localBinding n
      case representation b of
        ByCell _->eff(Prim(Store ty(accessMode t))[bindingAtom b,v])
        ByValue _->do
          lift(remember(bindingHint b)v)
          modify(\(ss,env',k)->(ss,M.insert n (b {bindingAtom=v}) env',k))
      pure v
    Memory ptr _->emit ty(Prim(Store ty(accessMode t))[ptr,v])
  pure(Value ty(signed t)result)

expression :: N.Unit -> C.CExpr -> ExprM Value
expression u e=case e of
  C.CBinary op left right _ | elem op [C.CLndOp,C.CLorOp] ->
    Value (Bits 32) True <$> shortCircuit u op left right
  C.CCond condition (Just yes) no _ -> do
    unless(null(assigned yes) && null(assigned no))
      (lift(lift(bad e "conditional local assignment needs a return packet")))
    guard<-expression u condition
    conditionalValue guard (expression u yes) (expression u no)
  C.CAssign C.CAssignOp dst src _ | (C.CUnary C.CIndOp _ _; C.CMember {}) <- dst -> do
    t<-lift(lift(N.exprType u dst))
    ty<-lift(lift(ctype t))
    Pair ptr v<-unordered u (Pair (dst,address u dst) (src,expression u src >>= convert ty))
    writePlace (Memory ptr t) (Value ty (signed t) v)
  C.CAssign op dst src _ | op/=C.CAssignOp -> do
    t<-lift(lift(N.exprType u dst))
    let mode=accessMode t
    if atomicAccess mode then do
      ty<-lift(lift(ctype t))
      unless (not (signed t) && ty `elem` [Bits 32,Bits 64])
        (lift(lift(bad e "atomic compound assignment outside unsigned word domain")))
      upd<-maybe (lift(lift(bad e "unsupported atomic compound operation"))) pure
        (lookup (assignBinop op) [(updateOp u',u') | u'<-[AddWord,SubWord,AndWord,OrWord,XorWord]])
      let operand=do
            v@(Value rt _ _)<-expression u src
            let width (Bits w)=Just w
                width (Void; Ptr {}; Methods {})=Nothing
            unless (((<=) <$> width rt <*> width ty) == Just True)
              (lift(lift(bad src "atomic compound operand outside word conversion domain")))
            convert ty v
      Pair ptr arg<-unordered u (Pair (dst,address u dst) (src,operand))
      Value ty False <$> emit ty (Prim(AtomicModify ty mode upd)[ptr,arg])
    else do
      ((p,a),b)<-if not (containsCall src) then
        inLanes u [dst,src] (\lane->(,) <$> lane (do p<-place u dst; a<-readPlace p; pure(p,a))
                                         <*> lane (expression u src))
        else do
          -- Do not split the compound update around a sibling call body.
          -- We have not modeled partially evaluated RHSs with observable
          -- operations following such a call.
          unless (isCall src) (lift(lift(bad src "compound RHS with an embedded call needs sequencing constraints")))
          (p,b)<-inLanes u [dst,src] (\lane->(,) <$> lane (place u dst) <*> lane (expression u src))
          a<-readPlace p
          pure ((p,a),b)
      v<-binary e (assignBinop op) a b
      writePlace p v
  C.CAssign C.CAssignOp dst src _ -> do
    rhs<-expression u src; p<-place u dst; writePlace p rhs
  C.CVar i _ -> do
    d<-resolve u i
    a<-case N.identity d of
      n@N.Lexical {} -> do
        valueAtom <$> readPlace(Local n(N.ctype d))
      n -> do
        p<-Addr <$> lift(lift(sym n))
        case N.ctype d of A.FunctionType {}->pure p; _->load u e p
    sourceValue u e a
  C.CConst(C.CIntConst n _) -> do
    t<-tyOf u e
    case t of
      Bits w->sourceValue u e(BitLit w(C.getCInteger n))
      _->lift(lift(bad e "literal type"))
  C.CUnary C.CAdrOp x _ -> project True u x >>= sourceValue u e
  C.CUnary C.CIndOp p _ -> expr u p >>= load u e >>= sourceValue u e
  C.CMember {} -> address u e >>= load u e >>= sourceValue u e
  C.CCast _ x _ -> do
    a<-expression u x; t<-tyOf u e
    if t==Void then pure(Value Void False(BitLit 1 0))
    else convert t a >>= sourceValue u e
  C.CUnary op x _ | elem op [C.CNegOp,C.CMinOp,C.CCompOp,C.CPlusOp] -> do
    v@(Value t sg _)<-expression u x >>= promote
    case t of
      Bits _->pure ()
      Ptr _ | op==C.CNegOp->pure ()
      _->lift(lift(bad e "noninteger unary operation"))
    let (out,outSigned)=if op==C.CNegOp then (Bits 32,True) else (t,sg)
    result<-emit out(Prim(Unary op)[valueAtom v])
    -- Use the promoted result's interpretation, including through outer
    -- unary operators, arithmetic, assignments, arguments and returns.
    pure(Value out outSigned result)
  C.CBinary op x y _ -> do
    let readOperand a=case a of
          C.CVar {} -> pure True -- one scalar read; not necessarily memory-free
          C.CUnary C.CIndOp b _ -> pureScalar u b
          C.CMember b _ _ _ -> pureScalar u b
          _ -> pureScalar u a
    px<-pureScalar u x; py<-pureScalar u y
    rx<-readOperand x; ry<-readOperand y
    values<-if closedScalar x || closedScalar y || (px && ry) || (rx && py)
      then Pair <$> expression u x <*> expression u y
      else unordered u (Pair (x,expression u x) (y,expression u y))
    case values of Pair a b->binary e op a b
  C.CCall fn xs _ -> do
    ft<-lift(lift(N.exprType u fn))
    parms<-case ft of
      A.FunctionType(A.FunType _ ps False)_->pure ps
      A.PtrType(A.FunctionType(A.FunType _ ps False)_)_ _->pure ps
      _->lift(lift(bad e "call without supported prototype"))
    unless(length parms==length xs)(lift(lift(bad e "argument arity mismatch")))
    actuals<-unordered u ((fn,expr u fn):
      [(x,do a<-expression u x; t<-lift(lift(ctype(A.declType p))); convert t a)
      | (p,x)<-zip parms xs])
    (f,args)<-case actuals of
      entry:values->pure(entry,values)
      []->lift(lift(bad e "missing call designator"))
    (_,_,k)<-get; modify(\(ss,env,n)->(ss,env,n+1))
    let rhs=Apply(App(SiteNo(fromIntegral k))(FunctionAt f)args)
    t<-tyOf u e
    if t==Void then eff rhs >> pure(Value Void False(BitLit 1 0))
    else emit t rhs >>= sourceValue u e
  _->lift(lift(bad e "expression outside supported subset"))
-- LP64 integer promotions / usual arithmetic conversions. Equal-width ranks
-- have the same bit representation here; the signedness rules are preserved.
-- Shared by arithmetic and conditional selection after integer promotion.
commonIntegers :: Value -> Value -> Maybe (Ty,Bool)
commonIntegers (Value (Bits wx) sx _) (Value (Bits wy) sy _) = Just
  (Bits(max wx wy),if wx>wy then sx else if wy>wx then sy else sx && sy)
commonIntegers _ _=Nothing

binary :: C.CExpr -> C.CBinaryOp -> Value -> Value -> ExprM Value
binary _ op (Value (Ptr a) _ x) (Value (Ptr b) _ y)
  | a==b && elem op [C.CEqOp,C.CNeqOp] =
      Value (Bits 32) True <$> emit (Bits 32)(Prim(Binary False op)[x,y])
binary source op a b=do
  x@(Value tx sx _)<-promote a; y@(Value ty _ _)<-promote b
  (common,sgn)<-maybe (lift(lift(bad source "noninteger binary operation"))) pure (commonIntegers x y)
  -- C shifts promote operands individually; they do not use the usual
  -- arithmetic conversions. The evaluator aligns the count's SMT width.
  let shift=elem op [C.CShlOp,C.CShrOp]
      operandTy=if shift then tx else common
      operandSigned=if shift then sx else sgn
      comparison=elem op [C.CEqOp,C.CNeqOp,C.CLeOp,C.CGrOp,C.CLeqOp,C.CGeqOp]
      out=if comparison then Bits 32 else operandTy
      outSigned=if comparison then True else operandSigned
  x'<-convert operandTy x
  y'<-convert (if shift then ty else common) y
  v<-emit out(Prim(Binary operandSigned op)[x',y'])
  pure(Value out outSigned v)

reify :: [N.Unit] -> Either String [Function Op]
reify us=fst <$> reifyNamed us

-- Cosmetic hints are returned separately; changing them cannot change the IR.
reifyNamed :: [N.Unit] -> Either String ([Function Op],M.Map V String)
reifyNamed us=do
  (fs,(_,hints))<-runStateT(concat <$> mapM unit us)(0,M.empty)
  pure(fs,hints)
  where
  unit u=mapM(function u)[d | A.DeclEvent(A.FunctionDef d)<-N.events u]
  function u (A.FunDef vd body _)=do
    (ret,ps)<-lift $ case A.declType vd of
      A.FunctionType(A.FunType r pars False)_ -> (,) <$> ctype r <*> pure pars
      _->Left "unsupported function type"
    symbol<-lift(sym(case A.declLinkage vd of
      A.ExternalLinkage->N.Global(C.identToString(A.declIdent vd))
      _->N.FileLocal(N.sourceUnit u)(C.identToString(A.declIdent vd))))
    ins<-lift(compile u Nothing body)
    pds<-lift(mapM(N.declared u . A.declIdent)ps)
    -- Written parameters are entry locals, seeded from the incoming arguments.
    -- Resolve assignments by declaration identity: a shadowing block local
    -- must not turn an unrelated parameter into a changing field argument.
    written<-lift(mapM(fmap N.identity . N.resolve u)(assigned body))
    addressedNames<-lift(mapM(fmap N.identity . N.resolve u)(addressed body))
    let cell d=elem(N.identity d)addressedNames || accessMode(N.ctype d)/=PlainAccess
        changes d=elem(N.identity d)written || cell d
        locals=nubBy(\a b->N.identity a==N.identity b)
          (filter changes pds++[x | Init x _<-ins])
    unless (not (any (atomicAccess . accessMode . N.ctype) locals))
      (lift (Left "automatic atomic object initialization/lifetime not modeled"))
    valueTypes<-lift(mapM(ctype . N.ctype)locals)
    let reps=zipWith(\d t->if cell d then ByCell t else ByValue t)locals valueTypes
        tys=zipWith(\d t->if cell d then Ptr 0 else t)locals valueTypes
    ptys<-lift(mapM(ctype . N.ctype)pds)
    outer<-mapM(freshNamed . N.spelling)pds
    let parameterValues=M.fromList(zip(map N.identity pds)outer)
        retained=[(d,t,x) | (d,t,x)<-zip3 pds ptys outer,not(changes d)]
    initial<-mapM(\(d,t)->
      if cell d then do
        v<-freshNamed(N.spelling d++"_cell")
        let declaration=Let(Bind v(Ptr 0))(Prim(Automatic(N.identity d)t)[])
            initialize=case M.lookup(N.identity d)parameterValues of
              Just x->[Do(Prim(Store t(accessMode(N.ctype d)))[Var v,Var x])]
              Nothing->[]
        pure(declaration:initialize,Var v)
      else case M.lookup(N.identity d)parameterValues of
        Just v->pure([],Var v)
        Nothing->do
          v<-freshNamed(N.spelling d)
          pure([Let(Bind v t)(Prim(Uninitialized t)[])],Var v)) (zip locals valueTypes)
    capIds<-mapM(\(d,_,_)->freshNamed(N.spelling d))retained
    j<-freshNamed "local"
    (labs,blocks)<-lift(basicBlocks ins)
    let label :: Int -> Label
        label n=Label("b"++show n)
        capEnv=M.fromList[(N.identity d,LocalBinding(ByValue t)(Var v)(N.spelling d)) | (v,(d,t,_))<-zip capIds retained]
        capture=M.fromList[(v,(t,Var x)) | (v,(_,t,x))<-zip capIds retained]
        startup=concatMap fst initial
        target s=maybe(Left("unknown label "++s))Right(M.lookup s labs)
    fs<-mapM(\(entryPC,instructions)->do
      vars<-mapM(freshNamed . N.spelling)locals
      let env=M.union capEnv(M.fromList
            [(N.identity d,LocalBinding rep(Var v)(N.spelling d)) | (d,rep,v)<-zip3 locals reps vars])
          tailTo dst=do
            (_,es,k)<-get
            let args=[bindingAtom(es M.! N.identity l) | l<-locals]
            modify(\(ss,e,n)->(ss,e,n+1))
            pure(Tail(App(SiteNo(fromIntegral k))(FieldAt(Var j)(label dst))args))
          go []=lift(lift(Left "empty basic block"))
          go ((pc,instr):rest)=case instr of
            Mark _->continue
            Jump s->lift(lift(target s)) >>= tailTo
            Guard e s->do
              a<-expr u e; yes<-tailTo(pc+1); dst<-lift(lift(target s)); no<-tailTo dst
              pure(If a yes no)
            Eval e->expr u e >> continue
            Init l val->do
              t<-lift(lift(ctype(N.ctype l)))
              v<-maybe(emit t(Prim(Uninitialized t)[]))(\e->expression u e >>= convert t)val
              lift(remember(N.spelling l)v)
              _<-writePlace(Local(N.identity l)(N.ctype l))(Value t(signed(N.ctype l))v)
              continue
            Result val->do
              result<-mapM(\e->expression u e >>= convert ret)val
              pure(Ret result)
            where continue=if null rest then tailTo(pc+1) else go rest
      (ex,(ss,_,_))<-runStateT (go instructions) ([],env,0)
      pure(label entryPC,Field(zipWith Bind vars tys)ret(Block ss ex)))blocks
    let g=Group j (Header capture M.empty)(M.fromList fs)
        entry=Tail(App(SiteNo 0)(FieldAt(Var j)(label 0))(map snd initial))
    pure(Function symbol(zipWith Bind outer ptys)ret(Block(startup++[Define g])entry))

assigned :: Data a => a -> [C.Ident]
assigned x = own ++ concat(gmapQ assigned x) where
  own=case (cast x :: Maybe C.CExpr) of
    Just(C.CAssign _ (C.CVar i _) _ _)->[i]
    Just(C.CUnary op (C.CVar i _) _) | elem op [C.CPreIncOp,C.CPreDecOp,C.CPostIncOp,C.CPostDecOp]->[i]
    _->[]

addressed :: Data a => a -> [C.Ident]
addressed x=own++concat(gmapQ addressed x) where
  own=case (cast x :: Maybe C.CExpr) of
    Just(C.CUnary C.CAdrOp (C.CVar ident _) _)->[ident]
    _->[]

shortCircuit :: N.Unit -> C.CBinaryOp -> C.CExpr -> C.CExpr -> ExprM Atom
shortCircuit u op left right = do
  -- Local writes in a conditional operand need return packets for the
  -- changed locals. Do not silently lose them.
  unless(null(assigned right))(lift(lift(bad right "conditional local assignment needs a return packet")))
  guard<-expression u left
  let rhs=do
        x<-expr u right
        n<-emit(Bits 32)(Prim(Unary C.CNegOp)[x])
        Value (Bits 32) True <$> emit(Bits 32)(Prim(Unary C.CNegOp)[n])
      literal n=pure(Value (Bits 32) True(BitLit 32 n))
  valueAtom <$> if op==C.CLndOp
    then conditionalValue guard rhs (literal 0)
    else conditionalValue guard (literal 1) rhs

-- Both conditional expressions and short-circuiting use the same local record:
-- entry chooses exactly one field, and that field returns the selected value.
-- Memory effects remain in the selected branch. Local assignments need an
-- explicit return packet and are rejected by the callers until supplied.
conditionalValue :: Value -> ExprM Value -> ExprM Value -> ExprM Value
conditionalValue (Value guardTy _ guardAtom) yes no = do
  (ss,env,siteNo)<-get
  captured<-mapM capture(M.toList env)
  cond<-lift(freshNamed "condition"); j<-lift(freshNamed "local")
  let capMap=M.fromList((cond,(guardTy,guardAtom)):[(v,(bindingType b,bindingAtom b)) | (_,v,b)<-captured])
      inner=M.fromList[(n,b {bindingAtom=Var v}) | (n,v,b)<-captured]
  -- Build both branches, but execute neither here. Their effective result
  -- interpretations determine conversions appended inside each branch.
  (yv,ys)<-lift(runStateT (yes >>= promote)([],inner,0))
  (nv,ns)<-lift(runStateT (no >>= promote)([],inner,0))
  (resultTy,resultSigned)<-case (yv,nv) of
    (Value (Ptr p) _ _,Value (Ptr q) _ _) | p==q->pure(Ptr p,False)
    _->maybe (lift(lift(Left "conditional operands outside scalar projection"))) pure (commonIntegers yv nv)
  let finish v branchState=do
        (a,(code,_,_))<-lift(runStateT (convert resultTy v)branchState)
        pure(Field[]resultTy(Block code(Ret(Just a))))
  yesField<-finish yv ys
  noField<-finish nv ns
  let enter n l=Tail(App(SiteNo n)(FieldAt(Var j)(Label l))[])
      branch=If(Var cond)(enter 0 "yes")(enter 1 "no")
      fs=M.fromList[(Label "entry",Field[]resultTy(Block[]branch)),
                    (Label "yes",yesField),(Label "no",noField)]
      g=Group j(Header capMap M.empty)fs
  put(ss++[Define g],env,siteNo+1)
  Value resultTy resultSigned <$> emit resultTy(Apply(App(SiteNo(fromIntegral siteNo))(FieldAt(Var j)(Label "entry"))[]))
  where
    capture(n,b)=do
      v<-lift(freshNamed(bindingHint b))
      pure(n,v,b)
