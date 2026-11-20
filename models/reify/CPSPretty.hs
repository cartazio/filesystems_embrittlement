-- Author: Carter Schonwald. Hygienic document view of the jump-only program.
-- Names are cosmetic. Scope is checked on IDs before rendering; caller headers
-- use one program-wide fresh name table so cross-scope references stay clear.
module CPSPretty (pprProgram, renderProgram) where
import LocalCPS
import qualified LocalANF as A
import CPSIndex (indexJumps)
import qualified IRDisplay as P
import qualified PprNames as N
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Text.PrettyPrint as D
import Control.Monad (unless)

renderProgram :: Int -> (op -> D.Doc) -> N.Hints A.V -> [Function op] -> Either String String
renderProgram width primitive hints fs=do
  unless(width>0)(Left "pretty-printer width must be positive")
  doc<-pprProgram primitive hints fs
  pure(D.renderStyle(D.Style D.PageMode width 1.0)doc++"\n")

pprProgram :: (op -> D.Doc) -> N.Hints A.V -> [Function op] -> Either String D.Doc
pprProgram primitive hints input=do
  (fs,_)<-indexJumps input
  names<-either (Left . show) Right $ N.allocate reserved[(v,M.findWithDefault defaultName v hints) | (v,defaultName)<-concatMap binders fs]
  docs<-mapM(function primitive names)fs
  pure(D.vcat(D.text "// ANF values; CPS control. Every transfer is a jump.":docs))

-- Reserved syntax belongs to this language, not the generic name allocator.
reserved :: S.Set String
reserved=S.fromList["function","let","rec","if","else","switch","case","default",
  "jump","ret","tail","captures","callers","from","unit","null","void","entry",
  "record","methods","signed","unsigned"]

binders :: Function op -> [(A.V,String)]
binders(Function _ ps b)=parameters ps++blockBinders b where
  blockBinders(Block ss ex)=concatMap stmtBinders ss++exitBinders ex
  exitBinders(Jump {})=[]
  exitBinders(If _ y n)=exitBinders y++exitBinders n
  exitBinders(Switch _ cs d)=concatMap exitBinders(M.elems cs)++exitBinders d
  exitBinders(BindExit slots _ ex)=concatMap slotBinders slots++exitBinders ex
  stmtBinders(Let(A.Bind v t)_ _)=[(v,fallback(DataType t))]
  stmtBinders Do {}=[]
  stmtBinders(TupleLet slots _)=concatMap slotBinders slots
  stmtBinders(Define g)=(self g,"local"):
    [(v,fallback t) | (v,(t,_))<-M.toList(captures g)]++
    concat[parameters pars++blockBinders body | Field pars body<-M.elems(fields g)]
  slotBinders(Live (Bind v t))=[(v,fallback t)]
  slotBinders(Dead _)=[]
parameters :: [Binder] -> [(A.V,String)]
parameters ps=[(v,fallback t) | Bind v t<-ps]
fallback :: Type -> String
fallback Entry {}="k"
fallback Record {}="local"
fallback(DataType A.Ptr {})="address"
fallback _="value"

braced :: D.Doc -> [D.Doc] -> D.Doc
braced heading body=(heading D.<+> D.lbrace) D.$+$ D.nest 2(D.vcat body) D.$+$ D.rbrace
args :: [D.Doc] -> D.Doc
args=D.parens . D.sep . D.punctuate D.comma
label :: A.Label -> D.Doc
label(A.Label s)=D.text(if N.identifier s==s then s else "["++show s++"]")
typ :: Type -> D.Doc
typ(DataType t)=D.text(P.ty t)
typ(Entry ts)=D.text "entry" D.<> args(map typ ts)
typ(Record fs)=D.text "record" D.<> D.braces(D.sep(D.punctuate D.comma
  [label l D.<> args(map typ ts) | (l,ts)<-M.toList fs]))
variable :: N.Names A.V -> A.V -> Either String D.Doc
variable names v=D.text <$> either (Left . show) Right (N.lookupName names v)
binder :: N.Names A.V -> Binder -> Either String D.Doc
binder names(Bind v t)=(D.<> (D.colon D.<> typ t)) <$> variable names v
atom :: N.Names A.V -> Atom -> Either String D.Doc
atom names(Var v)=variable names v
atom _ (ParEntry plan)=pure(D.text("par-let "++show plan))
atom _ Unit=pure(D.text "unit")
atom _ (Global s)=pure(D.text(P.symbol s))
atom names(Select a l)=(D.<> (D.char '.' D.<> label l)) <$> atom names a
atom _ (Scalar a)=case a of
  A.BitLit w n->pure(D.text(show n++":bits"++show w))
  A.Addr s->pure(D.text(P.symbol s))
  A.NullPtr n->pure(D.text("null:ptr"++show n))
  A.Var v->Left("variable embedded as scalar: "++show v)
owner :: N.Names A.V -> A.Owner -> Either String D.Doc
owner _ (A.InFunction s)=pure(D.text(P.symbol s))
owner names(A.InField v l)=(D.<> (D.char '.' D.<> label l)) <$> variable names v
incoming :: N.Names A.V -> Incoming -> Either String D.Doc
incoming names(Incoming(A.Site o(A.SiteNo n))as)=do
  caller<-owner names o
  actuals<-mapM(atom names)as
  pure(caller D.<> D.text("#"++show n) D.<> args actuals)
function :: (op -> D.Doc) -> N.Names A.V -> Function op -> Either String D.Doc
function primitive names(Function name ps b)=do
  pars<-mapM(binder names)ps
  body<-block primitive names b
  pure(braced(D.text "function" D.<+> D.text(P.symbol name) D.<> args pars)body)
block :: (op -> D.Doc) -> N.Names A.V -> Block op -> Either String [D.Doc]
block primitive names(Block ss ex)=do
  code<-mapM(stmt primitive names)ss
  end<-exit names ex
  pure(code++[end])
stmt :: (op -> D.Doc) -> N.Names A.V -> Stmt op -> Either String D.Doc
stmt primitive names(Let(A.Bind v t)op as)=do
  b<-binder names(Bind v(DataType t)); actuals<-mapM(atom names)as
  pure(D.sep[D.text "let" D.<+> b D.<+> D.equals,
             D.nest 2(primitive op D.<> args actuals D.<> D.semi)])
stmt primitive names(Do op as)=do
  actuals<-mapM(atom names)as
  pure(primitive op D.<> args actuals D.<> D.semi)
stmt _ names(TupleLet slots rhs)=structural names slots rhs
stmt primitive names(Define g)=do
  name<-variable names(self g)
  caps<-mapM capture(M.toList(captures g))
  links<-sequence[do d<-incoming names i
                     pure(D.char '.' D.<> label l D.<+> D.text "from" D.<+> d D.<> D.semi)
                  | (l,is)<-M.toList(callers g),i<-is]
  methods<-mapM field(M.toList(fields g))
  pure(braced(D.text "let rec" D.<+> name D.<+> D.equals)
    ([braced(D.text "captures")caps,braced(D.text "callers")links]++methods) D.<> D.semi)
  where
    capture(v,(t,a))=do
      b<-binder names(Bind v t); actual<-atom names a
      pure(b D.<+> D.equals D.<+> actual D.<> D.semi)
    field(l,Field ps b)=do
      pars<-mapM(binder names)ps; body<-block primitive names b
      pure(braced(D.char '.' D.<> label l D.<> args pars)body)
structural :: N.Names A.V -> [Slot] -> Structural -> Either String D.Doc
structural names slots rhs=do
  lhs<-mapM slot slots
  r<-case rhs of
    Split a->(D.text "split" D.<+>) <$> atom names a
    Drop as->(D.text "drop" D.<+>) . args <$> mapM(atom names)as
  pure(D.text "let (#" D.<+> D.sep(D.punctuate D.comma lhs) D.<+> D.text "#) =" D.<+> r D.<> D.semi)
  where
    slot(Live b)=binder names b
    slot(Dead t)=pure(D.text "_" D.<> D.colon D.<> typ t)
exit :: N.Names A.V -> Exit -> Either String D.Doc
exit names(BindExit slots rhs ex)=do
  s<-structural names slots rhs; e<-exit names ex; pure(s D.$+$ e)
exit names(Jump(A.SiteNo site)f as)=do
  dest<-atom names f; actuals<-mapM(atom names)as
  pure(D.text "jump" D.<+> dest D.<> args actuals D.<> D.semi
       D.<+> D.text("/* site "++show site++" */"))
exit names(If a y n)=do
  test<-atom names a; yes<-exit names y; no<-exit names n
  pure((D.text "if" D.<+> test D.<+> D.lbrace)
       D.$+$ D.nest 2 yes D.$+$ D.text "} else {"
       D.$+$ D.nest 2 no D.$+$ D.rbrace)
exit names(Switch a cs d)=do
  test<-atom names a
  cases<-mapM(\(key,e)->do
    body<-exit names e
    pure(D.text("case "++show key++":") D.$+$ D.nest 2 body))(M.toList cs)
  def<-exit names d
  pure(braced(D.text "switch" D.<+> test)(cases++[D.text "default:" D.$+$ D.nest 2 def]))
