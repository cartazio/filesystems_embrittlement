-- Author: Carter Schonwald. Readable program view, not an executable parser.
module CPretty (renderProgram, primitive, symbol, ty) where
import CData (fieldSpelling, fieldSteps)
import LocalANF
import IRDisplay (symbol,ty)
import CFrontend (Op(..),AccessMode(..))
import qualified Data.Map.Strict as M
import qualified Language.C as C
import Data.List (intercalate)

renderProgram :: [Function Op] -> String
renderProgram fs=unlines
  (["// Ret invokes the ambient return continuation; tail passes it onward.",
    "// Caller-header actuals are expressions in each caller's scope."]++concatMap function fs)
  where
    function(Function s ps t b)=
      ["function "++symbol s++arguments(map binder ps)++" : "++ty t++" {"]
      ++block 1 b++["}",""]

line :: Int -> String -> String
line n s=replicate(2*n)' '++s
arguments :: [String] -> String
arguments xs="("++intercalate ", " xs++")"
variable :: V -> String
variable(V n)="v"++show n
label :: Label -> String
label(Label s)=s

binder :: Binder -> String
binder(Bind v t)=variable v++":"++ty t
atom :: Atom -> String
atom(Var v)=variable v
atom(Addr s)=symbol s
atom(BitLit w n)=show n++":bits"++show w
atom(NullPtr n)="null:ptr"++show n
target :: Target -> String
target(FunctionAt a)=atom a
target(FieldAt a l)=atom a++"."++label l
app :: App -> String
app(App(SiteNo n)t as)=target t++arguments(map atom as)++" /* site "++show n++" */"
owner :: Owner -> String
owner(InFunction s)=symbol s
owner(InField v l)=variable v++"."++label l
incoming :: Incoming -> String
incoming(Incoming(Site o(SiteNo n))m as)=owner o++"#"++show n++" "++mode m++arguments(map atom as)
  where mode Returning="apply"; mode Tailing="tail"

block :: Int -> Block Op -> [String]
block n(Block ss ex)=concatMap(stmt n)ss++exit n ex
stmt :: Int -> Stmt Op -> [String]
stmt n(Let b r)=[line n("let "++binder b++" = "++rhs r++";")]
stmt n(Do r)=[line n(rhs r++";")]
stmt n(ParLet lanes)=
  [line n "par-let {"] ++ concat [ [line (n+1) "lane {"] ++ concatMap(stmt(n+2)) lane
                               ++ [line(n+1)"}"] | lane<-lanes] ++ [line n "};"]
stmt n(Define g)=
  [line n("let rec "++variable(self g)++" = {"),line(n+1)"captures {"]
  ++[line(n+2)(binder(Bind v t)++" = "++atom a++";") | (v,(t,a))<-M.toList(captures(header g))]
  ++[line(n+1)"}",line(n+1)"callers {"]
  ++[line(n+2)("."++label l++" from "++incoming i++";") | (l,is)<-M.toList(callers(header g)),i<-is]
  ++[line(n+1)"}"]
  ++concatMap field(M.toList(fields g))++[line n"};"]
  where
    field(l,Field ps t b)=
      [line(n+1)("."++label l++arguments(map binder ps)++" : "++ty t++" {")]
      ++block(n+2)b++[line(n+1)"}"]
rhs :: Rhs Op -> String
rhs(Apply a)=app a
rhs(Prim p as)=primitive p++arguments(map atom as)
primitive :: Op -> String
primitive(Uninitialized t)="uninitialized<"++ty t++">"
primitive(Automatic name t)="automatic<"++show name++","++ty t++">"
primitive(Unary op)=case op of
  C.CNegOp->"not"; C.CMinOp->"negate"; C.CCompOp->"complement"; C.CPlusOp->"identity"
  _->"unary<"++show op++">"
primitive(Binary sg op)=(if sg then "signed." else "unsigned.")++case op of
  C.CMulOp->"mul"; C.CDivOp->"div"; C.CRmdOp->"rem"; C.CAddOp->"add"; C.CSubOp->"sub"
  C.CShlOp->"shl"; C.CShrOp->"shr"; C.CLeOp->"lt"; C.CGrOp->"gt"
  C.CLeqOp->"le"; C.CGeqOp->"ge"; C.CEqOp->"eq"; C.CNeqOp->"ne"
  C.CAndOp->"and"; C.CXorOp->"xor"; C.COrOp->"or"; C.CLndOp->"logicalAnd"; C.CLorOp->"logicalOr"
primitive(Convert sg t)="convert<"++(if sg then "signed," else "unsigned,")++ty t++">"
primitive(AddressMember s)="address-of-"++primitive(Member s)
primitive(Member s)="member<"++show(fieldSpelling s)++":"++show(fieldSteps s)++">"
primitive(Load t mode)="load<"++ty t++marking mode++">"
primitive(AtomicModify t mode upd)="rmw<"++show upd++","++ty t++marking mode++">"
primitive(Store t mode)="store<"++ty t++marking mode++">"

marking :: AccessMode -> String
marking PlainAccess=""
marking VolatileAccess=",volatile"
marking AtomicAccess=",atomic(seq_cst)"
marking VolatileAtomicAccess=",volatile,atomic(seq_cst)"
exit :: Int -> Exit -> [String]
exit n(Ret a)=[line n("ret"++maybe "" ((" "++).atom)a++";")]
exit n(Tail a)=[line n("tail "++app a++";")]
exit n(If a y z)=[line n("if "++atom a++" {")]++exit(n+1)y
                 ++[line n"} else {"]++exit(n+1)z++[line n"}"]
exit n(Switch a cs def)=[line n("switch "++atom a++" {")]
  ++concat[line(n+1)("case "++show i++":"):exit(n+2)e | (i,e)<-M.toList cs]
  ++[line(n+1)"default:"]++exit(n+2)def++[line n"}"]
