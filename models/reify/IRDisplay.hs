-- Author: Carter Schonwald. Primitive-independent IR spelling.
module IRDisplay (symbol,ty) where
import LocalANF
import qualified Data.Map.Strict as M
import Data.List (intercalate)
arguments :: [String] -> String
arguments xs="("++intercalate ", " xs++")"
label :: Label -> String
label(Label s)=s
symbol :: Symbol -> String
symbol(External s)="@"++show s
symbol(Internal(UnitId u)s)="@"++show u++"::"++show s
ty :: Ty -> String
ty Void="void"
ty(Bits w)="bits"++show w
ty(Ptr n)="ptr"++show n
ty(Methods fs)="methods{"++intercalate ", " [label l++":"++sig s | (l,s)<-M.toList fs]++"}"
  where sig(Sig ps r)=arguments(map ty ps)++" -> "++ty r
