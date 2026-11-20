-- Author: Carter Schonwald.
-- A selected region abstraction: automatic _Bool objects, exact scalar
-- constants, and unknown external data. Not a general C heap or ABI model.
module CBooleanCells
  ( Value(..), Store, empty, literal, coerce, truth, operation, opaque ) where
import qualified CPSMachine as K
import qualified LocalANF as A
import CFrontend (Op(..))
import qualified CFlow as C
import qualified Language.C as L
import qualified Data.Map.Strict as M
import Numeric.Natural (Natural)

-- A tag records provenance, not equality of dynamic results from that site.
data Value tag = Unknown | Word Natural Integer | Ref K.Point
               | Nonzero Natural tag deriving (Eq,Ord,Show)
data Multiplicity = One | Many deriving (Eq,Ord,Show)
data Cell = Cell Multiplicity (Maybe Bool) Bool deriving (Eq,Ord,Show)
newtype Store = Regions (M.Map K.Point Cell) deriving (Eq,Ord,Show)
empty :: Store
empty = Regions M.empty

-- Unknown outside values cannot name a fresh local region until it escapes.
-- Once escaped, that region may be reached through forgotten external data.
-- No concurrency/environment mutation occurs except at opaque call boundaries.
literal :: K.Literal -> Value tag
literal (K.IntegerLiteral width number) = word width number
literal _ = Unknown

word :: Natural -> Integer -> Value tag
word width number = Word width (number `mod` (2^width))

truth :: Value tag -> Maybe Bool
truth (Word _ number) = Just (number/=0)
truth (Ref _) = Just True
truth Nonzero {} = Just True
truth Unknown = Nothing

coerce :: A.Ty -> Value tag -> Either String (Value tag)
coerce (A.Ptr _) v@Ref {} = Right v
coerce (A.Bits 1) (Ref _) = Right (Word 1 1)
coerce ty (Ref site) = Left ("tracked reference conversion needs a domain rule: "++show(ty,site))
coerce ty (Word width number) = abstract <$> C.conv False ty (C.value width number)
coerce (A.Bits 1) Nonzero {} = Right (Word 1 1)
coerce (A.Bits width) (Nonzero old tag)
  | width>=old = Right (Nonzero width tag)
  | otherwise = Right Unknown
coerce A.Void Nonzero {} = Right Unknown
coerce _ Nonzero {} = Left "nonzero integer converted outside the selected scalar domain"
coerce _ Unknown = Right Unknown

abstract :: C.Val -> Value tag
abstract (C.B width _ (Just number)) = word width number
abstract _ = Unknown

join :: Eq a => Maybe a -> Maybe a -> Maybe a
join a b | a==b = a
         | otherwise = Nothing

-- Losing a reference's representation must not silently restore nonescape.
escape :: Value tag -> Store -> Store
escape (Ref site) (Regions cells) = Regions (M.adjust escaped site cells) where
  escaped (Cell count value _) = Cell count value True
escape _ store = store

havoc :: Store -> Store
havoc (Regions cells) = Regions (M.map forget cells) where
  forget (Cell count _ True) = Cell count Nothing True
  forget cell = cell

opaque :: [Value tag] -> Store -> Store
opaque values store = havoc (foldr escape store values)

operation :: K.Point -> Op -> [Value tag] -> Store -> Either String (Value tag,Store)
operation point op values store@(Regions cells) = case (op,values) of
  (Automatic _ (A.Bits 1),[]) ->
    -- Every allocation denotes a fresh concrete object. Reusing this abstract
    -- site summarizes several objects and disables subsequent strong updates.
    let fresh = Cell One Nothing False
        repeated _ (Cell _ _ escaped) = Cell Many Nothing escaped
    in Right (Ref point,Regions (M.insertWith repeated point fresh cells))
  (Automatic _ _,[]) -> Right (Unknown,store)
  (Uninitialized _,[]) -> Right (Unknown,store)
  (Load (A.Bits 1) _,[Ref site]) -> do
    Cell _ value _ <- get site
    Right (maybe Unknown (\b->Word 1 (if b then 1 else 0)) value,store)
  (AtomicModify {},_) -> Left "atomic modification not modeled by boolean-region domain"
  (Store (A.Bits 1) _,[Ref site,value]) -> do
    Cell count previous escaped <- get site
    let current = truth value
        updated = case count of One->current; Many->join previous current
    Right (maybe Unknown (\b->Word 1 (if b then 1 else 0)) current,
           Regions (M.insert site (Cell count updated escaped) cells))
  (Load _ _,[Ref _]) -> Left "non-boolean access to tracked boolean region"
  (Store _ _,Ref _ : _) -> Left "non-boolean store to tracked boolean region"
  (Load _ _,_) -> Right (Unknown,store)
  (Store _ _,[_,value]) -> Right (value,havoc (escape value store))
  (Convert _ ty,[reference@Ref {}]) -> do
    value <- coerce ty reference
    Right (value,store)
  (Convert _ ty,[nonzero@Nonzero {}]) -> do
    value <- coerce ty nonzero
    Right (value,store)
  (Unary L.CNegOp,[Nonzero {}]) -> Right (Word 32 0,store)
  (Binary _ cmp,[a,b]) | cmp==L.CEqOp || cmp==L.CNeqOp,
                        zeroAndNonzero a b || zeroAndNonzero b a ->
    Right (Word 32 (if cmp==L.CEqOp then 0 else 1),store)
  -- Pure scalar rules are reused, not the old named-string pointer heap.
  _ | Just actual <- mapM exact values ->
      case C.primitive op actual M.empty of
        Right (value,_) -> Right (abstract value,store)
        Left _ -> Right (Unknown,store)
    | any isReference values ->
        Left ("operation on a tracked reference needs a domain rule: "++show op)
    | otherwise -> Right (Unknown,store)
  where
    get site = maybe (Left ("unknown tracked region: "++show site)) Right (M.lookup site cells)
    exact (Word width number) = Just (C.value width number)
    exact _ = Nothing
    isReference Ref {} = True
    isReference _ = False
    zeroAndNonzero (Word _ 0) Nonzero {} = True
    zeroAndNonzero _ _ = False
