-- Author: Carter Schonwald
-- Lossless-in-kind C data vocabulary, distinct from execution bit widths.
-- Tag references remain source occurrences until scoped resolution links
-- them to definitions. Never equate same-spelled tags across scopes/files.
module CData (CType(..), Sign(..), Rank(..), Qualifier(..), TypeRef(..),
              Shape(..), Member(..), FieldPath(..), FieldStep(..), resolveField, signedInteger, describeType, shapes) where
import Data.List.NonEmpty (NonEmpty(..), (<|))
import qualified Data.Map.Strict as M
import qualified Language.C as C
import qualified Language.C.Analysis as A
import CNames (Unit(..),nodeKey)

data Sign = Signed | Unsigned | PlainChar deriving (Eq,Show)
data Rank = BoolRank | CharRank | ShortRank | IntRank | LongRank | LongLongRank | Int128Rank
  deriving (Eq,Show)
data Qualifier = Const | Volatile | Restrict | Atomic | Nullable | Nonnull
               | ReadOnly | WriteOnly deriving (Eq,Show)
-- A use ID, NOT yet an assertion that two tag uses denote different types.
data TypeRef = TypeRef String Int (Maybe String) deriving (Eq,Ord,Show)
data CType
  = VoidType
  | Integer Sign Rank
  | Floating String
  | Complex String
  | Pointer CType
  | Array (Maybe C.CExpr) Bool CType
  | FunctionType [CType] Bool CType
  | Unprototyped CType
  | StructRef TypeRef | UnionRef TypeRef | EnumRef TypeRef
  | Alias TypeRef CType
  | Qualified [Qualifier] CType
  | Attributed [C.CAttr] CType
  | Builtin String
  deriving Show
data Member = Member (Maybe String) CType (Maybe C.CExpr) deriving Show
data Shape = Struct TypeRef [Member] | Union TypeRef [Member]
           | Enumeration TypeRef [(String,C.CExpr)] deriving Show

-- A promoted anonymous member can require several projections. Each step
-- selects a declaration by its position in one actual composite definition.
-- The source-unit key scopes all definition node IDs; spelling is for display
-- and legacy named-cell domains only. No target byte offset is implied.
data FieldStep = FieldStep { definitionNode :: Int, memberOrdinal :: Int }
  deriving (Eq,Ord,Show)
data FieldPath = FieldPath { fieldUnit :: String, fieldSteps :: NonEmpty FieldStep,
                             fieldSpelling :: String, bitWidthExpression :: Maybe C.CExpr, signedField :: Bool }
  deriving Show

resolveField :: Unit -> A.Type -> Bool -> C.Ident -> Either String FieldPath
resolveField u base arrow member = do
  rec <- if not arrow then Right (strip base) else case strip base of
    A.PtrType t _ _ -> Right (strip t)
    _ -> Left "field arrow has non-pointer receiver"
  matches <- search rec
  case matches of
    [(steps,width,sg)] -> Right (FieldPath (sourceUnit u) steps (C.identToString member) width sg)
    [] -> Left ("no declaration for field " ++ C.identToString member)
    _ -> Left ("ambiguous declaration for field " ++ C.identToString member)
  where
    strip (A.TypeDefType (A.TypeDefRef _ t _) _ _) = strip t
    strip t = t
    search (A.DirectType (A.TyComp (A.CompTypeRef r _ _)) _ _) = do
      A.CompType _ _ ms _ ni <- maybe (Left "missing composite definition") Right
                                   (M.lookup r (composites u))
      owner <- nodeKey ni
      concat <$> mapM (one owner) (zip [0..] ms)
    search _ = Right []
    one owner (i,A.MemberDecl vd width _) = case A.declName vd of
      A.NoName -> map (\(path,w,sg) -> (step <| path,w,sg)) <$> search (strip (A.declType vd))
      _ | C.identToString (A.declIdent vd) == C.identToString member ->
            Right [(step :| [],width,signedInteger (A.declType vd))]
        | otherwise -> Right []
      where step=FieldStep owner i
    one _ (_,A.AnonBitField {}) = Right []

signedInteger :: A.Type -> Bool
signedInteger (A.TypeDefType (A.TypeDefRef _ t _) _ _) = signedInteger t
signedInteger (A.DirectType (A.TyIntegral i) _ _) =
  elem i [A.TyChar,A.TySChar,A.TyShort,A.TyInt,A.TyLong,A.TyLLong,A.TyInt128]
signedInteger _ = False

ref :: String -> C.SUERef -> C.NodeInfo -> Either String TypeRef
ref unit r ni = do
  k<-nodeKey ni
  pure(TypeRef unit k (case C.sueRefToString r of ""->Nothing; s->Just s))
quals :: A.TypeQuals -> [Qualifier]
quals q = [name | (test,name)<-[(A.constant,Const),(A.volatile,Volatile),(A.restrict,Restrict),
            (A.atomic,Atomic),(A.nullable,Nullable),(A.nonnull,Nonnull),(A.clrdonly,ReadOnly),(A.clwronly,WriteOnly)],test q]
decorate :: A.TypeQuals -> A.Attributes -> CType -> CType
decorate q attrs t = attr (if null qs then t else Qualified qs t) where
  qs=quals q
  attr x=if null attrs then x else Attributed [C.CAttr i as ni | A.Attr i as ni<-attrs] x

describeType :: String -> A.Type -> Either String CType
describeType unit = go where
  go t=case t of
    A.DirectType n q attrs -> decorate q attrs <$> base n
    A.PtrType x q attrs -> decorate q attrs . Pointer <$> go x
    A.ArrayType x size q attrs -> do
      a<-go x
      let arr=case size of
            A.UnknownArraySize starred->Array Nothing starred a
            A.ArraySize static e->Array(Just e)static a
      pure(decorate q attrs arr)
    A.FunctionType ft attrs -> do
      x<-case ft of
        A.FunType r ps varargs->FunctionType <$> mapM(go . A.declType)ps <*> pure varargs <*> go r
        A.FunTypeIncomplete r->Unprototyped <$> go r
      pure(decorate A.noTypeQuals attrs x)
    A.TypeDefType(A.TypeDefRef i x ni)q attrs -> do
      k<-nodeKey ni; a<-go x
      pure(decorate q attrs(Alias(TypeRef unit k(Just(C.identToString i)))a))
  base n=case n of
    A.TyVoid->pure VoidType
    A.TyIntegral i->pure(case i of
      A.TyBool->Integer Unsigned BoolRank
      A.TyChar->Integer PlainChar CharRank
      A.TySChar->Integer Signed CharRank
      A.TyUChar->Integer Unsigned CharRank
      A.TyShort->Integer Signed ShortRank
      A.TyUShort->Integer Unsigned ShortRank
      A.TyInt->Integer Signed IntRank
      A.TyUInt->Integer Unsigned IntRank
      A.TyLong->Integer Signed LongRank
      A.TyULong->Integer Unsigned LongRank
      A.TyLLong->Integer Signed LongLongRank
      A.TyULLong->Integer Unsigned LongLongRank
      A.TyInt128->Integer Signed Int128Rank
      A.TyUInt128->Integer Unsigned Int128Rank)
    A.TyFloating f->pure(Floating(show f))
    A.TyComplex f->pure(Complex(show f))
    A.TyComp(A.CompTypeRef r kind ni)->do
      key<-ref unit r ni
      pure(case kind of A.StructTag->StructRef key; A.UnionTag->UnionRef key)
    A.TyEnum(A.EnumTypeRef r ni)->EnumRef <$> ref unit r ni
    A.TyBuiltin b->pure(Builtin(show b))

shapes :: Unit -> Either String [Shape]
shapes u=mapM one[t | A.TagEvent t<-events u] where
  unit=sourceUnit u
  member(A.MemberDecl vd width _)=Member name <$> describeType unit(A.declType vd) <*> pure width where
    name=case A.declName vd of A.NoName->Nothing; _->Just(C.identToString(A.declIdent vd))
  member(A.AnonBitField ty width _)=Member Nothing <$> describeType unit ty <*> pure(Just width)
  one(A.CompDef(A.CompType r kind ms _ ni))=do
    k<-ref unit r ni; ds<-mapM member ms
    pure(case kind of A.StructTag->Struct k ds; A.UnionTag->Union k ds)
  one(A.EnumDef(A.EnumType r es _ ni))=do
    k<-ref unit r ni
    pure(Enumeration k [(C.identToString i,e) | A.Enumerator i e _ _<-es])
