"""Author: Carter Schonwald. Preserve atomic type spelling and qualification."""


def patch(edit):
    # C's disambiguating token is the following '('. Use Alex right context:
    # preserve both token positions and let normal scanning process line markers.
    edit("Parser/Tokens.hs", [
        ("| CTokAtomic   !PosLength", "| CTokAtomicSpec !PosLength\n            | CTokAtomic   !PosLength"),
        ("posLenOfTok (CTokAtomic   pos", "posLenOfTok (CTokAtomicSpec pos) = pos\nposLenOfTok (CTokAtomic   pos"),
        ("  showsPrec _ (CTokAtomic      _", '  showsPrec _ (CTokAtomicSpec _) = showString "_Atomic"\n  showsPrec _ (CTokAtomic      _'),
    ])
    edit("Parser/Lexer.x", [
        ("$identletter($identletter|$digit)*  {", r'"_Atomic" / ($white|\#[^\n]*\n)*\(  { token_ 7 CTokAtomicSpec }'
         + "\n$identletter($identletter|$digit)*  {"),
    ])
    edit("Parser/Parser.y", [
        ('"_Atomic"       { CTokAtomic    _ }', '"_Atomic"       { CTokAtomic    _ }\natomic_spec     { CTokAtomicSpec _ }'),
        ('  | "_Complex"\t\t\t{% withNodeInfo $1 $ CComplexType }',
         '  | "_Complex"\t\t\t{% withNodeInfo $1 $ CComplexType }\n'
         '  | atomic_spec \'(\' type_name \')\' {% withNodeInfo $1 $ CAtomicType $3 }'),
    ])
    edit("Analysis/SemRep.hs", [
        ("TypeQuals(..),noTypeQuals,mergeTypeQuals,", "TypeQuals(..),noTypeQuals,mergeTypeQuals,addTypeQuals,"),
        ("-- | merge (/&&/) two type qualifier sets", """-- Accumulate qualifiers on the same declared object type. This is NOT
-- the intersection used by the existing type comparison operations.
addTypeQuals :: TypeQuals -> TypeQuals -> TypeQuals
addTypeQuals (TypeQuals a b c d e f g h) (TypeQuals i j k l m n o p) =
  TypeQuals (a||i) (b||j) (c||k) (d||l) (e||m) (f||n) (g||o) (h||p)

-- | merge (/&&/) two type qualifier sets"""),
    ])
    edit("Analysis/TypeUtils.hs", [
        ("= mergeTypeQuals q (typeQuals t)", "= addTypeQuals q (typeQuals t)"),
        ("(mergeTypeQuals q))\n  (derefTypeDef t)", "(addTypeQuals q))\n  (derefTypeDef t)"),
        ("(mergeTypeQuals q))\n  (deepDerefTypeDef t)", "(addTypeQuals q))\n  (deepDerefTypeDef t)"),
    ])
    edit("Analysis/DeclAnalysis.hs", [
        ("import Language.C.Analysis.TravMonad", "import qualified Language.C.Analysis.TypeUtils as TU\nimport Language.C.Analysis.TravMonad"),
        ("tyf (mergeTypeQuals quals quals')", "tyf (addTypeQuals quals quals')"),
        ("    -- todo: atomic qualifier discarded\n    go (CAtomicType d _ni) TSNone = liftM TSType $ analyseTypeDecl d",
         """    go (CAtomicType d ni) TSNone = do
      ty <- analyseTypeDecl d
      let invalid = astError ni "invalid operand of atomic type specifier"
      unless (TU.typeQuals ty == noTypeQuals) invalid
      case TU.derefTypeDef ty of
        ArrayType {} -> invalid
        FunctionType {} -> invalid
        DirectType {} -> return ()
        PtrType {} -> return ()
        TypeDefType {} -> invalid
      TSType <$> mergeTypeAttributes ni (noTypeQuals { atomic=True }) [] ty"""),
    ])
