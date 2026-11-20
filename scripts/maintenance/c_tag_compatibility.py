"""Author: Carter Schonwald. Nominal-tag part of declaration compatibility.

Deliberately not expression conversion and not a replacement C type checker.
All pre-existing non-tag compatibility gaps remain explicit.
"""


def patch(edit):
    edit("Analysis/TravMonad.hs", [
        ("import Language.C.Analysis.TypeUtils (sameType)",
         "import Language.C.Analysis.TypeUtils (sameType, derefTypeDef)"),
        ("throwOnLeft $ checkCompatibleTypes new_ty (declType old_def)\n        -- redefinition:",
         "throwOnLeft $ checkCompatibleTypes (nodeInfo def, new_ty) (nodeInfo old_def, declType old_def)\n        -- redefinition:"),
        ("throwOnLeft $ checkCompatibleTypes new_ty (declType old_def)\n        -- NewDecl/Shadowed",
         "throwOnLeft $ checkCompatibleTypes (nodeInfo def, new_ty) (nodeInfo old_def, declType old_def)\n        -- NewDecl/Shadowed"),
        ("checkCompatibleTypes :: Type -> Type -> Either TypeMismatch ()\ncheckCompatibleTypes _ _ = Right ()",
         """-- Enforce nominal tag identity in corresponding declaration positions.
-- TODO: the upstream non-tag declaration-compatibility checker is still absent.
-- Do not substitute expression conversions or sameType: neither implements C
-- declaration compatibility (parameter adjustment, incomplete arrays, etc.).
checkCompatibleTypes :: (NodeInfo, Type) -> (NodeInfo, Type) -> Either TypeMismatch ()
checkCompatibleTypes new@(_, a) old@(_, b)
    | tagConflict a b = Left $ typeMismatch "Distinct tag bindings in redeclaration" new old
    | otherwise = Right ()

tagConflict :: Type -> Type -> Bool
tagConflict a b = case (derefTypeDef a, derefTypeDef b) of
    (DirectType (TyComp (CompTypeRef r k _)) _ _,
     DirectType (TyComp (CompTypeRef s l _)) _ _) -> r /= s || k /= l
    (DirectType (TyEnum r) _ _, DirectType (TyEnum s) _ _) -> sueRef r /= sueRef s
    (PtrType x _ _, PtrType y _ _) -> tagConflict x y
    (ArrayType x _ _ _, ArrayType y _ _ _) -> tagConflict x y
    (FunctionType f _, FunctionType g _) -> functionConflict f g
    _ -> False
    where
    functionConflict (FunType r ps _) (FunType s qs _) =
        tagConflict r s || or (zipWith parameterConflict (map declType ps) (map declType qs))
    functionConflict (FunTypeIncomplete r) (FunTypeIncomplete s) = tagConflict r s
    functionConflict (FunType r _ _) (FunTypeIncomplete s) = tagConflict r s
    functionConflict (FunTypeIncomplete r) (FunType s _ _) = tagConflict r s
    parameterConflict x y = tagConflict (adjust x) (adjust y)
    adjust t = case derefTypeDef t of
        ArrayType x _ q as -> PtrType x q as
        f@FunctionType{} -> PtrType f noTypeQuals []
        x -> x"""),
    ])
