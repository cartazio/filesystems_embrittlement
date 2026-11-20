"""Author: Carter Schonwald. Definition-scope handoff for the lexical C patch.

The outer function declarator returns its own lexical bindings with its type.
Nested declarators remain prototype scopes. No bindings are inferred by walking
types, and no enclosing/file-scope binding is promoted into the function scope.
"""


def patch(edit):
    edit("Analysis/DefTable.hs", [
        ("    emptyDefTable,", "    emptyDefTable, ScopeBindings, scopeBindings, restoreBindings,"),
        ("-- | empty definition table,", """-- Only the innermost lexical frame, not the environment visible through it.
data ScopeBindings = ScopeBindings
    [(Ident, IdentEntry)] [(SUERef, TagEntry)] [(SUERef, SUERef)]

scopeBindings :: DefTable -> ScopeBindings
scopeBindings dt = ScopeBindings (top (identDecls dt))
    (top (tagDecls dt)) (top (tagBindings dt))
    where top ns = snd (leaveScope ns)

-- Restore into a newly entered function frame. Definitions/reference tables
-- were retained when the temporary parameter frame was popped.
restoreBindings :: ScopeBindings -> DefTable -> DefTable
restoreBindings (ScopeBindings ids tags bindings) dt = dt
    { identDecls = restore ids (identDecls dt)
    , tagDecls = restore tags (tagDecls dt)
    , tagBindings = restore bindings (tagBindings dt)
    }
    where restore xs ns = foldr (\\(k,v) acc -> fst (defLocal acc k v)) ns xs

-- | empty definition table,"""),
    ])
    edit("Analysis/DeclAnalysis.hs", [
        ("  analyseTypeDecl,", "  analyseTypeDecl, analyseFunDecl,"),
        ("(TagFwdDecl(..), insertType)", "(TagFwdDecl(..), ScopeBindings, scopeBindings, insertType)"),
        ("-- | analyse declarators", """-- A definition carries only bindings introduced by its outer parameter list.
analyseFunDecl :: MonadTrav m => [CDeclSpec] -> CDeclr -> [CDecl]
               -> m (VarDeclInfo, Maybe ScopeBindings)
analyseFunDecl specs declr oldstyle = do
    let (storage, attrs, quals, types, funs, _aligns) = partitionDeclSpecs specs
    canon <- canonicalTypeSpec types
    analyseVarDeclScoped True True storage attrs quals canon funs declr oldstyle Nothing

-- | analyse declarators"""),
        ("analyseVarDecl handle_sue_def storage_specs decl_attrs typequals canonTySpecs fun_specs\n",
         """analyseVarDecl handle_sue_def storage_specs decl_attrs typequals canonTySpecs fun_specs declr oldstyle init_opt =
    fmap fst $ analyseVarDeclScoped False handle_sue_def storage_specs decl_attrs
        typequals canonTySpecs fun_specs declr oldstyle init_opt

analyseVarDeclScoped :: MonadTrav m => Bool -> Bool -> [CStorageSpec] -> [CAttr]
    -> [CTypeQual] -> TypeSpecAnalysis -> [CFunSpec] -> CDeclr -> [CDecl]
    -> Maybe CInit -> m (VarDeclInfo, Maybe ScopeBindings)
analyseVarDeclScoped definition handle_sue_def storage_specs decl_attrs typequals canonTySpecs fun_specs
"""),
        ("         typ          <- tType handle_sue_def node typequals canonTySpecs derived_declrs oldstyle_params",
         "         (typ,scope) <- tTypeScoped definition handle_sue_def node typequals canonTySpecs derived_declrs oldstyle_params"),
        ("         return $ VarDeclInfo name function_spec storage_spec attrs' typ node",
         "         return (VarDeclInfo name function_spec storage_spec attrs' typ node, scope)"),
        ("tType handle_sue_def top_node typequals canonTySpecs derived_declrs oldstyle_params\n    = mergeOldStyle top_node oldstyle_params derived_declrs >>= buildType",
         """tType handle_sue_def top_node typequals canonTySpecs derived_declrs oldstyle_params =
    fmap fst $ tTypeScoped False handle_sue_def top_node typequals canonTySpecs derived_declrs oldstyle_params

tTypeScoped :: MonadTrav m => Bool -> Bool -> NodeInfo -> [CTypeQual]
    -> TypeSpecAnalysis -> [CDerivedDeclr] -> [CDecl] -> m (Type, Maybe ScopeBindings)
tTypeScoped definition handle_sue_def top_node typequals canonTySpecs derived_declrs oldstyle_params
    = mergeOldStyle top_node oldstyle_params derived_declrs >>= buildType definition"""),
        ("""    buildType [] =
        tDirectType handle_sue_def top_node typequals canonTySpecs
    buildType (CPtrDeclr ptrquals node : dds) =
        buildType dds >>= buildPointerType ptrquals node
    buildType (CArrDeclr arrquals size node : dds)
        = buildType dds >>= buildArrayType arrquals size node
    buildType (CFunDeclr (Right (params, isVariadic)) attrs node : dds)
        = buildType dds >>= (liftM  (uncurry FunctionType) . buildFunctionType params isVariadic attrs node)
    buildType (CFunDeclr (Left _) _ _ : _)""",
         """    buildType _ [] = do
        t <- tDirectType handle_sue_def top_node typequals canonTySpecs
        return (t, Nothing)
    buildType _ (CPtrDeclr ptrquals node : dds) = do
        (inner, _) <- buildType False dds
        t <- buildPointerType ptrquals node inner
        return (t, Nothing)
    buildType _ (CArrDeclr arrquals size node : dds) = do
        (inner, _) <- buildType False dds
        t <- buildArrayType arrquals size node inner
        return (t, Nothing)
    buildType keep (CFunDeclr (Right (params, isVariadic)) attrs node : dds) = do
        (inner, _) <- buildType False dds
        ((ft, as), scope) <- buildFunctionType keep params isVariadic attrs node inner
        return (FunctionType ft as, scope)
    buildType _ (CFunDeclr (Left _) _ _ : _)"""),
        ("    -- When analyzing the  the function body, we push parameters in function body scope.",
         "    -- Definitions also retain that exact frame for the function body."),
        ("    buildFunctionType params is_variadic attrs _node return_ty", "    buildFunctionType keep params is_variadic attrs _node return_ty"),
        ("             params' <- mapM tParamDecl params\n             leavePrototypeScope",
         "             params' <- mapM tParamDecl params\n             scope <- if keep then fmap (Just . scopeBindings) getDefTable else return Nothing\n             leavePrototypeScope"),
        ("             return $ (\\t -> (t,attrs')) $", "             return $ (\\t -> ((t,attrs'),scope)) $"),
    ])
    edit("Analysis/AstAnalysis.hs", [
        ("(TagFwdDecl(..), globalDefs,", "(TagFwdDecl(..), ScopeBindings, restoreBindings, globalDefs,"),
        ("    var_decl_info <- analyseVarDecl' True declspecs declr oldstyle_decls Nothing",
         "    (var_decl_info, parameterScope) <- analyseFunDecl declspecs declr oldstyle_decls"),
        ("    stmt' <- analyseFunctionBody node_info var_decl stmt",
         "    stmt' <- analyseFunctionBodyWith parameterScope node_info var_decl stmt"),
        ("        -- XXX: structs should be handled in 'function prototype scope' too",
         "        -- Parameter types/tags were already analysed in prototype scope."),
        ("analyseFunctionBody node_info decl s@(CCompound localLabels items _) =\n  do enterFunctionScope",
         """analyseFunctionBody = analyseFunctionBodyWith Nothing

analyseFunctionBodyWith :: MonadTrav m => Maybe ScopeBindings -> NodeInfo -> VarDecl -> CStat -> m Stmt
analyseFunctionBodyWith bindings node_info decl s@(CCompound localLabels items _) =
  do enterFunctionScope
     maybe (return ()) (\\scope -> withDefTable (\\dt -> ((), restoreBindings scope dt))) bindings"""),
        ("analyseFunctionBody _ _ s = astError", "analyseFunctionBodyWith _ _ _ s = astError"),
    ])
