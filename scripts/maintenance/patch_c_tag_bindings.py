"""Author: Carter Schonwald. Isolated language-c 0.10.2 lexical-tag patch.

Apply to a fresh source tree; emit the exact unified patch. No installation or
active Cabal-project change. Original source copyright/license stay intact.
"""
import argparse
import difflib
import os
import shutil
from pathlib import Path


def patch(root):
    patches = []

    def edit(relative, replacements):
        path = root / "src/Language/C" / relative
        before = path.read_text(encoding="utf8")
        after = before
        for old, new in replacements:
            if after.count(old) != 1:
                raise ValueError((relative, old, after.count(old)))
            after = after.replace(old, new)
        draft = path.with_name(path.name + "---draft-v2")
        if draft.exists():
            raise FileExistsError(draft)
        shutil.copy2(path, draft)
        draft.write_text(after, encoding="utf8")
        patches.extend(difflib.unified_diff(before.splitlines(True), after.splitlines(True),
            fromfile="a/src/Language/C/" + relative, tofile="b/src/Language/C/" + relative))
        os.replace(draft, path)

    edit("Data/Ident.hs", [
        ("SUERef(..), isAnonymousRef,", "SUERef(..), isAnonymousRef, sourceSUERef,"),
        ("             | NamedRef Ident\n    deriving (Data, Ord, Eq, Show, Generic)",
         """             | NamedRef Ident
             | ResolvedRef Name (Maybe Ident)
    deriving (Data, Show, Generic)"""),
        ("instance NFData SUERef", """-- A resolved reference compares by its lexical binder, never its debug spelling.
instance Eq SUERef where
    a == b = sueIdentity a == sueIdentity b
instance Ord SUERef where
    compare a b = compare (sueIdentity a) (sueIdentity b)
sueIdentity :: SUERef -> Either Name (Either Ident Name)
sueIdentity (ResolvedRef name _) = Left name
sueIdentity (NamedRef ident) = Right (Left ident)
sueIdentity (AnonymousRef name) = Right (Right name)

-- Only lexical namespace lookup consumes this unresolved source name.
sourceSUERef :: SUERef -> SUERef
sourceSUERef (ResolvedRef _ (Just ident)) = NamedRef ident
sourceSUERef (ResolvedRef name Nothing) = AnonymousRef name
sourceSUERef ref = ref

instance NFData SUERef"""),
        ("isAnonymousRef (AnonymousRef _) = True", "isAnonymousRef (AnonymousRef _) = True\nisAnonymousRef (ResolvedRef _ Nothing) = True"),
        ("sueRefToString (AnonymousRef _) = \"\"", "sueRefToString ref@(ResolvedRef _ _) = sueRefToString (sourceSUERef ref)\nsueRefToString (AnonymousRef _) = \"\""),
    ])
    edit("Analysis/DefTable.hs", [
        ("import Language.C.Data\n", "import Language.C.Data\nimport Language.C.Data.Ident (sourceSUERef)\n"),
        ("        typeTable  :: IntMap Type", """        typeTable  :: IntMap Type,
        tagBindings :: NameSpaceMap SUERef SUERef,
        tagDefinitions :: Map.Map SUERef TagEntry"""),
        ("DefTable nameSpaceMap nameSpaceMap nameSpaceMap nameSpaceMap IntMap.empty IntMap.empty",
         "DefTable nameSpaceMap nameSpaceMap nameSpaceMap nameSpaceMap IntMap.empty IntMap.empty nameSpaceMap Map.empty"),
        ("        tagDecls = enterNewScope (tagDecls deftbl)",
         "        tagDecls = enterNewScope (tagDecls deftbl),\n        tagBindings = enterNewScope (tagBindings deftbl)"),
        ("                        tagDecls = leaveScope_ (tagDecls deftbl)",
         "                        tagDecls = leaveScope_ (tagDecls deftbl),\n                        tagBindings = leaveScope_ (tagBindings deftbl)"),
        ("    Nothing -> (NewDecl, deftbl { tagDecls = fst $ defLocal (tagDecls deftbl) sueref (Left decl) })",
         """    Nothing -> (NewDecl, deftbl
      { tagDecls = fst $ defLocal (tagDecls deftbl) sueref (Left decl)
      , tagBindings = fst $ defLocal (tagBindings deftbl) (sourceSUERef sueref) sueref
      , tagDefinitions = Map.insert sueref (Left decl) (tagDefinitions deftbl)
      })"""),
        ("    (redeclStatus, deftbl { tagDecls = decls'})",
         "    (redeclStatus, deftbl { tagDecls = decls', tagDefinitions = Map.insert sueref (Right def) (tagDefinitions deftbl) })"),
        ("lookupTag sue_ref deftbl = lookupName (tagDecls deftbl) sue_ref",
         """lookupTag ref@(ResolvedRef _ _) deftbl = Map.lookup ref (tagDefinitions deftbl)
lookupTag source deftbl = do
    ref <- lookupName (tagBindings deftbl) source
    Map.lookup ref (tagDefinitions deftbl)"""),
        ("lookupTagInner sue_ref deftbl = lookupInnermostScope (tagDecls deftbl) sue_ref",
         """lookupTagInner source deftbl = do
    ref <- lookupInnermostScope (tagBindings deftbl) (sourceSUERef source)
    Map.lookup ref (tagDefinitions deftbl)"""),
        ("mergeDefTable (DefTable i1 t1 l1 m1 r1 tt1) (DefTable i2 t2 l2 m2 r2 tt2)",
         "mergeDefTable (DefTable i1 t1 l1 m1 r1 tt1 b1 d1) (DefTable i2 t2 l2 m2 r2 tt2 b2 d2)"),
        ("  (union tt1 tt2)", "  (union tt1 tt2)\n  (mergeNameSpace b1 b2)\n  (Map.union d1 d2)"),
    ])
    edit("Analysis/TravMonad.hs", [
        ("    createSUERef,", "    createSUERef, createLocalSUERef,"),
        ("createSUERef _node_info (Just ident) = return$ NamedRef ident\ncreateSUERef node_info Nothing | (Just name) <- nameOfNode node_info = return $ AnonymousRef name\n                               | otherwise = astError node_info \"struct/union/enum definition without unique name\"",
         """createSUERef = resolveSUERef lookupTag

-- Definitions and standalone forward declarations bind in the current scope.
createLocalSUERef :: (MonadCError m, MonadSymtab m) => NodeInfo -> Maybe Ident -> m SUERef
createLocalSUERef = resolveSUERef lookupTagInner

resolveSUERef :: (MonadCError m, MonadSymtab m) =>
                (SUERef -> DefTable -> Maybe TagEntry) -> NodeInfo -> Maybe Ident -> m SUERef
resolveSUERef findTag node_info ident = case nameOfNode node_info of
    Nothing -> astError node_info "tag occurrence without node identity"
    Just name -> do
        dt <- getDefTable
        let source = maybe (AnonymousRef name) NamedRef ident
        return $ maybe (ResolvedRef name ident) (either sueRef sueRef) (findTag source dt)"""),
    ])
    edit("Analysis/DeclAnalysis.hs", [
        ("    sue_ref <- createSUERef node_info ident_opt\n    let tag' = tTag tag",
         """    sue_ref <- (if handle_def && hasMembers member_decls_opt
                then createLocalSUERef else createSUERef) node_info ident_opt
    let tag' = tTag tag"""),
        ("    return decl\n\ntTag ::", "    return decl\n    where hasMembers (Just _) = True\n          hasMembers Nothing = False\n\ntTag ::"),
        ("        = do sue_ref <- createSUERef node_info ident_opt",
         "        = do sue_ref <- (if handle_def && maybe False (const True) enumerators_opt then createLocalSUERef else createSUERef) node_info ident_opt"),
        ("             let decl = EnumTypeRef sue_ref node_info\n             when handle_def",
         "             let decl = EnumTypeRef sue_ref node_info\n             handleTagDecl (EnumDecl decl)\n             when handle_def"),
    ])
    edit("Analysis/AstAnalysis.hs", [
        ("                             Nothing -> voidM$ analyseTypeDecl decl", """                             Nothing -> do
                                 mapM_ standaloneTag declspecs
                                 voidM $ analyseTypeDecl decl"""),
        ("    declr_list = zip (True : repeat False) declrs", """    standaloneTag (CTypeSpec (CSUType (CStruct kind ident Nothing _ ni) _)) = do
        ref <- createLocalSUERef ni ident
        let tag = case kind of CStructTag -> StructTag; CUnionTag -> UnionTag
        handleTagDecl (CompDecl (CompTypeRef ref tag ni))
    standaloneTag _ = return ()
    declr_list = zip (True : repeat False) declrs"""),
        ("import Language.C.Analysis.DefTable (globalDefs,", "import Language.C.Analysis.DefTable (TagFwdDecl(..), globalDefs,"),
    ])
    edit("Analysis/Debug.hs", [
        ("    pretty (NamedRef ident) = pretty ident", """    pretty (NamedRef ident) = pretty ident
    pretty (ResolvedRef _ (Just ident)) = pretty ident
    pretty (ResolvedRef name Nothing) = text $ "$" ++ show (nameId name)"""),
    ])
    edit("Analysis/Export.hs", [
        ("exportSUERef (NamedRef ident) = Just ident", """exportSUERef (NamedRef ident) = Just ident
exportSUERef (ResolvedRef _ (Just ident)) = Just ident
exportSUERef (ResolvedRef name Nothing) = Just (internalIdent $ "$" ++ show (nameId name))"""),
    ])
    from c_definition_scopes import patch as definition_scopes
    definition_scopes(edit)
    from c_tag_compatibility import patch as tag_compatibility
    tag_compatibility(edit)
    from c_atomic_qualifiers import patch as atomic_qualifiers
    atomic_qualifiers(edit)
    return "".join(patches)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path)
    parser.add_argument("--patch-output", type=Path, required=True)
    args = parser.parse_args()
    changes = patch(args.source.resolve())
    args.patch_output.write_text(changes, encoding="utf8")
    print(args.patch_output)
