{-# LANGUAGE ScopedTypeVariables #-}
-- Author: Carter Schonwald
-- Run language-c's lexical analysis BEFORE flattening any compound statement.
-- Node names are local to the independently parsed unit, never global IDs.
module CNames
  ( Unit(..), Decl(..), Name(..), loadUnit, resolve, declared, exprType, nodeKey, uses ) where
import qualified Data.Map.Strict as M
import qualified Data.IntMap.Strict as IM
import Data.Data (Data,cast,gmapQ)
import qualified Language.C as C
import qualified Language.C.Analysis as A
import qualified Language.C.Analysis.DefTable as D
import Language.C.Data.Name (nameId)

data Name = Global String | FileLocal String String | Lexical String Int
  deriving (Eq,Ord,Show)
data Decl = Decl { identity :: Name, spelling :: String, ctype :: A.Type,
                   storage :: A.Storage, site :: String } deriving Show
data Unit = Unit { sourceUnit :: String, syntax :: C.CTranslUnit,
                   declarations :: IM.IntMap Decl, references :: IM.IntMap Int,
                   types :: IM.IntMap A.Type, events :: [A.DeclEvent],
                   composites :: M.Map C.SUERef A.CompType }

nodeKey :: C.CNode a => a -> Either String Int
nodeKey x = maybe (Left ("node without identity at " ++ show (C.posOf (C.nodeInfo x))))
                  (Right . nameId) (C.nameOfNode (C.nodeInfo x))

loadUnit :: String -> FilePath -> IO Unit
loadUnit key path = do
  ast <- C.parseCFilePre path >>= either (fail . show) pure
  let collect ev = A.modifyUserState (ev:)
      action = A.withExtDeclHandler
        (do _ <- A.analyseAST ast
            dt <- A.getDefTable
            es <- A.getUserState
            pure (dt,reverse es)) collect
  ((dt,es),_) <- either (fail . unlines . map show) pure (A.runTrav [] action)
  ds <- either fail pure (concat <$> mapM (entry key) es)
  let cs=M.fromList [(r,c) | A.TagEvent (A.CompDef c@(A.CompType r _ _ _ _)) <- es]
  pure (Unit key ast (IM.fromList ds) (IM.map nameId (D.refTable dt)) (D.typeTable dt) es cs)
  where
    entry unit ev = case ev of
      A.DeclEvent d -> one unit (C.nodeInfo d) (A.getVarDecl d)
      A.LocalEvent d -> one unit (C.nodeInfo d) (A.getVarDecl d)
      A.ParamEvent d -> case d of
        A.ParamDecl vd ni -> one unit ni vd
        A.AbstractParamDecl {} -> pure []
      _ -> pure []
    one unit ni vd = do
      n <- nodeKey ni
      let ident = A.declIdent vd
          s = C.identToString ident
          st = A.declStorage vd
          nm = case A.declLinkage vd of
            A.ExternalLinkage -> Global s
            A.InternalLinkage -> FileLocal unit s
            A.NoLinkage -> Lexical unit n
          d = Decl nm s (A.declType vd) st (show (C.posOf ni))
      ik <- nodeKey ident
      pure [(n,d),(ik,d)]

resolve :: Unit -> C.Ident -> Either String Decl
resolve u ident = do
  k <- nodeKey ident
  n <- maybe (Left ("unresolved occurrence: "++show (C.posOf ident)++" "++C.identToString ident))
             Right (IM.lookup k (references u))
  maybe (Left ("missing declaration identity: "++show n)) Right (IM.lookup n (declarations u))

exprType :: Unit -> C.CExpr -> Either String A.Type
exprType u e = do
  k <- nodeKey e
  maybe (Left ("untyped expression: "++show (C.posOf e))) Right (IM.lookup k (types u))

declared :: Unit -> C.Ident -> Either String Decl
declared u ident = do
  k <- nodeKey ident
  maybe (Left ("missing declaration: "++show k)) Right (IM.lookup k (declarations u))

uses :: C.CTranslUnit -> [C.Ident]
uses = walk where
  walk :: Data a => a -> [C.Ident]
  walk x = case cast x of
    Just (C.CVar i _) -> [i]
    Just (_ :: C.CExpr) -> concat (gmapQ walk x)
    Nothing -> concat (gmapQ walk x)
