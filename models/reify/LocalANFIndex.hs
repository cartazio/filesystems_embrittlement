{-# LANGUAGE OrPatterns #-}
{-# OPTIONS_GHC -Werror=incomplete-patterns #-}
-- Author: Carter Schonwald
-- Materialize the reverse index from the forward syntax. Never invent a
-- backlink for a computed receiver. The caller can resolve it separately.
module LocalANFIndex (indexCallers, OpenField(..)) where
import Control.Monad (foldM, unless)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import LocalANF

data OpenField = OpenField Atom Label Incoming deriving (Eq, Show)
data Fact = Bound V | Def V [Label] | Use Site Mode Target [Atom]

scan :: Function op -> [Fact]
scan (Function sym params _ b) = bound params ++ block (InFunction sym) b where
  bound bs = [Bound v | Bind v _ <- bs]
  block owner (Block ss e) = concatMap (stmt owner) ss ++ end owner e
  stmt o (Let b' r) = bound [b'] ++ rhs o r
  stmt o (ParLet lanes) = concatMap (concatMap (stmt o)) lanes
  stmt o (Do r) = rhs o r
  stmt _ (Define (Group j h fs)) =
    Def j (M.keys fs) : Bound j : map Bound (M.keys (captures h)) ++
    concat [bound ps ++ block (InField j l) body | (l,Field ps _ body) <- M.toList fs]
  rhs o (Apply a) = app o Returning a
  rhs _ (Prim _ _) = []
  end _ (Ret _) = []
  end o (Tail a) = app o Tailing a
  end o (If _ yes no) = end o yes ++ end o no
  end o (Switch _ alts other) = concatMap (end o) (M.elems alts) ++ end o other
  app o m (App n t as) = [Use (Site o n) m t as]

unique :: Ord a => String -> [a] -> Either String ()
unique what xs = unless (length xs == S.size (S.fromList xs)) (Left ("duplicate " ++ what))


-- Check references in their lexical environment before any transformation
-- introduces fresh binders. Primitive payloads are deliberately opaque.
wellScoped :: Function op -> Either String ()
wellScoped(Function _ ps _ body)=block(bindings ps)body where
  bindings pars=M.fromList[(v,t) | Bind v t<-pars]
  atom scope(Var v)=unless(M.member v scope)(Left("unbound ANF reference "++show v))
  atom _ (Addr {}; BitLit {}; NullPtr {})=pure()
  app scope(App _ target actuals)=mapM_(atom scope)(receiver:actuals) where
    receiver=case target of FunctionAt a->a; FieldAt a _->a
  rhs scope(Prim _ actuals)=mapM_(atom scope)actuals
  rhs scope(Apply call)=app scope call
  record Methods {}=True
  record (Bits {}; Ptr {}; Void)=False
  block scope(Block [] ex)=end scope ex
  block scope(Block (statement:rest) ex)=case statement of
    ParLet lanes->do
      mapM_(\lane->block scope(Block lane(Ret Nothing)))lanes
      block(M.union(M.unions(map exports lanes))scope)(Block rest ex)
    Let(Bind v t)r->rhs scope r >> block(M.insert v t scope)(Block rest ex)
    Do r->rhs scope r >> block scope(Block rest ex)
    Define g->do
      mapM_(atom scope . snd)(M.elems(captures(header g)))
      -- Data enters a field through its arguments or explicit captures.
      -- Enclosing records remain visible; normalization captures these explicitly.
      let groupType=Methods(M.map(\(Field pars result _)->Sig[t | Bind _ t<-pars]result)(fields g))
          records=M.insert(self g)groupType(M.filter record scope)
          inside=M.union(M.map fst(captures(header g)))records
      mapM_(\(Field pars _ b)->block(M.union(bindings pars)inside)b)(M.elems(fields g))
      block(M.insert(self g)groupType scope)(Block rest ex)
  exports = M.unions . map introduced
  introduced(Let(Bind v t)_) = M.singleton v t
  introduced(Do _) = M.empty
  introduced(ParLet lanes) = M.unions(map exports lanes)
  introduced(Define g) = M.singleton(self g)(Methods(M.map(\(Field pars t _)->Sig [a | Bind _ a<-pars] t)(fields g)))
  end scope(Ret a)=mapM_(atom scope)a
  end scope(Tail call)=app scope call
  end scope(If a yes no)=atom scope a >> end scope yes >> end scope no
  end scope(Switch a alternatives other)=atom scope a >> mapM_(end scope)(M.elems alternatives) >> end scope other

-- V is allocated from a common fresh supply for these functions. These
-- checks concern identities/indexing, not general term or C type checking.
indexCallers :: [Function op] -> Either String ([Function op], [OpenField])
indexCallers funs = do
  let facts = concatMap scan funs
      defs = M.fromList [(j,S.fromList ls) | Def j ls <- facts]
      uses = [(i,m,t,as) | Use i m t as <- facts]
      collect (rev,open) (i,m,t,as) = case t of
        FunctionAt _ -> Right (rev,open)
        FieldAt receiver label ->
          let incoming = Incoming i m as
              unresolved = Right (rev,OpenField receiver label incoming:open)
          in case receiver of
            Var j -> case M.lookup j defs of
              Nothing -> unresolved
              Just labels -> do
                unless (S.member label labels) (Left ("missing field " ++ show (j,label,i)))
                Right (M.insertWith (++) (j,label) [incoming] rev,open)
            (Addr {}; BitLit {}; NullPtr {}) -> unresolved
  unique "function symbol" [s | Function s _ _ _ <- funs]
  unique "value binder" [v | Bound v <- facts]
  unique "call site within its owner" [i | (i,_,_,_) <- uses]
  mapM_ wellScoped funs
  (rev,open) <- foldM collect (M.empty,[]) uses
  let function (Function s ps t b) = Function s ps t (block b)
      block (Block ss e) = Block (map stmt ss) e
      stmt (Define (Group j h fs)) = Define (Group j h' (M.map field fs))
        where h' = h {callers = M.mapWithKey (\l _ -> reverse (M.findWithDefault [] (j,l) rev)) fs}
      stmt (ParLet lanes) = ParLet (map (map stmt) lanes)
      stmt s@(Let {}; Do {}) = s
      field (Field ps t b) = Field ps t (block b)
  pure (map function funs,reverse open)
