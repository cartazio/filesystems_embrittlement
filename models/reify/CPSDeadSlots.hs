{-# LANGUAGE OrPatterns #-}
{-# OPTIONS_GHC -Werror=incomplete-patterns #-}
-- Author: Carter Schonwald.
-- Move a structural result's disposal to its birth when it has no remaining
-- computational uses. Preserve the positional unboxed packet, including types.
-- This pass does not infer that discarding a pointer frees its C referent.
module CPSDeadSlots (greedySlots) where

import LocalCPS
import qualified LocalANF as A
import Data.Traversable (mapAccumL)
import qualified Data.Map.Strict as M
import qualified Data.Set as S

-- On indexJumps-checked input, identities are unique and uses follow their
-- definitions. The computational use set for a whole block therefore suffices
-- at every binding in it. Fields are separate blocks with explicit captures.
greedySlots :: [Function op] -> [Function op]
greedySlots = map function where
  function (Function name ps body) = Function name ps (block body)
  field (Field ps body) = Field ps (block body)
  block body@(Block ss ex) = walk S.empty ss where
    used = computationUses body
    mark dead (Live (Bind v t)) | S.notMember v used = (S.insert v dead, Dead t)
    mark dead slot = (dead, slot)
    -- Only forget disposals of slots actually erased on this path. An unused
    -- parameter, for example, still needs its Drop.
    binding dead slots rhs = (slots', rhs', dead') where
      (dead', slots') = mapAccumL mark dead slots
      rhs' = case rhs of
        Split _ -> rhs
        Drop inputs -> Drop (filter (S.disjoint dead . atomUses) inputs)
    walk dead [] = Block [] (end dead ex)
    walk dead (s:rest) = case s of
      (Let {}; Do {}) -> cons s (walk dead rest)
      Define g -> cons (Define g { fields = M.map field (fields g) }) (walk dead rest)
      TupleLet slots rhs -> case binding dead slots rhs of
        ([], Drop [], dead') -> walk dead' rest
        (slots', rhs', dead') -> cons (TupleLet slots' rhs') (walk dead' rest)
    cons s (Block stmts exit) = Block (s:stmts) exit
    end _ jump@Jump{} = jump
    end dead (If a y n) = If a (end dead y) (end dead n)
    end dead (Switch a cs d) = Switch a (M.map (end dead) cs) (end dead d)
    end dead (BindExit slots rhs e) = case binding dead slots rhs of
      ([], Drop [], dead') -> end dead' e
      (slots', rhs', dead') -> BindExit slots' rhs' (end dead' e)

atomUses :: Atom -> S.Set A.V
atomUses(Var v)=S.singleton v
atomUses(Select a _)=atomUses a
atomUses(Scalar {}; Global {}; Unit; ParEntry {})=S.empty

computationUses :: Block op -> S.Set A.V
computationUses(Block ss ex)=S.unions(end ex:map stmt ss) where
  atoms=S.unions . map atomUses
  structural(Split a)=atomUses a
  structural(Drop _)=S.empty
  stmt(Let _ _ as)=atoms as
  stmt(Do _ as)=atoms as
  stmt(TupleLet _ rhs)=structural rhs
  -- Bodies use inner captures; these allocation inputs are outer uses.
  stmt(Define g)=atoms[ a | (_,a)<-M.elems(captures g)]
  end(Jump _ f as)=atoms(f:as)
  end(If a y n)=S.unions[atomUses a,end y,end n]
  end(Switch a cs d)=S.unions(atomUses a:end d:map end(M.elems cs))
  end(BindExit _ rhs e)=S.union(structural rhs)(end e)
