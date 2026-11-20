{-# LANGUAGE OrPatterns #-}
{-# OPTIONS_GHC -Werror=incomplete-patterns #-}
-- Author: Carter Schonwald.
-- Move a structural result's disposal to its birth when it has no remaining
-- computational uses. Preserve the positional unboxed packet, including types.
-- This pass does not infer that discarding a pointer frees its C referent.
module CPSDeadSlots (greedySlots) where

import LocalCPS
import qualified LocalANF as A
import qualified Data.Map.Strict as M
import qualified Data.Set as S

greedySlots :: [Function op] -> [Function op]
greedySlots=map function where
  function(Function name ps body)=Function name ps(block body)
  block(Block ss ex)=foldr stmt (Block [] (end ex)) ss
  stmt s@(Let {}; Do {}) (Block ss ex)=Block(s:ss)ex
  stmt(Define g)(Block ss ex)=Block(Define(g {fields=M.map field(fields g)}):ss)ex
  stmt(TupleLet slots rhs) body=
    let (slots',body')=prune slots body
        Block ss ex=body'
    in prepend slots' rhs ss ex
  field(Field ps body)=Field ps(block body)
  end(Jump s target as)=Jump s target as
  end(If a y n)=If a(end y)(end n)
  end(Switch a cs d)=Switch a(M.map end cs)(end d)
  end(BindExit slots rhs ex)=
    let (slots',Block _ ex')=prune slots(Block [] (end ex))
    in if null slots' && emptyDrop rhs then ex' else BindExit slots' rhs ex'
  prepend slots rhs ss ex=Block (if null slots && emptyDrop rhs then ss else TupleLet slots rhs:ss) ex

emptyDrop :: Structural -> Bool
emptyDrop(Split _)=False
emptyDrop(Drop as)=null as

prune :: [Slot] -> Block op -> ([Slot],Block op)
prune slots body=(map mark slots,removeDrops dead body) where
  live=computationUses body
  dead=S.fromList[v | Live(Bind v _)<-slots,S.notMember v live]
  mark(Live b@(Bind v t)) | S.member v dead=Dead t
                        | otherwise=Live b
  mark d@(Dead _)=d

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

removeDrops :: S.Set A.V -> Block op -> Block op
removeDrops dead (Block ss ex)=Block(concatMap stmt ss)(end ex) where
  keep a=S.null(S.intersection dead(atomUses a))
  structural(Split a)=Split a
  structural(Drop as)=Drop(filter keep as)
  stmt(TupleLet slots rhs)=
    let rhs'=structural rhs
    in if null slots && emptyDrop rhs' then [] else [TupleLet slots rhs']
  stmt s@(Let {}; Do {}; Define {})=[s]
  end(Jump s f as)=Jump s f as
  end(If a y n)=If a(end y)(end n)
  end(Switch a cs d)=Switch a(M.map end cs)(end d)
  end(BindExit slots rhs e)=
    let rhs'=structural rhs
    in if null slots && emptyDrop rhs' then end e else BindExit slots rhs'(end e)
