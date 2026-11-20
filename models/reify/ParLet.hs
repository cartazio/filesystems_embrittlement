{-# LANGUAGE DeriveFunctor #-}
-- Author: Carter Schonwald. Static dependencies and positional result packets.
-- Slots identify bindings in one par-let; they are not addresses or threads.
module ParLet (Plan, Operand(..), plan, operands, outputs, packetTypes, precedence) where
import qualified Data.IntSet as S
import qualified Data.IntMap.Strict as I
import qualified LocalANF as A
import Control.Monad (foldM,unless)
import Control.Monad.State.Strict (State,runState,state)

data Operand a = Operand { after :: S.IntSet, inputs :: [Int], resultType :: a } deriving (Eq,Ord,Show,Functor)
data Plan a = Plan [Operand a] [Int] deriving (Eq,Ord,Show,Functor)
operands :: Plan a -> [Operand a]
operands (Plan xs _) = xs
outputs :: Plan a -> [Int]
outputs (Plan _ xs) = xs

-- Dense topologically numbered slots. A data input must actually be
-- available on every schedule, not merely have a smaller spelling/index.
plan :: [Operand a] -> [Int] -> Either String (Plan a)
plan xs os=do
  _<-foldM check I.empty (zip [0..] xs)
  unless(all (\i->0<=i && i<length xs) os)(Left "invalid par-let output slot")
  pure(Plan xs os)
  where
    check past (i,Operand preds args _)=do
      unless(all (\p->0<=p && p<i)(S.toList preds))(Left "invalid par-let predecessor")
      previous<-mapM (\p->maybe (Left "missing par-let predecessor") Right (I.lookup p past)) (S.toList preds)
      let ancestors=S.unions(preds:previous)
      unless(all (\p->S.member p ancestors) args)(Left "unordered sibling used as input")
      pure(I.insert i ancestors past)

-- The slot wiring determines every producer's input types and the join's
-- packet; the interpreter need not carry these annotations after checking.
packetTypes :: Plan a -> Either String ([([a],a)],[a])
packetTypes (Plan xs os) = (,) <$> mapM producer xs <*> traverse slot os where
  types=I.fromDistinctAscList (zip [0..] (map resultType xs))
  slot i=maybe (Left ("missing par-let packet slot "++show i)) Right (I.lookup i types)
  producer (Operand _ args t)=(,) <$> traverse slot args <*> pure t

-- Sequence advances the frontier; a par-let fans out from the same
-- frontier and rejoins the ends. A call is one same-thread leaf.
precedence :: [[A.Stmt op]] -> [(S.IntSet,A.Stmt op)]
precedence bindings=reverse(snd(snd(runState (parallel S.empty bindings) (0,[])))) where
  parallel start []=pure start
  parallel start bs=S.unions <$> mapM (foldM leaf start) bs
  leaf :: S.IntSet -> A.Stmt op -> State (Int,[(S.IntSet,A.Stmt op)]) S.IntSet
  leaf start (A.ParLet bs)=parallel start bs
  leaf start s=state(\(i,rev)->(S.singleton i,(i+1,(start,s):rev)))
