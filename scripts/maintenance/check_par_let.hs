-- Author: Carter Schonwald. Source -> checked ANF -> effectful schedules.
module Main where
import CNames (loadUnit)
import CFrontend (reify,functionSignatures)
import qualified CFrontend as F
import qualified LocalCPS as L
import qualified CPSFlow as J
import CPSIndex (indexJumps)
import qualified CFlow as C
import LocalANF
import LocalANFIndex (indexCallers)
import Control.Monad (unless)
import Data.Either (isLeft)
import Data.List (permutations,sort)
import qualified Data.Set as S
import qualified Data.Map.Strict as M
import System.Environment (getArgs)

-- Append the event digit to shared state so independent lanes cannot be
-- interpreted in separate heaps and their observations unioned afterwards.
witness :: Integer -> C.Boundary (S.Set Integer)
witness expectedSecond (External name) args heap k = do
  digit<-case (name,args) of
    ("a",[])->Right 1
    ("b",[])->Right 2
    ("c",[])->Right 3
    ("stamp",[C.B _ _ (Just v)]) | v==1 || v==2 -> Right v
    ("pack",[C.B _ _ (Just x),C.B _ _ (Just y)]) | sort [x,y]==[1,2] -> Right 9
    ("sink",[C.B _ _ (Just 1),C.B _ _ (Just v)]) | v==expectedSecond -> Right 9
    _->Left("wrong positional arguments: "++show(name,args))
  case M.lookup "trace" heap of
    Just(C.B _ _ (Just n))->do
      let answer=case (name,args) of
            ("stamp",_)->if n==0 then 1 else 2
            ("pack",[C.B _ _ (Just x),C.B _ _ (Just y)])->10*x+y
            _->digit
      k (C.value 32 answer)(M.insert "trace"(C.value 64 (10*n+digit))heap)
    _->Left "missing trace"
witness _ s _ _ _=Left(show s)

main :: IO ()
main=do
  [path]<-getArgs
  u<-loadUnit path path
  (fs,_)<-either fail pure(reify [u] >>= indexCallers)
  signatures<-either fail pure(functionSignatures [u])
  (jumped,_)<-either fail pure(L.normalize signatures fs >>= indexJumps)
  let check label ok=unless ok(fail label)
      initial=M.singleton "trace"(C.value 64 0)
      finish name (C.B _ _ (Just result)) h=case M.lookup "trace" h of
        Just(C.B _ _ (Just n))
          | name=="value_order" && ((n,result)==(129,12) || (n,result)==(219,21))->Right(S.singleton n)
          | name/="value_order" && result==9->Right(S.singleton n)
          | otherwise->Left("wrong result for execution: "++show(name,n,result))
        _->Left "missing trace result"
      finish _ r _=Left("lost call result: "++show r)
      observe name=witness (if name=="nested" then 5 else 2)
      execute choice name=C.runWithOrder choice C.primitive (observe name) fs C.concreteBranch
        128(External name)[] initial (finish name)
      allOrders alternatives=S.unions <$> sequence alternatives
      run name expected=do
        xs<-either fail pure(execute allOrders name)
        ys<-either fail pure(J.runWithOrder allOrders C.primitive (observe name) jumped C.concreteBranch
          1024(External name)[] initial (finish name))
        check ("jump/direct legal outputs differ: "++name) (ys==xs)
        check (name++": "++show xs) (xs==S.fromList expected)
        putStrLn(name++": "++show(S.toAscList xs))
  run "value_order" [129,219]
  run "pair" [129,219]
  run "nested" [foldl (\n d->10*n+d) 0 (ds++[9]) | ds<-permutations[1,2,3]]
  run "repeat" [p*1000+q | p<-[129,219],q<-[129,219]]
  -- Compare the entire chosen observation, not just the result count.
  -- Distinct, non-aliasing scalar cells; this is not a byte-memory model.
  let cell=show . External
      blank=M.fromList[(cell n,C.value 32 0) | n<-["group_x","group_y"]]
      noExternal s _ _ _=Left("unexpected external in group example: "++show s)
      number (C.B _ _ (Just n))=Right n
      number v=Left("non-concrete group observation: "++show v)
      observed v h=do
        r<-number v
        let readCell n=maybe (Left("lost cell "++n)) number(M.lookup(cell n)h)
        x<-readCell "group_x"; y<-readCell "group_y"
        pure(S.singleton(r,x,y))
      checkChoice label choice (name,expected)=do
        d<-either fail pure(C.runWithOrder choice C.primitive noExternal fs
             C.concreteBranch 128(External name)[] blank observed)
        j<-either fail pure(J.runWithOrder choice C.primitive noExternal jumped
             C.concreteBranch 1024(External name)[] blank observed)
        check (label++" "++name++": direct="++show d++", jumps="++show j) (d==S.fromList expected && j==d)
        putStrLn(label++" "++name++" (result,x,y): "++show(S.toAscList d))
      first (x:_)=x
      first []=Left "empty schedule choice"
  mapM_ (checkChoice "all" allOrders) [("group_ab",[(24,1,1)]), ("group_ac",[(16,1,0)]),
                    ("group_bc",[(8,0,1)]),
                    ("group_abc",[(24,1,1),(25,1,1)]),
                    ("group_middle",[(r,1,1) | r<-[0..3]]),
                    ("assignment_order",[(7,6,7),(7,9,7)]),
                    ("compound_order",[(7,6,7),(7,9,7)])]
  checkChoice "first-ready" first ("group_middle",[(1,1,1)])
  checkChoice "last-ready" (first . reverse) ("group_middle",[(2,1,1)])
  -- Record the actual marked primitive accesses, not the scheduler's choices.
  let vx=cell "volatile_x"; vy=cell "volatile_y"
      marked op vs (h,events)=do
        (v,h')<-C.primitive op vs h
        let access=case op of
              F.Load _ F.VolatileAccess -> Just "read"
              F.Store _ F.VolatileAccess -> Just "write"
              F.Load {} -> Just "unexpected load mode"
              F.Store {} -> Just "unexpected store mode"
              F.AtomicModify {} -> Just "unexpected RMW"
              F.Uninitialized {} -> Nothing
              F.Automatic {} -> Nothing
              F.Unary {} -> Nothing
              F.Binary {} -> Nothing
              F.Convert {} -> Nothing
              F.Member {} -> Nothing
              F.AddressMember {} -> Nothing
        ev<-case access of
          Nothing->pure events
          Just kind->case vs of
            C.P p:_ | p==vx ->pure ((kind++" x"):events)
                    | p==vy ->pure ((kind++" y"):events)
            _->Left("unexpected marked address: "++show vs)
        pure(v,(h',ev))
      start=(M.fromList[(vx,C.value 32 2),(vy,C.value 32 5)],[])
      done r (h,events)=do
        result<-number r
        x<-maybe (Left "missing volatile_x") number(M.lookup vx h)
        y<-maybe (Left "missing volatile_y") number(M.lookup vy h)
        pure(S.singleton(reverse events,result,x,y))
      runVol evaluator fuel=evaluator fuel (External "volatile_compound") [] start done
      want=S.fromList[(reads'++["write x"],7,7,5) | reads'<-permutations["read x","read y"]]
  direct<-either fail pure(runVol (C.runWithOrder allOrders marked noExternal fs C.concreteBranch) 128)
  lowered<-either fail pure(runVol (J.runWithOrder allOrders marked noExternal jumped C.concreteBranch) 1024)
  check ("volatile compound: "++show(direct,lowered,want)) (direct==want && lowered==want)
  putStrLn("volatile_compound (events,result,x,y): "++show(S.toAscList direct))
  let b=Bind(V 0)(Bits 32)
      ill=Function(External "ill")[](Bits 32)
          (Block[ParLet[[Let b(Prim () [])],[Do(Prim () [Var(V 0)])]]](Ret(Just(Var(V 0)))))
  check "sibling binder leaked" (isLeft(indexCallers [ill]))
  check "sequential interpreter hid ambiguity" (isLeft(C.runWith C.primitive (observe "pair")
    fs C.concreteBranch 128(External "pair")[] initial (finish "pair")))
  check "jump interpreter hid ambiguity" (isLeft(J.runWith C.primitive (observe "pair")
    jumped C.concreteBranch 1024(External "pair")[] initial (finish "pair")))
