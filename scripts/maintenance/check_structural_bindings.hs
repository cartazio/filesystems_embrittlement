{-# LANGUAGE OrPatterns #-}
-- Author: Carter Schonwald.
module Main (main) where
import LocalCPS
import qualified LocalANF as A
import CPSDeadSlots (greedySlots)
import CPSIndex (indexJumps)
import qualified CPSMachine as K
import CPSStateKey (controlKey)
import Data.Either (isLeft)
import qualified Data.Map.Strict as M
import Control.Monad (unless)

data Op = Add deriving (Eq,Show)

domain :: K.Domain (Either String) Op Integer ()
domain=K.Domain
  { K.literal= \lit->case lit of
      K.IntegerLiteral _ n->Right n
      (K.NullLiteral {}; K.AddressLiteral {}; K.UnitLiteral)->Left "unexpected literal"
  , K.coerce= \_ n->Right n
  , K.operation= \_ _ Add args s->case args of
      [a,b]->Right(a+b,s)
      ([]; [_]; _:_:_:_)->Left "addition arity"
  , K.condition= \_ n s->Right(n/=0,s)
  , K.selection= \_ _ _ _->Left "unexpected switch"
  , K.chooseOperand= \_ _ _->Left "unexpected operand choice"
  , K.global= \_ _ _ _ s->Right(K.Expand,s)
  }

execute :: [Function Op] -> Integer -> Either String (Integer,[Int])
execute fs n=do
  p<-either (Left . show) Right(K.program fs)
  drive p (100::Int) [] (K.start (A.External "probe") [n],())
  where
    drive _ 0 _ _=Left "bound reached"
    drive p fuel sizes config@(control,())=case control of
      K.Finished result->Right(result,reverse sizes)
      (K.Running {}; K.Calling {})->do
        let size=case control of
              K.Running _ env _->M.size env
              (K.Calling {}; K.Finished {})->0
        next<-K.step domain p config >>= either (Left . show) Right
        drive p (fuel-1) (size:sizes) next

main :: IO ()
main=do
  let d=DataType(A.Bits 32)
      v=A.V
      a=Var . v
      slot i=Live(Bind(v i)d)
      original=[Function(A.External "probe")[Bind(v 0)d,Bind(v 1)(Entry[d])]
        (Block [TupleLet(map slot [2..6])(Split(a 0)),
                Let(A.Bind(v 7)(A.Bits 32)) Add [a 2,a 4],
                TupleLet [] (Drop[a 3,a 5,a 6])]
               (Jump(A.SiteNo 0)(a 1)[a 7]))]
      expected=[Function(A.External "probe")[Bind(v 0)d,Bind(v 1)(Entry[d])]
        (Block [TupleLet[slot 2,Dead d,slot 4,Dead d,Dead d](Split(a 0)),
                Let(A.Bind(v 7)(A.Bits 32)) Add [a 2,a 4]]
               (Jump(A.SiteNo 0)(a 1)[a 7]))]
      actual=greedySlots original
      check label ok=unless ok(fail label)
  check "greedy live/dead/live/dead/dead packet" (actual==expected)
  check "greedy idempotence" (greedySlots actual==actual)
  _<-either fail pure(indexJumps actual)
  (before,beforeSizes)<-either fail pure(execute original 11)
  (after,afterSizes)<-either fail pure(execute actual 11)
  check "same observed answer" (before==22 && after==before)
  check "dead slots are not environment bindings" (maximum afterSizes<maximum beforeSizes)
  -- Dead outputs preserve information about position, but do not introduce a
  -- variable which later code can access.
  let malformed=[Function(A.External "bad")[Bind(v 0)d,Bind(v 1)(Entry[d])]
        (Block[TupleLet[Dead d](Split(a 0))](Jump(A.SiteNo 0)(a 1)[a 2]))] :: [Function Op]
      probe body=[Function(A.External "probe")[Bind(v 0)d,Bind(v 1)(Entry[d])] body]
      ret=Jump(A.SiteNo 0)(a 1)[a 0]
      staleTuple=probe(Block[TupleLet[slot 2](Split(a 0))] ret)
      staleExit=probe(Block[] (BindExit [] (Drop[a 0]) ret))
      label=A.Label "resume"
      selected=Select(a 0)label
      staleRecord=[Function(A.External "record")[Bind(v 0)(Record(M.singleton label []))]
        (Block[] (BindExit [] (Drop[selected]) (Jump(A.SiteNo 0)selected [])))]

  -- After entry, If and BindExit, only the return continuation remains.
  -- The residual jumps differ even though the guard no longer distinguishes them.
  let arm i n=BindExit [] (Drop[a 0]) (Jump(A.SiteNo i)(a 1)[Scalar(A.BitLit 32 n)])
  p<-either (fail . show) pure(K.program(probe(Block[] (If(a 0)(arm 0 11)(arm 1 22)))))
  let advance config=K.step domain p config >>= either (Left . show) Right
      residual n=do
        (c,())<-advance (K.start (A.External "probe") [n],()) >>= advance >>= advance
        case c of
          K.Running _ env body | env==M.singleton (v 1) K.Halt -> Right(body,controlKey id c)
          _->Left("unexpected residual control: "++show c)
  (yes,yesKey)<-either fail pure(residual 1)
  (no,noKey)<-either fail pure(residual 0)
  let failures=[label' | (label',ok)<-
        [("dead result cannot be referenced",isLeft(indexJumps malformed)),
         ("TupleLet consumed input still in scope",isLeft(indexJumps staleTuple)),
         ("BindExit consumed input still in scope",isLeft(indexJumps staleExit)),
         ("Select consumed root still in scope",isLeft(indexJumps staleRecord)),
         ("opposite arms reached the same exit",yes/=no),
         ("residual exits have equal control keys",yesKey/=noKey)],not ok]
  check (unlines failures) (null failures)
  -- A capture is an outer use. One arm needs slot 3; dropping it in the
  -- other arm still matters. Only slot 4 can disappear from both packets.
  let resume=Field [Bind(v 7)(Entry[d])] (Block [] (Jump(A.SiteNo 0)(a 7)[a 6]))
      closure=Define(Group (v 5) (M.singleton (v 6) (d,a 2)) M.empty (M.singleton label resume))
      fork :: Slot -> [Atom] -> [Function Op]
      fork lastSlot extra=probe(Block
        [TupleLet [slot 2,slot 3,lastSlot] (Split(Scalar(A.BitLit 32 8))),closure]
        (If (a 0)
          (BindExit [] (Drop(a 0:extra)) (Jump(A.SiteNo 1)(a 1)[a 3]))
          (BindExit [] (Drop(a 3:a 0:extra)) (Jump(A.SiteNo 2)(Select(a 5)label)[a 1]))))
      source=fork (slot 4) [a 4]
      reduced=greedySlots source
  check "only remove drops of erased structural binders" (reduced==fork (Dead d) [])
  mapM_ (\n->do
    x<-either fail pure(execute source n)
    y<-either fail pure(execute reduced n)
    check "both branches retain their result" (fst x==8 && fst y==8)) [0,1]
  putStrLn("structural result: "++show after++"; maximum bound values "++show(maximum beforeSizes,maximum afterSizes))
  putStrLn "greedy positional slots, idempotence, checked scope, and execution agreement passed"
