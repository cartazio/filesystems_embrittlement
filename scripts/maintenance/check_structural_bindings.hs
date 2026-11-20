{-# LANGUAGE OrPatterns #-}
-- Author: Carter Schonwald.
module Main (main) where
import LocalCPS
import qualified LocalANF as A
import CPSDeadSlots (greedySlots)
import CPSIndex (indexJumps)
import qualified CPSMachine as K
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
  check "dead result cannot be referenced" (case indexJumps malformed of Left _->True; Right _->False)
  putStrLn("structural result: "++show after++"; maximum bound values "++show(maximum beforeSizes,maximum afterSizes))
  putStrLn "greedy positional slots, idempotence, checked scope, and execution agreement passed"
