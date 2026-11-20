-- Author: Carter Schonwald. Scenario API refusals and symbolic/concrete separation.
module Main where
import CNames
import CFrontend
import qualified CFlow
import LocalANF (Symbol(..))
import LocalANFIndex
import qualified LocalCPS as CPS
import CPSIndex (indexJumps)
import qualified CPSFlow
import CScenario
import qualified Data.Map.Strict as M
import Data.Either (isLeft)
import Control.Monad (unless)
import System.Environment (getArgs)

main :: IO ()
main=do
  [source,destination]<-getArgs
  u<-loadUnit source source
  (anf,_)<-either fail pure(reify[u] >>= indexCallers)
  sigs<-either fail pure(functionSignatures[u])
  (cps,_)<-either fail pure(CPS.normalize sigs anf >>= indexJumps)
  let s=Scenario[("p",32)][][Call "answer"(External "choose")[Input "p"]][]
      project=ConcreteValues[Result "answer"]
      check label condition=unless condition(fail label)
  mapM_(\invoke->do
    let run scenario assignments=evaluate sigs invoke 512 scenario assignments
    check "symbolic input escaped into concrete values"(isLeft(run s M.empty project))
    check "symbolic input escaped into concrete trace"(isLeft(run s M.empty(ConcreteTrace [])))
    check "concrete result"(run s(M.singleton "p" 1)project==Right "32:5")
    check "unknown input accepted"(isLeft(run s(M.fromList[("p",1),("extra",0)])project))
    check "duplicate inputs accepted"(isLeft(run(s {inputs=[("p",32),("p",8)]})M.empty(Demand(All[]))))
    check "width mismatch accepted"(isLeft(run(s {inputs=[("p",8)]})(M.singleton "p" 1)project))
    check "predicate width coercion"(isLeft(run s M.empty(Demand(Equal(Word 32 1)(Word 64 1)))))
    check "duplicate result names accepted"(isLeft(run(s {steps=steps s++steps s})(M.singleton "p" 1)project))
    ) [Runner(CFlow.run anf),Runner(CPSFlow.run cps)]
  term<-either fail pure(evaluate sigs(Runner(CPSFlow.run cps))512 s M.empty(Observe 32(Result "answer")))
  writeFile destination(unlines["(set-logic QF_BV)","(declare-const input_p (_ BitVec 32))",
    "(assert (distinct "++term++" (ite (= input_p #x00000000) #x00000007 #x00000005)))","(check-sat)"])
  putStrLn "PASS: concrete projections require assignments; names, widths, and symbolic observation checked"
