-- Author: Carter Schonwald. Query constructors live in ErrseqScenarios.hs.
module Main where
import CNames
import CFrontend
import LocalANFIndex
import qualified LocalCPS as CPS
import CPSIndex (indexJumps)
import qualified CPSFlow
import qualified CFlow
import CScenario
import ErrseqScenarios
import qualified Data.Map.Strict as M
import System.Environment (getArgs)
import System.FilePath ((</>))
import Control.Monad (unless)

main :: IO ()
main=do
  args<-getArgs
  case args of
    mode:out:paths | not(null paths)->do
      us<-mapM(\p->loadUnit p p)paths
      (anf,open)<-either fail pure(reify us >>= indexCallers)
      unless(null open)(fail "open source field calls")
      sigs<-either fail pure(functionSignatures us)
      (cps,_)<-either fail pure(CPS.normalize sigs anf >>= indexJumps)
      let direct=Runner(CFlow.run anf); jumped=Runner(CPSFlow.run cps)
          runScenario name err=do
            (s,_)<-choose name
            let assignments=M.singleton "error" err
                projection=ConcreteTrace traceCells
            a<-either fail pure(evaluate sigs direct 512 s assignments projection)
            b<-either fail pure(evaluate sigs jumped 2048 s assignments projection)
            unless(a==b)(fail("direct/CPS trace disagreement in "++name))
            putStr b
      case mode of
        "--emit"->mapM_(\(name,s,qs)->do
          a<-either fail pure(emitSMT sigs direct 512 s qs)
          b<-either fail pure(emitSMT sigs jumped 2048 s qs)
          writeFile(out</>name++".direct.smt2")a
          writeFile(out</>name++".cps.smt2")b)scenarios
        "--trace"->do
          input<-getContents
          mapM_(\row->case words row of
            [name,err]->runScenario name(read err)
            _->fail "expected scenario name and error bit pattern")(lines input)
        "--step"->do
          input<-getContents
          mapM_(\row->case words row of
            [action,wb,ca,cb,flags]->do
              s<-either fail pure(transitionScenario action(map read[wb,ca,cb,flags]))
              let projection=ConcreteValues(Result "result":map Cell traceCells)
              a<-either fail pure(evaluate sigs direct 512 s M.empty projection)
              b<-either fail pure(evaluate sigs jumped 2048 s M.empty projection)
              unless(a==b)(fail("direct/CPS transition disagreement: "++row))
              putStrLn b
            _->fail "expected action wb cursorA cursorB flags")(lines input)
        _->fail "unknown query mode"
    _->fail "usage: query_c --emit output-directory|--trace unused inputs.i"
  where
    choose name=case [(s,qs) | (n,s,qs)<-scenarios,n==name]of
      [x]->pure x
      _->fail("unknown scenario: "++name)
