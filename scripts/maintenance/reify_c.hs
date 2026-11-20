-- Author: Carter Schonwald
module Main where
import CNames
import CFrontend
import LocalANF
import LocalANFIndex
import CFlow
import CPretty
import qualified LocalCPS as CPS
import CPSIndex (indexJumps)
import qualified CPSFlow
import qualified CPSPretty
import Control.Monad (unless)
import qualified Data.Map.Strict as M
import qualified Text.PrettyPrint as D
import System.Environment (getArgs)
main :: IO ()
main=do
  rawArgs<-getArgs
  let (cpsMode,args)=case rawArgs of "--cps":rest->(True,rest); _->(False,rawArgs)
  let (mode,ps)=case args of
        "--observer-smt":path:rest->(Left path,rest)
        "--function":name:rest->(Right(Just name),rest)
        "--dump":rest->(Right Nothing,rest)
        _->(Right Nothing,args)
  unless(not(null ps))(fail "usage: reify_c [--dump | --function name | --observer-smt output] inputs.i")
  us<-mapM(\p->loadUnit p p)ps
  (source,hints)<-either fail pure(reifyNamed us)
  (fs,open)<-either fail pure(indexCallers source)
  unless(null open)(fail("unresolved field calls: "++show open))
  if cpsMode then do
    sigs<-either fail pure(functionSignatures us)
    (cps,names)<-either fail pure(CPS.normalizeNamed hints sigs fs)
    (normalized,unresolved)<-either fail pure(indexJumps cps)
    case mode of
      Left path->either fail (writeFile path)(observerQueriesWith(CPSFlow.run normalized symbolicBranch))
      Right selected->do
        let chosen=case selected of Nothing->normalized; Just name->filter(matchesCPS name)normalized
        unless(not(null chosen))(fail "no matching CPS function")
        putStrLn("// Unresolved value-target jumps across the input program: "++show(length unresolved))
        either fail putStr(CPSPretty.renderProgram 100 (D.text . CPretty.primitive) names chosen)
  else case mode of
    Left path->do
      mapM_ printFunction fs
      smt<-either fail pure(observerQueries fs)
      writeFile path smt
    Right selected->do
      let chosen=case selected of Nothing->fs; Just name->filter(matches name)fs
      unless(not(null chosen))(fail "no matching function")
      putStr(renderProgram chosen)
  where
    matchesCPS name(CPS.Function s _ _)=case s of External n->n==name; Internal _ n->n==name
    matches name(Function s _ _ _)=case s of External n->n==name; Internal _ n->n==name
    printFunction(Function s _ _ (Block ss _)) =
      putStrLn(show s++": "++show(sum[M.size(fields g) | Define g<-ss])++" fields")
