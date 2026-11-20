-- Author: Carter Schonwald. Generic concrete runner and explicit refusal test.
module Main where
import CNames
import CFrontend
import CFlow
import LocalANF
import LocalANFIndex
import qualified LocalCPS as CPS
import CPSIndex (indexJumps)
import qualified CPSFlow
import qualified Data.Map.Strict as M
import Data.List (isInfixOf)
import Control.Monad (unless)
import System.Environment (getArgs)

main :: IO ()
main=do
  args<-getArgs
  case args of
    ["--reject-union",path]->do
      u<-loadUnit path path
      case reify [u] of
        Left msg | isInfixOf "union storage view not implemented" msg -> putStrLn msg
        Left msg->fail("unexpected rejection: "++msg)
        Right _->fail "union accepted without storage semantics"
    [path]->do
      u<-loadUnit path path
      (fs,open)<-either fail pure(reify [u] >>= indexCallers)
      unless(null open)(fail "unresolved field calls")
      sigs<-either fail pure(functionSignatures [u])
      (cps,_)<-either fail pure(CPS.normalize sigs fs >>= indexJumps)
      let groups name=[g | Function (External n) _ _ (Block ss _) <- fs,n==name,Define g<-ss]
      case groups "straight_line" of
        [g]->unless(M.size(fields g)==1)(fail "straight line split across fields")
        _->fail "missing straight-line group"
      case groups "merge" of
        [g]->do
          unless(M.size(fields g)==4)(fail "diamond did not produce four blocks")
          unless(length(filter ((==2) . length)(M.elems(callers(header g))))==1)
            (fail "diamond lost shared entry with two callers")
        _->fail "missing diamond group"
      input<-getContents
      mapM_ (one fs cps . words)(lines input)
    _->fail "usage: check_c_scalars [--reject-union] input.i"
  where
    one fs cps (name:args)=do
      vs<-either fail pure(values args)
      let h=M.fromList[(show(External name'),value width 0) | (name',width)<-[("cell",8),("picks",32),("picked_cell",32)]]
          result (B w _ (Just n)) _=Right(unwords[show w,show n])
          result v _=Left("not a concrete scalar: "++show v)
      direct<-either fail pure(run fs concreteBranch 256(External name)vs h result)
      jumped<-either fail pure(CPSFlow.run cps concreteBranch 1024(External name)vs h result)
      unless(direct==jumped)(fail("CPS disagreement: "++name++" "++direct++" /= "++jumped))
      putStrLn jumped
    one _ _ _=fail "empty case"
    values []=Right []
    values (w:n:rest)=(value(read w)(read n):) <$> values rest
    values _=Left "argument needs width and value"
