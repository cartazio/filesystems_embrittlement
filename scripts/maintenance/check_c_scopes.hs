-- Author: Carter Schonwald
module Main where
import CNames
import CFrontend
import CFlow
import CData
import LocalANF
import LocalANFIndex
import qualified Data.Map.Strict as M
import System.Environment (getArgs)
import Control.Monad (unless)

main :: IO ()
main=do
  [a,b,dat]<-getArgs
  ua<-loadUnit "a.c" a; ub<-loadUnit "b.c" b; ud<-loadUnit "data.c" dat
  (fs,opens)<-either fail pure(reify[ua,ub] >>= indexCallers)
  unless(null opens)(fail "unresolved calls")
  let heap=M.singleton(show(External "shared"))(value 32 7)
      result(B _ _ (Just n))_=Right(show n)
      result v _=Left("unexpected result "++show v)
      invoke name args=run fs concreteBranch 256(External name)args heap result
  sequence_[do
    actual<-either fail pure(invoke name args)
    unless(actual==expected)(fail(name++": "++actual++" /= "++expected))
    putStrLn(name++" = "++actual)
    | (name,args,expected)<-[("from_a",[],"18"),("from_b",[],"20"),
                            ("after_block",[],"7"),("shadow_parameter",[value 32 17],"17")]]
  ss<-either fail pure(shapes ud)
  unless(length ss==4)(fail "type shape count")
  mapM_ print ss
  putStrLn "PASS: file-local functions, external shared object, block and parameter shadowing; struct/union/enum declarations retained"
