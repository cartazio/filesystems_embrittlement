-- Author: Carter Schonwald
module Main where
import Control.Monad (unless)
import qualified Data.Map.Strict as M
import CNames
import CFrontend
import CFlow
import LocalANF
import LocalANFIndex
import qualified LocalCPS as CPS
import CPSIndex (indexJumps)
import qualified CPSFlow
import System.Environment (getArgs)

row :: [Function Op] -> [CPS.Function Op] -> Integer -> Integer -> Either String String
row fs cps wb cursor = do
  let h=M.fromList[("file.f_wb_err",value 32 cursor),("file.f_mapping",P "mapping"),
                   ("mapping.wb_err",value 32 wb),("mapping.flags",value 64 3)]
      source=run fs concreteBranch 256 (External "file_check_and_advance_wb_err")[P "file"]
      normalized=CPSFlow.run cps concreteBranch 1024 (External "file_check_and_advance_wb_err")[P "file"]
      number (B _ _ (Just x))=Right(show x)
      number x=Left("not concrete: "++show x)
      evaluate obs=obs h $ \a h1->obs h1 $ \b h2->do
        rest<-mapM (\n->maybe(Left("missing "++n))Right(M.lookup n h2))
                    ["mapping.wb_err","file.f_wb_err","mapping.flags"]
        unwords <$> mapM number ([a,b]++rest)
  direct<-evaluate source
  jumped<-evaluate normalized
  unless(direct==jumped)(Left("CPS observer disagreement: "++direct++" /= "++jumped))
  pure jumped

main :: IO ()
main=do
  paths<-getArgs
  us<-mapM(\p->loadUnit p p)paths
  (fs,open)<-either fail pure(reify us >>= indexCallers)
  unless(null open)(fail "open field calls")
  sigs<-either fail pure(functionSignatures us)
  (cps,_)<-either fail pure(CPS.normalize sigs fs >>= indexJumps)
  input<-getContents
  mapM_ (\line->case words line of
      [a,b]->either fail putStrLn(row fs cps (read a)(read b))
      _->fail "two unsigned integers expected") (lines input)
