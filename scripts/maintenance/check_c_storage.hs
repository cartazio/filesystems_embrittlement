-- Author: Carter Schonwald. Emit both IR observations, without blessing either.
module Main where
import qualified CRecordLayout as R
import qualified CByteFlow as Bytes
import qualified CObjectBytes as O
import qualified Data.ByteString as B
import CFrontend
import CFlow
import LocalANF
import LocalANFIndex
import qualified LocalCPS as CPS
import CPSIndex (indexJumps)
import qualified CPSFlow
import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified LocalANF as A
import System.Environment (getArgs)

main :: IO ()
main=do
  [path,helper]<-getArgs
  (u,layout)<-R.loadLayoutUnit helper "x86_64-linux-gnu" path path
  op<-either fail pure(Bytes.operations layout)
  (fs,open)<-either fail pure(reify [u] >>= indexCallers)
  unless(null open)(fail "unresolved field calls")
  sigs<-either fail pure(functionSignatures [u])
  (cps,_)<-either fail pure(CPS.normalize sigs fs >>= indexJumps)
  let external s _ _ _=Left ("unexpected external "++show s)
      checkFault msg verdict=case verdict of
        Left diagnostic | msg `isInfixOf` diagnostic -> pure ()
        _ -> fail ("missing expected refusal: "++msg)
      addressThenWord invoke base h=invoke concreteBranch 1024 (External "packed_address") [ObjectRef base] h
          (\ptr h' -> invoke concreteBranch 1024 (External "word_at") [ptr] h' (\v _->Right v))
  unless (null [() | A.Function (External "packed_address") _ _ _ <- fs]) $ do
    (base,h)<-either fail pure(O.allocate 4 (B.replicate 5 0) O.empty)
    (tiny,h')<-either fail pure(O.allocate 4 (B.singleton 0) h)
    mapM_ (\invoke->do
      checkFault "insufficient pointer alignment" (addressThenWord invoke base h)
      checkFault "out of bounds" (invoke concreteBranch 1024 (External "word_at") [ObjectRef tiny] h' (\v _->Right v)))
      [runWith op external fs,CPSFlow.runWith op external cps]
  let agree paths=do
        xs<-sequence paths
        case xs of
          x:rest | all (==x) rest -> Right x
          _ -> Left ("non-singleton storage observation: "++show xs)
      result (B _ _ (Just n)) _=Right(show n)
      result v _=Left("not a concrete scalar: "++show v)
      one [name,input]=do
        let x=read input
            initial=if name=="tag_shadow" then x else 0
            (n,align)=if name=="packed_direct" then (5,1) else (4,4)
            bytes=B.pack [fromInteger (initial `div` (256^i)) | i<-[0::Int ..n-1]]
        (base,heap)<-either fail pure(O.allocate align bytes O.empty)
        let args=ObjectRef base : [value 32 x | name/="tag_shadow"]
        a<-either fail pure(runWithOrder agree op external fs concreteBranch 256(External name)args heap result)
        b<-either fail pure(CPSFlow.runWithOrder agree op external cps concreteBranch 1024(External name)args heap result)
        putStrLn(unwords[a,b])
      one _=fail "expected function and input"
  getContents >>= mapM_ (one . words) . lines
