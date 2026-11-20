-- Author: Carter Schonwald. Resolve fields by their declaration, not their spelling.
module Main (main) where
import qualified CRecordLayout as R
import CData (FieldPath(..), FieldStep(..))
import CFrontend (Op(..), reify, functionSignatures)
import qualified Language.C as C
import qualified LocalANF as A
import qualified LocalCPS as J
import Control.Monad (unless)
import qualified Data.Map.Strict as M
import Data.Foldable (toList)
import System.Environment (getArgs)

main :: IO ()
main = do
  [file,helper,triple] <- getArgs
  (u,layout) <- R.loadLayoutUnit helper triple "field-origins" file
  fs <- either fail pure (reify [u])
  sigs <- either fail pure (functionSignatures [u])
  js <- either fail pure (J.normalize sigs fs)
  let fields ops = [(fieldUnit p, toList (fieldSteps p), fieldSpelling p, width (bitWidthExpression p))
                   | Member p <- ops]
      width Nothing = Nothing
      width (Just (C.CConst (C.CIntConst k _))) = Just (C.getCInteger k)
      width _ = error "fixture expects a literal width"
      direct = M.fromList [(n,fields (toList f)) | f@(A.Function n _ _ _) <- fs]
      jumps  = M.fromList [(n,fields (toList f)) | f@(J.Function n _ _) <- js]
      get n = M.lookup (A.External n) direct
  unless (direct == jumps && get "promoted" == get "same_outer")
    (fail "field identity changed under lowering or lexical shadowing")
  case (get "promoted",get "shadowed") of
    (Just [("field-origins",[FieldStep outer 1,FieldStep inner 0],"a",Just 3)],
     Just [("field-origins",[FieldStep shadow 0],"a",Nothing)])
       | outer /= inner && shadow /= outer && shadow /= inner -> pure ()
    _ -> fail ("unexpected declaration paths: " ++ show direct)
  let expect n want = case [p | f@(A.Function name _ _ _) <- fs, name == A.External n,
                                Member p <- toList f] of
        [p] -> case R.view layout p of
          Right got | got == want -> pure ()
          actual -> fail (show (n,want,actual))
        _ -> fail ("expected one member use in " ++ n)
  expect "promoted" (R.View 8 4 32 4 4 (Just 3))
  expect "unaligned_member" (R.View 5 1 8 4 4 Nothing)
  expect "shadowed" (R.View 4 4 0 4 4 Nothing)
  case R.target layout of
    "x86_64-unknown-linux-gnu" -> expect "scaled" (R.View 16 8 64 8 8 Nothing)
    "i386-unknown-linux-gnu" -> expect "scaled" (R.View 8 4 32 4 4 Nothing)
    other -> fail ("unexpected fixture target " ++ other)
  putStrLn ("layout verified: " ++ R.target layout)
  putStrLn "field origins: promoted path, bit width and shadowed declaration preserved in both forms"
