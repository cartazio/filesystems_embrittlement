-- Author: Carter Schonwald. Check the public construction boundary without executing any branch.
module Main (main) where

import Control.Monad (forM_, unless)
import Data.Bifunctor (first)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as M
import qualified Data.IntSet as S
import qualified CPSMachine as Machine
import CPSIndex (indexJumps)
import qualified LocalANF as A
import LocalCPS
import qualified ParLet as P

main :: IO ()
main = do
  let d = DataType (A.Bits 32)
      unary = Entry [d]
  p <- either fail pure (P.plan [P.Operand mempty [] d] [0])
  chain <- either fail pure (P.plan [P.Operand mempty [] unary,P.Operand (S.singleton 0) [0] d] [1,0])
  let k = A.V 0
      n = Scalar (A.BitLit 32 1)
      jump = Jump (A.SiteNo 0)
      opaque = Global (A.External "opaque")
      raw params stmts ex = [Function (A.External "probe") params (Block stmts ex)] :: [Function ()]
      viaK = raw [Bind k unary] []
      viaPlan producer join = raw [Bind k producer, Bind (A.V 1) join] []
                                  (jump (ParEntry p) [Var k, Var (A.V 1)])
      wired second join = raw [Bind k (Entry [Entry [unary]]),Bind (A.V 1) second,Bind (A.V 2) join]
                              [] (jump (ParEntry chain) (map (Var . A.V) [0,1,2]))
      label = A.Label "entry"
      group caps = Group (A.V 1) caps M.empty
                    (M.singleton label (Field [Bind (A.V 2) d] (Block [] (jump opaque []))))
      field = Select (Var (A.V 1)) label
      named = A.External "callee"
      callee = Function named [Bind (A.V 3) unary] (Block [] (jump (Var (A.V 3)) [n]))
      cases =
        [ ("positional dead slots", Nothing,
            raw [Bind k unary, Bind (A.V 8) d]
              [TupleLet [Live(Bind(A.V 9)d),Dead d,Live(Bind(A.V 10)d),Dead d,Dead d] (Split(Var(A.V 8))),
               TupleLet [] (Drop[Var(A.V 10)])]
              (jump (Var k) [Var(A.V 9)]))
        , ("dead slot kind checked", Just "structural result",
            raw [Bind k unary] [TupleLet [Dead d] (Split(Var k))] (jump (Var k) [n]))
        , ("drop has no result", Just "structural result arity",
            raw [Bind k unary] [TupleLet [Dead unary] (Drop[Var k])] (jump opaque []))
        , ("branch-local structural binding", Nothing,
            viaK (If n (BindExit [Live(Bind(A.V 9)unary)] (Split(Var k))
                       (Jump(A.SiteNo 1)(Var(A.V 9))[n])) (jump (Var k)[n])))
        , ("declared unary", Nothing, viaK (jump (Var k) [n]))
        , ("missing argument", Just "expected 1 arguments, got 0", viaK (jump (Var k) []))
        , ("untaken branch", Just "expected 1 arguments, got 0",
           viaK (If n (Jump (A.SiteNo 1) (Var k) [n]) (jump (Var k) [])))
        , ("known global", Nothing, callee : viaK (jump (Global named) [Var k]))
        , ("datum as continuation", Just "expected Code", callee : viaK (jump (Global named) [n]))
        , ("open global", Nothing, raw [] [] (jump opaque [n,n]))
        , ("record field", Nothing, raw [] [Define (group M.empty)] (jump field [n]))
        , ("field arity", Just "expected 1 arguments, got 0",
           raw [] [Define (group M.empty)] (jump field []))
        , ("false capture signature", Just "capture", raw [Bind k unary]
           [Define (group (M.singleton (A.V 4) (Entry [], Var k)))] (jump field [n]))
        , ("par-let dispatcher", Nothing, viaPlan (Entry [unary]) unary)
        , ("producer cannot receive resume", Just "expected Code", viaPlan unary unary)
        , ("join treats datum as callable", Just "expected Code", viaPlan (Entry [unary]) (Entry [unary]))
        , ("producer returns wrong kind", Just "expected Code", viaPlan (Entry [Entry [unary]]) unary)
        , ("wired predecessor and reordered join", Nothing, wired (Entry [unary,unary]) (Entry [d,unary]))
        , ("predecessor called as data", Just "expected Code", wired (Entry [d,unary]) (Entry [d,unary]))
        , ("slot order matters for join", Just "expected Code", wired (Entry [unary,unary]) (Entry [unary,d]))
        , ("wrong join arity", Just "expected Code", viaPlan (Entry [unary]) (Entry []))
        ]
      check (label', want, fs) = do
        let indexed = () <$ indexJumps fs
            built = first show (() <$ Machine.program fs)
            matches (Right ()) = want == Nothing
            matches (Left e) = maybe False (`isInfixOf` e) want
        unless (matches indexed && matches built) (fail (show (label', want, indexed, built)))
  forM_ cases check
  putStrLn (show (length cases) ++ " jump construction regressions passed at both entry points")
