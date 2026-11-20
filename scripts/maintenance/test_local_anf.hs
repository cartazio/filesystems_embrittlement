-- Author: Carter Schonwald
-- Run from the repo root: runghc -imodels/reify scripts/maintenance/test_local_anf.hs
module Main (main) where
import Control.Monad (unless)
import Data.Either (isLeft)
import qualified Data.Map.Strict as M
import LocalANF
import LocalANFIndex

data Op = Add deriving (Eq, Show)
j :: V
j = V 6
p, q, f :: Label
p = Label "P"; q = Label "Q"; f = Label "F"
i32 :: Ty
i32 = Bits 32

to :: SiteNo -> Label -> Atom -> App
to n l a = App n (FieldAt (Var j) l) [a]

example :: Function Op
example = Function (External "example") [Bind (V 7) i32, Bind (V 8) (Bits 1)] i32 $
  Block [Define (Group j (Header (M.singleton (V 0) (i32,Var (V 7))) M.empty) allFields)] $
    If (Var (V 8)) (Tail (to (SiteNo 0) p (BitLit 32 10))) (Tail (to (SiteNo 1) q (BitLit 32 20)))
  where
    forward v = Field [Bind v i32] i32 (Block [] (Tail (to (SiteNo 0) f (Var v))))
    common = Field [Bind (V 3) i32] i32 $
      Block [Let (Bind (V 4) i32) (Prim Add [Var (V 3),Var (V 0)])] (Ret (Just (Var (V 4))))
    allFields = M.fromList [(p,forward (V 1)),(q,forward (V 2)),(f,common)]

-- Also exercise one caller with two different sites, returning vs tail,
-- an unresolved receiver, and alpha-identity errors.
main :: IO ()
main = do
  let check s ok = unless ok (fail s)
      groupOf [Function _ _ _ (Block [Define g] _)] = Right g
      groupOf _ = Left "bad fixture"
      variant change = case example of
        Function s ps t (Block [Define g] e) -> Function s ps t (Block [Define (change g)] e)
        _ -> error "bad fixture"
      replaceQ body g = g {fields = M.insert q (Field [Bind (V 2) i32] i32 body) (fields g)}
  (funs,open) <- either fail pure (indexCallers [example])
  g <- either fail pure (groupOf funs)
  let packet label n m x = Incoming (Site (InField j label) (SiteNo n)) m [Var (V x)]
      wanted = [packet p 0 Tailing 1,packet q 0 Tailing 2]
  check "three peer fields" (M.keysSet (fields g) == M.keysSet (callers (header g)) && M.size (fields g) == 3)
  check "capture map" (captures (header g) == M.singleton (V 0) (i32,Var (V 7)))
  check "two callers; one F" (M.lookup f (callers (header g)) == Just wanted && null open)
  check "stable header" (indexCallers funs == Right (funs,[]))
  let twice n = Block [Let (Bind (V 5) i32) (Apply (to (SiteNo 0) f (Var (V 2))))]
                      (Tail (to (SiteNo n) f (Var (V 5))))
  (multi,_) <- either fail pure (indexCallers [variant (replaceQ (twice 1))])
  g2 <- either fail pure (groupOf multi)
  check "distinct sites in Q" (M.lookup f (callers (header g2)) ==
    Just [packet p 0 Tailing 1, packet q 0 Returning 2, packet q 1 Tailing 5])
  check "reject duplicate site" (isLeft (indexCallers [variant (replaceQ (twice 0))]))
  let dup = Block [Let (Bind (V 1) i32) (Prim Add [Var (V 2),BitLit 32 1])] (Ret (Just (Var (V 1))))
  check "reject nonfresh value" (isLeft (indexCallers [variant (replaceQ dup)]))
  check "reject absent field" (isLeft (indexCallers [variant (replaceQ (Block [] (Tail (to (SiteNo 0) (Label "X") (Var (V 2))))))]))
  let mt = Methods (M.singleton f (Sig [i32] i32))
      externalCaller = Function (External "use_record") [Bind (V 9) mt] i32 $
        Block [] (Tail (App (SiteNo 0) (FieldAt (Var (V 9)) f) [BitLit 32 3]))
  (_,unresolved) <- either fail pure (indexCallers [example,externalCaller])
  check "unknown receiver stays open" (unresolved ==
    [OpenField (Var (V 9)) f (Incoming (Site (InFunction (External "use_record")) (SiteNo 0)) Tailing [BitLit 32 3])])
  putStrLn "J = v6; fields: P, Q, F; capture: v0 := outer v7"
  putStrLn "F(v3) <- P@0 tail [v1]; Q@0 tail [v2]"
  putStrLn "PASS: reverse index, returning/tail sites, freshness, missing fields and unresolved receivers"
