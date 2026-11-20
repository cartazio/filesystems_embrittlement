-- Author: Carter Schonwald
-- An exact backward transfer on ONE acyclic C suffix. Unlike enumerating
-- the protocol worlds this preimage is symbolic in the sizes/read offset.
module SizePullback (exportPullback) where

import Control.Monad (unless)
import Control.Monad.State.Strict
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Language.C
import Text.PrettyPrint (render)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import CProjection (Program,Body(..),Instr(..))

data Scalar = LocalName String | Record | Start | Live | Offset | K Integer deriving (Eq,Ord,Show)
data Predicate = LE Scalar Scalar | GT' Scalar Scalar | If Predicate Predicate Predicate deriving (Eq,Show)

var :: String -> CExpr -> Bool
var k (CVar i _) = identToString i == k
var _ _ = False

scalar :: CExpr -> Either String Scalar
scalar e = case e of
  CVar i _ -> Right (LocalName (identToString i))
  CConst (CIntConst x _) -> Right (K (getCInteger x))
  CMember base field True _
    | var "mpd" base && identToString field == "start_pos" -> Right Start
    | CCall f [ino] _ <- base, var "EXT4_I" f, var "inode" ino,
      identToString field == "i_disksize" -> Right Record
  CCall f [x] _ | var "READ_ONCE" f -> scalar x
                 | var "i_size_read" f && var "inode" x -> Right Live
  _ -> Left ("uninterpreted demanded scalar: " ++ render (pretty e))

-- These boundaries return normally and frame only the selected size
-- observation, not arbitrary kernel state. Reject even an unused unknown
-- call: ignoring its result would not license ignoring its store effects.
framed :: CExpr -> Either String ()
framed e = case e of
  CVar {} -> pure (); CConst {} -> pure ()
  CMember x _ _ _ -> framed x
  CUnary op x _ | op `elem` [CAdrOp,CNegOp,CMinOp,CIndOp] -> framed x
  CBinary _ x y _ -> framed x >> framed y
  CCall (CVar i _) xs _ | identToString i `elem` words
    "READ_ONCE EXT4_I i_size_read down_write up_write ext4_mark_inode_dirty ext4_error_err" -> mapM_ framed xs
  _ -> Left ("unframed effect at cut: " ++ render (pretty e))

mapScalars :: (Scalar -> Scalar) -> Predicate -> Predicate
mapScalars f p = case p of
  LE a b -> LE (f a) (f b); GT' a b -> GT' (f a) (f b)
  If a b c -> If (go a) (go b) (go c)
  where go = mapScalars f

uses :: Scalar -> Predicate -> Bool
uses x p = case p of
  LE a b -> x == a || x == b; GT' a b -> x == a || x == b
  If a b c -> any (uses x) [a,b,c]

writePre :: Scalar -> CExpr -> Predicate -> Either String Predicate
writePre dst src post = do
  framed src
  if uses dst post then do
    val <- scalar src
    pure (mapScalars (\x -> if x == dst then val else x) post)
  else pure post

guardPre :: CExpr -> Predicate -> Predicate -> Either String Predicate
guardPre e yes no = do
  framed e
  if yes == no then pure yes else case e of
    CBinary CGrOp x y _ -> do test <- GT' <$> scalar x <*> scalar y; pure (If test yes no)
    CBinary CLeOp x y _ -> do test <- GT' <$> scalar y <*> scalar x; pure (If test yes no)
    _ -> Left ("uninterpreted demanded branch: " ++ render (pretty e))

pullback :: Program -> Either String Predicate
pullback pg = do
  Body _ code labels <- maybe (Left "missing submitting function") Right (M.lookup "mpage_map_and_submit_extent" pg)
  start <- maybe (Left "missing update_disksize join") Right (M.lookup "update_disksize" labels)
  let go :: S.Set Int -> Int -> StateT (IM.IntMap Predicate) (Either String) Predicate
      go active pc = do
        cache <- get
        case IM.lookup pc cache of
          Just predAt -> pure predAt
          Nothing -> do
            unless (not (S.member pc active)) (lift (Left "cyclic suffix needs a fixpoint"))
            let at = go (S.insert pc active)
                jump k = maybe (lift (Left ("unresolved " ++ k))) at (M.lookup k labels)
                next = at (pc+1)
            out <- case IM.lookup pc code of
              Just (Mark _) -> next
              Just (Jump k) -> jump k
              Just (SourceGoto _ k) -> jump k
              Just (Unless e k) -> do yes <- next; no <- jump k; lift (guardPre e yes no)
              Just (Local k Nothing) -> do
                q <- next
                if uses (LocalName k) q then lift (Left ("demand for uninitialised " ++ k)) else pure q
              Just (Local k (Just e)) -> next >>= lift . writePre (LocalName k) e
              Just (Act (CAssign CAssignOp dst src _)) -> do
                d <- lift (scalar dst); next >>= lift . writePre d src
              Just (Act e) -> lift (framed e) >> next
              Just (Ret e) -> lift (mapM_ framed e) >> pure (LE Record Offset)
              Nothing -> lift (Left ("invalid pc " ++ show pc))
            modify' (IM.insert pc out)
            pure out
  evalStateT (go S.empty start) IM.empty

smt :: Predicate -> Either String String
smt p = case p of
  LE a b -> cmp "<=" a b; GT' a b -> cmp ">" a b
  If a b c -> do xs <- mapM smt [a,b,c]; pure ("(ite " ++ unwords xs ++ ")")
  where
    cmp op x y = do a <- atom x; b <- atom y; pure ("(" ++ unwords [op,a,b] ++ ")")
    atom (LocalName s) = Left ("local escaped join: " ++ s)
    atom Record = Right "old"; atom Start = Right "start"; atom Live = Right "live"
    atom Offset = Right "offset"; atom (K n) = Right (show n)

exportPullback :: Program -> IO ()
exportPullback pg = do
  wp <- either fail pure (pullback pg >>= smt)
  let root = ".generated" </> "append"
      path = root </> "SizePullback.smt2"
  createDirectoryIfMissing True root
  writeFile path $ unlines $
    ["; Generated WP at fs/ext4/inode.c:update_disksize. Normal return, stable reads, framed callees.",
     "(set-logic QF_LIA)"] ++ ["(declare-const " ++ k ++ " Int)" | k <- words "old start live offset"]
    ++ ["(define-fun extracted () Bool " ++ wp ++ ")",
        "(define-fun proposed () Bool (and (<= old offset) (or (<= start offset) (<= live offset))))",
        "(assert (not (= extracted proposed)))","(check-sat)"]
  putStrLn ("Source-derived predicate:\n  " ++ wp ++ "\nEquivalence challenge: " ++ path)
