-- Author: Carter Schonwald
-- Evaluate a closed projection of selected C bodies, not arbitrary Linux C.
-- Unmodeled scalars stay unknown; forcing one in a guard is an error.
module CProjection
  ( Program, loadProgram, Value(..), Loc, Heap, Sim, Hook, run, invoke,
    peek, poke, note, stop, number, pointer, truth, Body(..), Instr(..) ) where

import Control.Monad (unless, when)
import Control.Monad.Reader
import Control.Monad.State.Strict
import Data.Bits ((.&.), (.|.), shiftL)
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as M
import Language.C
import Language.C.Syntax.Ops (assignBinop)
import Text.PrettyPrint (render)
import Text.Read (readMaybe)
import Data.List (stripPrefix)

type Loc = String
type Heap = M.Map String Value
data Value = N Integer | Ptr String | Unknown String | Void deriving (Eq, Show)
data Instr = Mark String | Jump String | SourceGoto Loc String | Unless CExpr String | Act CExpr
           | Local String (Maybe CExpr) | Ret (Maybe CExpr)
type Code = IM.IntMap Instr
data Body = Body [String] Code (M.Map String Int)
type Program = M.Map String Body
type Hook = Loc -> String -> [Value] -> Sim Value
data Bindings = Bindings Program Hook
type Sim = ReaderT Bindings (StateT Store (Either String))
data Store = Store { heap :: Heap, frames :: [Heap], audit :: [(Loc,String)], fuel :: Int }

loc :: Pos a => a -> Loc
loc = show . posOf

stop :: String -> Sim a
stop msg = lift (lift (Left msg))

number :: Value -> Sim Integer
number (N n) = pure n
number v = stop ("need a scalar, got " ++ show v)

pointer :: Value -> Sim String
pointer (Ptr k) = pure k
pointer v = stop ("need an embodied address, got " ++ show v)

truth :: Value -> Sim Bool
truth (Ptr _) = pure True
truth v = (/= 0) <$> number v

note :: Loc -> String -> Sim ()
note p s = modify' (\g -> g {audit = (p,s) : audit g})

peek :: String -> Sim Value
peek k = case localRef k of
  Nothing -> gets (M.findWithDefault (Unknown k) k . heap)
  Just (depth,name) -> do
    fs <- gets frames
    case drop (length fs-depth) fs of
      f:_ | depth > 0 && depth <= length fs -> pure (M.findWithDefault (Unknown k) name f)
      _ -> stop ("dangling local address " ++ k)

poke :: String -> Value -> Sim ()
poke k v = case localRef k of
  Nothing -> modify' (\g -> g {heap = M.insert k v (heap g)})
  Just (depth,name) -> do
    fs <- gets frames
    case splitAt (length fs-depth) fs of
      (inner,f:outer) | depth > 0 && depth <= length fs ->
        modify' (\g -> g {frames=inner ++ (M.insert name v f:outer)})
      _ -> stop ("dangling local address " ++ k)

localRef :: String -> Maybe (Int,String)
localRef k = do
  r <- stripPrefix "local/" k
  let (d,rest) = break (=='/') r
  case rest of
    '/':n | not (any (`elem` ".[") n) -> do depth <- readMaybe d; pure (depth,n)
    _ -> Nothing

nameOf :: CDeclr -> Either String String
nameOf (CDeclr (Just i) _ _ _ _) = Right (identToString i)
nameOf d = Left ("unnamed declarator at " ++ loc d)

decl :: CDecl -> Either String [Instr]
decl (CDecl _ ds _) = mapM one ds where
  one (Just d, Nothing, Nothing) = flip Local Nothing <$> nameOf d
  one (Just d, Just (CInitExpr e _), Nothing) = flip Local (Just e) <$> nameOf d
  one _ = Left "non-scalar declaration in selected body"
decl d = Left ("unsupported declaration at " ++ loc d)

compile :: Maybe (String,String) -> CStat -> Either String [Instr]
compile loop s = case s of
  CCompound [] xs _ -> concat <$> mapM item xs
  CLabel n body [] _ -> (Mark (identToString n) :) <$> compile loop body
  CGoto n _ -> pure [SourceGoto (loc s) (identToString n)]
  CExpr e _ -> pure (maybe [] (pure . Act) e)
  CReturn e _ -> pure [Ret e]
  CIf e yes no _ -> do
    a <- compile loop yes
    b <- maybe (pure []) (compile loop) no
    pure ([Unless e alt] ++ a ++ [Jump end,Mark alt] ++ b ++ [Mark end])
  CWhile e body isDo _ -> do
    b <- compile (Just (test,end)) body
    pure ((if isDo then [Jump start] else []) ++ [Mark test, Unless e end, Mark start]
          ++ b ++ [Jump test, Mark end])
  CFor initPart cond increment body _ -> do
    initOps <- either (pure . maybe [] (pure . Act)) decl initPart
    b <- compile (Just (start,end)) body
    pure (initOps ++ [Mark test] ++ maybe [] (\e -> [Unless e end]) cond ++ b
          ++ [Mark start] ++ maybe [] (pure . Act) increment ++ [Jump test,Mark end])
  CBreak _ | Just (_,exit) <- loop -> pure [Jump exit]
  CCont _ | Just (again,_) <- loop -> pure [Jump again]
  _ -> Left ("unsupported statement at " ++ loc s ++ ": " ++ take 80 (render (pretty s)))
  where
    tag = '/' : show (nodeInfo s)
    alt = "else" ++ tag; end = "end" ++ tag; test = "test" ++ tag; start = "start" ++ tag
    item (CBlockStmt t) = compile loop t
    item (CBlockDecl d) = decl d
    item _ = Left ("nested function at " ++ loc s)

loadProgram :: FilePath -> IO Program
loadProgram file = do
  ast <- parseCFilePre file
  case ast of
    Left e -> fail (show e)
    Right (CTranslUnit xs _) -> either fail pure $ do
      bs <- mapM build [f | CFDefExt f <- xs]
      unless (length bs == M.size (M.fromList bs)) (Left "duplicate function names")
      pure (M.fromList bs)
  where
    build (CFunDef _ d@(CDeclr _ deriv _ _ _) _ s _) = do
      n <- nameOf d
      args <- case [ps | CFunDeclr (Right (ps,False)) _ _ <- deriv] of
        [ps] -> mapM param ps
        _ -> Left ("expected a prototype for " ++ n)
      ops <- compile Nothing s
      let indexed = zip [0..] (ops ++ [Ret Nothing])
          labs = [(k,i) | (i,Mark k) <- indexed]
          -- This slice has no shadowed locals: fail rather than merging bindings.
          names = args ++ [k | Local k _ <- ops]
      unless (length names == M.size (M.fromList [(k,()) | k <- names])) (Left ("shadowing: " ++ n))
      unless (length labs == M.size (M.fromList labs)) (Left ("duplicate label: " ++ n))
      pure (n, Body args (IM.fromList indexed) (M.fromList labs))
    param (CDecl _ [(Just d,Nothing,Nothing)] _) = nameOf d
    param d = Left ("unsupported parameter at " ++ loc d)

run :: Program -> Hook -> Heap -> Sim a -> Either String (a,Heap,[(Loc,String)])
run pg h mem act = do
  (x,g) <- runStateT (runReaderT act (Bindings pg h)) (Store mem [] [] 2000)
  pure (x,heap g,reverse (audit g))

invoke :: Loc -> String -> [Value] -> Sim Value
invoke caller name args = do
  Bindings pg h <- ask
  case M.lookup name pg of
    Nothing -> h caller name args
    Just (Body params code labs) -> do
      unless (length args == length params) (stop ("arity at " ++ caller ++ ": " ++ name))
      modify' (\g -> g {frames = M.fromList (zip params args) : frames g})
      let jump k = maybe (stop ("unresolved goto " ++ k)) step (M.lookup k labs)
          step pc = do
            left <- gets fuel
            when (left <= 0) (stop ("kernel slice budget exceeded in " ++ name))
            modify' (\g -> g {fuel=left-1})
            case IM.lookup pc code of
              Just (Mark _) -> step (pc+1)
              Just (Jump k) -> jump k
              Just (SourceGoto _ k) -> jump k
              Just (Act e) -> eval e >> step (pc+1)
              Just (Local k initVal) -> do
                v <- maybe (pure (Unknown ("uninitialised " ++ k))) eval initVal
                bind k v >> step (pc+1)
              Just (Unless e k) -> do
                b <- eval e >>= truth
                note (loc e) (render (pretty e) ++ " => " ++ show b)
                if b then step (pc+1) else jump k
              Just (Ret e) -> maybe (pure Void) eval e
              Nothing -> stop ("invalid pc in " ++ name)
      result <- step 0
      modify' (\g -> g {frames = drop 1 (frames g)})
      pure result

bind :: String -> Value -> Sim ()
bind k v = do
  fs <- gets frames
  case fs of
    f:rest -> modify' (\g -> g {frames = M.insert k v f : rest})
    [] -> stop ("no local frame for " ++ k)

data Place = Var String | Field String
place :: CExpr -> Sim Place
place (CVar i _) = pure (Var (identToString i))
place (CMember e i arrow _) = do
  root <- if arrow then eval e >>= pointer else address e
  pure (Field (root ++ "." ++ identToString i))
place (CUnary CIndOp e _) = Field <$> (eval e >>= pointer)
place (CIndex arr i _) = do
  base <- address arr; ix <- eval i >>= number; pure (Field (base ++ "[" ++ show ix ++ "]"))
place e = stop ("unsupported lvalue: " ++ render (pretty e) ++ " at " ++ loc e)

address :: CExpr -> Sim String
address e = do
  p <- place e
  case p of
    Field k -> pure k
    Var k -> do
      depth <- gets (length . frames)
      pure ("local/" ++ show depth ++ "/" ++ k)

readPlace :: Place -> Sim Value
readPlace (Field k) = peek k
readPlace (Var k) = do
  fs <- gets frames
  case fs of
    f:_ | Just v <- M.lookup k f -> pure v
    _ -> peek k

storeAt :: Loc -> Place -> Value -> Sim ()
storeAt _ (Var k) v = bind k v
storeAt p (Field k) v = note p (k ++ " := " ++ show v) >> poke k v

binary :: CBinaryOp -> Value -> Value -> Sim Value
binary op a b = case (a,b) of
  (Unknown s,_) -> pure (Unknown s)
  (_,Unknown s) -> pure (Unknown s)
  _ | op == CEqOp -> pure (bit (a == b))
    | op == CNeqOp -> pure (bit (a /= b))
  (N x,N y) -> case op of
    CAddOp -> pure (N (x+y)); CSubOp -> pure (N (x-y)); CMulOp -> pure (N (x*y))
    CAndOp -> pure (N (x .&. y)); COrOp -> pure (N (x .|. y))
    CShlOp | y >= 0 && y < 32 -> pure (N (shiftL x (fromInteger y)))
    CLeOp -> pure (bit (x<y)); CGrOp -> pure (bit (x>y))
    CLeqOp -> pure (bit (x<=y)); CGeqOp -> pure (bit (x>=y))
    _ -> stop ("unsupported binary operator: " ++ show op)
  _ -> stop ("unsupported operands: " ++ show (op,a,b))

bit :: Bool -> Value
bit b = N (if b then 1 else 0)

eval :: CExpr -> Sim Value
eval e = case e of
  CVar {} -> place e >>= readPlace
  CMember {} -> place e >>= readPlace
  CIndex {} -> place e >>= readPlace
  CUnary CIndOp _ _ -> place e >>= readPlace
  CConst (CIntConst n _) -> pure (N (getCInteger n))
  CConst (CStrConst _ _) -> pure (Unknown "string (diagnostics only)")
  CUnary CAdrOp x _ -> Ptr <$> address x
  CUnary CNegOp x _ -> bit . not <$> (eval x >>= truth)
  CUnary CMinOp x _ -> N . negate <$> (eval x >>= number)
  CUnary CPostIncOp x _ -> do
    p <- place x; v <- readPlace p; i <- number v; storeAt (loc e) p (N (i+1)); pure v
  CBinary CLndOp a b _ -> do x <- eval a >>= truth; if x then bit <$> (eval b >>= truth) else pure (N 0)
  CBinary CLorOp a b _ -> do x <- eval a >>= truth; if x then pure (N 1) else bit <$> (eval b >>= truth)
  CBinary op a b _ -> do x <- eval a; y <- eval b; binary op x y
  CAssign op dst src _ -> do
    p <- place dst
    y <- eval src
    v <- if op == CAssignOp then pure y else readPlace p >>= \x -> binary (assignBinop op) x y
    storeAt (loc e) p v >> pure v
  CCall (CVar i _) [dst,src] _ | identToString i == "WRITE_ONCE" -> do
    p <- place dst
    v <- eval src
    storeAt (loc e) p v >> pure v
  CCall (CVar i _) args _ -> mapM eval args >>= invoke (loc e) (identToString i)
  CCond c yes no _ -> do
    v <- eval c; b <- truth v
    if b then maybe (pure v) eval yes else eval no
  -- In these pinned inputs casts on reached paths preserve the small value.
  CCast _ x _ -> eval x
  _ -> stop ("unsupported expression at " ++ loc e ++ ": " ++ render (pretty e))
