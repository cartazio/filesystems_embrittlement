-- Author: Carter Schonwald
-- A field call binds a whole packet under ONE enclosing closure. Forward
-- evaluation computes the answer; inverse image substitutes into a demand.
-- No Cartesian product of independently joined parameter values.
module JoinFields where

data I v = V v | K Integer | Neg (I v) | Choose (B v) (I v) (I v)
  deriving (Eq,Show)
data B v = T Bool | Lt (I v) (I v) | EqI (I v) (I v) | Not (B v)
         | And (B v) (B v) | Or (B v) (B v) deriving (Eq,Show)

neg :: B v -> B v
neg (T b) = T (not b); neg (Not p) = p; neg p = Not p
(.&&.), (.||.) :: Eq v => B v -> B v -> B v
T True .&&. p = p; p .&&. T True = p
T False .&&. _ = T False; _ .&&. T False = T False
p .&&. q | p == q = p | otherwise = And p q
T False .||. p = p; p .||. T False = p
T True .||. _ = T True; _ .||. T True = T True
p .||. q | p == q = p | otherwise = Or p q
infixr 3 .&&.
infixr 2 .||.

ite :: Eq v => B v -> I v -> I v -> I v
ite (T True) a _ = a; ite (T False) _ b = b
ite p a b | a == b = a | otherwise = Choose p a b
flag :: Eq v => B v -> I v
flag p = ite p (K 1) (K 0)
nonzero :: I v -> B v
nonzero (Choose p (K 1) (K 0)) = p
nonzero (K n) = T (n /= 0)
nonzero x = neg (EqI x (K 0))

-- Specialize a packet on *its own* path facts only; in particular a
-- success edge can bind the success post-state of an effectful helper.
onPath :: Eq v => B v -> I v -> I v
onPath guard = go where
  facts (And p q) = facts p ++ facts q
  facts p = [p]
  known = facts guard
  go (Choose p a b)
    | elem p known = go a
    | elem (neg p) known = go b
    | otherwise = ite p (go a) (go b)
  go (Neg a) = Neg (go a)
  go a = a

-- Relabeling variables is the special case of plugging variables into terms.
plugI :: Eq w => (v -> I w) -> I v -> I w
plugI f e = case e of
  V x -> f x; K n -> K n; Neg x -> Neg (go x)
  Choose p x y -> ite (plugB f p) (go x) (go y)
  where go = plugI f
plugB :: Eq w => (v -> I w) -> B v -> B w
plugB f p = case p of
  T b -> T b; Lt a b -> Lt (i a) (i b); EqI a b -> EqI (i a) (i b)
  Not a -> neg (go a); And a b -> go a .&&. go b; Or a b -> go a .||. go b
  where go = plugB f; i = plugI f

evalI :: (v -> Integer) -> I v -> Integer
evalI f e = case e of
  V v -> f v; K n -> n; Neg x -> negate (go x)
  Choose p a b -> go (if evalB f p then a else b)
  where go = evalI f
evalB :: (v -> Integer) -> B v -> Bool
evalB f p = case p of
  T b -> b; Lt a b -> i a < i b; EqI a b -> i a == i b
  Not a -> not (go a); And a b -> go a && go b; Or a b -> go a || go b
  where go = evalB f; i = evalI f

data Slot c p = Captured c | Parameter p deriving (Eq,Show)
data Reply a = Reply { rc :: a, size :: a } deriving (Eq,Show)
mapReply :: (a -> b) -> Reply a -> Reply b
mapReply f (Reply a b) = Reply (f a) (f b)

-- A particular C join often shares code across its methods. The IR does
-- not require that; fieldBody is a per-field continuation over lexical
-- captures and the method's formal parameters. Inputs live before the call.
data Field c p = Field { origin :: String, fieldBody :: Reply (I (Slot c p)) }
data Invoke v c p = Invoke { method :: Field c p, enabled :: B v, arguments :: p -> I v }
data Join v c p = Join { closure :: c -> I v, calls :: [Invoke v c p] }

bindings :: Join v c p -> Invoke v c p -> Slot c p -> I v
bindings j _ (Captured c) = closure j c
bindings _ m (Parameter p) = arguments m p

forward :: (v -> Integer) -> Join v c p -> Invoke v c p -> Maybe (Reply Integer)
forward env j m
  | evalB env (enabled m) = Just (mapReply (evalI (evalI env . bindings j m)) (fieldBody (method m)))
  | otherwise = Nothing

backward :: Eq v => Join v c p -> (Reply (I (Slot c p)) -> B (Slot c p))
         -> Invoke v c p -> B v
backward j demand m = enabled m .&&. plugB (bindings j m) (demand (fieldBody (method m)))

emitI :: (v -> String) -> I v -> String
emitI f e = case e of
  V v -> f v; K n | n < 0 -> "(- " ++ show (negate n) ++ ")" | otherwise -> show n
  Neg v -> "(- " ++ go v ++ ")"
  Choose p x y -> "(ite " ++ unwords [emitB f p,go x,go y] ++ ")"
  where go = emitI f
emitB :: (v -> String) -> B v -> String
emitB f p = case p of
  T b -> if b then "true" else "false"
  Lt a b -> op "<" (i a) (i b); EqI a b -> op "=" (i a) (i b)
  Not a -> "(not " ++ go a ++ ")"; And a b -> op "and" (go a) (go b)
  Or a b -> op "or" (go a) (go b)
  where i = emitI f; go = emitB f; op k a b = "(" ++ unwords [k,a,b] ++ ")"
