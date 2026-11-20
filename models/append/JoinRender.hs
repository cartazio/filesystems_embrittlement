-- Author: Carter Schonwald
-- A second interpretation of the expression algebra. No enumeration of
-- predicate answers in the TLA target: TLC evaluates guards and terms.
module JoinRender (readI,readB,tlaI,tlaB) where
import JoinFields

readI :: (v -> String) -> I v -> String
readI f x = case x of
  V v -> f v; K n -> show n; Neg a -> "-" ++ go a
  Choose p a b -> "(if " ++ readB f p ++ " then " ++ go a ++ " else " ++ go b ++ ")"
  where go = readI f
readB :: (v -> String) -> B v -> String
readB f x = case x of
  T b -> show b; Lt a b -> op "<" a b; EqI a b -> op "=" a b
  Not (Lt a b) -> op ">=" a b; Not (EqI a b) -> op "/=" a b
  Not p -> "not (" ++ go p ++ ")"; And a b -> go a ++ " and " ++ go b
  Or a b -> "(" ++ go a ++ " or " ++ go b ++ ")"
  where go = readB f; op k a b = unwords [readI f a,k,readI f b]

tlaI :: (v -> String) -> I v -> String
tlaI f x = case x of
  V v -> f v; K n -> show n; Neg a -> "(-(" ++ go a ++ "))"
  Choose p a b -> "(IF " ++ tlaB f p ++ " THEN " ++ go a ++ " ELSE " ++ go b ++ ")"
  where go = tlaI f
tlaB :: (v -> String) -> B v -> String
tlaB f x = case x of
  T b -> if b then "TRUE" else "FALSE"; Lt a b -> rel "<" a b; EqI a b -> rel "=" a b
  Not p -> "(~" ++ go p ++ ")"; And a b -> infx "/\\" (go a) (go b); Or a b -> infx "\\/" (go a) (go b)
  where go = tlaB f; rel k a b = infx k (tlaI f a) (tlaI f b)
        infx k a b = "(" ++ unwords [a,k,b] ++ ")"
