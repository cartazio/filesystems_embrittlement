{-# LANGUAGE DeriveFunctor, DeriveFoldable, DeriveTraversable #-}
-- Author: Carter Schonwald
-- Syntax of a local ANF block group. Not an LLVM importer.
module LocalANF where

import Data.Map.Strict (Map)
import Numeric.Natural (Natural)
import Data.Int (Int64)

newtype V      = V Int64       deriving (Eq, Ord, Show)
newtype Label  = Label String    deriving (Eq, Ord, Show)
newtype UnitId = UnitId String   deriving (Eq, Ord, Show)
newtype SiteNo = SiteNo Int64  deriving (Eq, Ord, Show)

data Symbol = External String | Internal UnitId String deriving (Eq, Ord, Show)
data Ty     = Void | Bits Natural | Ptr Natural | Methods (Map Label Sig)
              deriving (Eq, Show)
data Sig    = Sig [Ty] Ty deriving (Eq, Show)
data Binder = Bind V Ty deriving (Eq, Show)
data Atom   = Var V | Addr Symbol | BitLit Natural Integer | NullPtr Natural
              deriving (Eq, Show)

-- A header actual is syntax in the CALLER's scope, not a value evaluated
-- when the group is made. SiteNo is fresh within its owning block.
data Owner    = InFunction Symbol | InField V Label deriving (Eq, Ord, Show)
data Site     = Site Owner SiteNo deriving (Eq, Ord, Show)
data Mode     = Returning | Tailing deriving (Eq, Show)
data Incoming = Incoming Site Mode [Atom] deriving (Eq, Show)
data Header   = Header
  { captures :: Map V (Ty, Atom)         -- fresh inner binder := outer atom
  , callers  :: Map Label [Incoming]     -- target field -> sites and actuals
  } deriving (Eq, Show)

-- Define binds self recursively in ALL fields, and in the rest of the
-- enclosing block. Parameters bind only in their own field. Same V = same
-- static binder; it is not an address or an activation.
data Group op = Group
  { self   :: V
  , header :: Header
  , fields :: Map Label (Field op)
  } deriving (Eq, Show, Functor, Foldable, Traversable)
data Field op = Field [Binder] Ty (Block op) deriving (Eq, Show, Functor, Foldable, Traversable)
data Block op = Block [Stmt op] Exit deriving (Eq, Show, Functor, Foldable, Traversable)
data Stmt op  = Let Binder (Rhs op) | Do (Rhs op) | Define (Group op)
              | ParLet [[Stmt op]]
                deriving (Eq, Show, Functor, Foldable, Traversable)
-- Each lane is sequential. Lanes start in the same lexical scope; their
-- bindings become available together to the following statement or exit.
-- Binder identities, not schedule positions, connect values to their uses.
-- Nested groups expose their ready leaves, not whole-argument permutations.
-- An Apply leaf runs to its return before this same-thread choice resumes.
parLet :: [[Stmt op]] -> [Stmt op]
parLet lanes = case filter (not . null) lanes of
  [] -> []
  [one] -> one
  many -> [ParLet many]

-- One enabled statement and its residual. No permutations are materialized.
-- Empty groups are the identity, including hand-built and nested empty groups.
ready :: [Stmt op] -> [(Stmt op, [Stmt op])]
ready [] = []
ready (ParLet lanes : rest) = case picks [] lanes of
  [] -> ready rest
  steps -> steps
  where
    picks _ [] = []
    picks done (lane:more) =
      [(s, parLet (reverse done ++ (left:more)) ++ rest) | (s,left) <- ready lane]
      ++ picks (lane:done) more
ready (s:rest) = [(s,rest)]

data Rhs op   = Prim op [Atom] | Apply App deriving (Eq, Show, Functor, Foldable, Traversable)
data App      = App SiteNo Target [Atom] deriving (Eq, Show)
data Target   = FunctionAt Atom | FieldAt Atom Label deriving (Eq, Show)
-- CPS reading (Carter's correction): Ret x invokes the ambient return
-- continuation k, represented by the stack in a stack implementation.
-- Tail (f args) passes k to f unchanged. Apply supplies the continuation
-- containing the remaining statements and exit. Thus Ret is itself a tail
-- invocation, not a semantic opposite of tail calls. Fields may be called
-- with either continuation arrangement, just like external functions.
data Exit     = Ret (Maybe Atom) | Tail App | If Atom Exit Exit
              | Switch Atom (Map Integer Exit) Exit deriving (Eq, Show)
data Function op = Function Symbol [Binder] Ty (Block op) deriving (Eq, Show, Functor, Foldable, Traversable)
