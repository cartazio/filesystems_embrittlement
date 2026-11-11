-- Author: Carter Schonwald
-- A clause of the POSIX rename relation, not a complete rename definition.
-- Source: POSIX.1-2024, rename(), DESCRIPTION:
-- https://pubs.opengroup.org/onlinepubs/9799919799/functions/rename.html
module RenameClauses where

data Outcome error = Success | Failure error
  deriving (Eq, Show)

-- All observations are relative to the same before/after pair.
-- 'target' identifies the target under discussion, not a freshly resolved
-- pathname in the after-state. The relation must describe what preserving
-- that target means; equality of directory entries alone does not suffice.
type Unaffected state target = state -> target -> state -> Bool

-- This is an implication in the specification. True means this clause
-- imposes no violated requirement; it does NOT mean the whole operation
-- is permitted. In particular, Success and EIO need their other clauses.
failurePreservesTarget
  :: Eq error
  => error                       -- the distinguished EIO error
  -> Unaffected state target
  -> state
  -> target
  -> Outcome error
  -> state
  -> Bool
failurePreservesTarget eio unaffected before target outcome after =
  case outcome of
    Failure err | err /= eio -> unaffected before target after
    _ -> True
