-- Author: Carter Schonwald
-- Entry-map projection of rename, once its namespace change is permitted.
-- POSIX.1-2024: https://pubs.opengroup.org/onlinepubs/9799919799/functions/rename.html
-- Linux fa4ad798f6f681031775266044ba1b0cf3c670bd, fs/namei.c:
-- vfs_rename:6110-6111 returns success immediately when source == target.
-- The filesystem callback at 6226 supplies the filesystem-specific change;
-- this module is NOT a transcription of that callback.
module RenameEntries where

import AtomicPrograms (Transaction(..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

-- A resolved parent and final name, not a pathname to traverse.
data Entry directory name = Entry
  { parent :: directory
  , name :: name
  } deriving (Eq, Ord, Show)

type Entries directory name object = Map (Entry directory name) object

-- These are semantic cases, not the POSIX result/errno interface.
-- 'displaced' identifies an old target; it does not order its destruction.
data RenameEffect object
  = SourceAbsent
  | SameObject
  | Relocated { moved :: object, displaced :: Maybe object }
  deriving (Eq, Show)

-- All lookups and changes refer to one snapshot. The two Map edits below
-- express the successor value; they do not introduce intermediate observable
-- namespace states. AtomicPrograms.Atomic determines the enclosing boundary.
--
-- This projection does not represent object contents, open references,
-- timestamps, directories' topology, permission checks, or I/O failure.
-- It is a component of the operation's meaning, not a complete rename syscall.
renameEntries
  :: (Ord directory, Ord name, Eq object)
  => Entry directory name
  -> Entry directory name
  -> Transaction (Entries directory name object) (RenameEffect object)
renameEntries source destination = Transaction $ \before ->
  case Map.lookup source before of
    Nothing -> (SourceAbsent, before)
    Just object ->
      let target = Map.lookup destination before
      in if target == Just object
         then (SameObject, before)
         else (Relocated object target,
               Map.insert destination object (Map.delete source before))
