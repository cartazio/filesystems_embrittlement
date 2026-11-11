-- Author: Carter Schonwald
-- Composition of fs/ext4/namei.c:3644-3669, ext4_setent, at Linux
-- fa4ad798f6f681031775266044ba1b0cf3c670bd.
-- Component meanings are explicit parameters. This is not a full rename or
-- an assertion that each action below is atomic. 'm' supplies the surrounding
-- effect semantics, including any interference allowed between interactions.
-- In particular m must be able to represent non-returning effects if its
-- error policy includes panic: reportStandardError is not necessarily a log
-- followed by return. See fs/ext4/super.c:969 and :707 at the same pin.
module Ext4SetEntry where

import qualified Ext4ErrorPolicy as Policy

-- A semantic view of the ext4_renament fields used by this helper.
data Entry directory buffer dirent = Entry
  { containingDirectory :: directory
  , backingBuffer :: buffer
  , directoryEntry :: dirent
  , storedInline :: Bool
  }

-- The contract of these parameters is their source implementation at the pin
-- above; names alone do not supply their behavior. In particular, dirtying
-- and error reporting may change state even when they return an error.
data Operations m handle directory buffer dirent inodeNumber fileType error = Operations
  { getJournalWriteAccess :: handle -> directory -> buffer -> m (Either error ())
  , writeEntryInode :: dirent -> inodeNumber -> m ()
  , hasFileTypeFeature :: directory -> m Bool
  , writeEntryFileType :: dirent -> fileType -> m ()
  , incrementDirectoryVersion :: directory -> m ()
  , updateDirectoryMtimeAndCtime :: directory -> m ()
  , markInodeDirty :: handle -> directory -> m (Either error ())
  , dirtyDirectoryBlock :: handle -> directory -> buffer -> m (Either error ())
  , reportStandardError :: directory -> error -> m ()
  }

setEntry
  :: Monad m
  => Operations m handle directory buffer dirent inodeNumber fileType error
  -> handle
  -> Entry directory buffer dirent
  -> inodeNumber
  -> fileType
  -> m (Either error ())
setEntry ops handle entry inodeNumber fileType = do
  let directory = containingDirectory entry
      buffer = backingBuffer entry
      dirent = directoryEntry entry
  access <- getJournalWriteAccess ops handle directory buffer
  case access of
    Left err -> pure (Left err)
    Right () -> do
      writeEntryInode ops dirent inodeNumber
      withFileType <- hasFileTypeFeature ops directory
      if withFileType
        then writeEntryFileType ops dirent fileType
        else pure ()
      incrementDirectoryVersion ops directory
      updateDirectoryMtimeAndCtime ops directory
      inodeResult <- markInodeDirty ops handle directory
      if storedInline entry
        then pure inodeResult
        else do
          blockResult <- dirtyDirectoryBlock ops handle directory buffer
          case blockResult of
            Left err -> do
              reportStandardError ops directory err
              pure (Left err)
            Right () -> pure inodeResult

-- Connect this helper's ext4_std_error call to its source-defined wrapper.
-- filesystemOf is the inode->i_sb projection; it is not a new lookup by name.
-- Other component meanings are retained from the supplied operations record.
withStandardErrorPolicy
  :: Monad m
  => (directory -> filesystem)
  -> Policy.StandardErrorOperations m filesystem journal
  -> Operations m handle directory buffer dirent inodeNumber fileType Int
  -> Operations m handle directory buffer dirent inodeNumber fileType Int
withStandardErrorPolicy filesystemOf errorOps ops = ops
  { reportStandardError = \directory err ->
      Policy.standardError errorOps (filesystemOf directory) err
  }
