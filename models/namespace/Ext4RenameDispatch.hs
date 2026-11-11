-- Author: Carter Schonwald
-- fs/ext4/namei.c:4195-4219, ext4_rename2, Linux
-- fa4ad798f6f681031775266044ba1b0cf3c670bd.
-- This callback wrapper is below VFS validation and pathname resolution.
module Ext4RenameDispatch where

import Data.Bits ((.&.), (.|.), complement)
import Data.Word (Word32)
import Ext4ErrorPolicy (EmergencyFailure, EmergencyQueries, queryEmergencyState)

-- include/uapi/linux/fs.h:59-61 at the same pin.
noReplace, exchange, whiteout :: Word32
noReplace = 1
exchange = 2
whiteout = 4

data Arguments idmap directory dentry = Arguments
  { mountIdmap :: idmap
  , oldDirectory :: directory
  , oldEntry :: dentry
  , newDirectory :: directory
  , newEntry :: dentry
  , flags :: Word32
  }

data Operations m filesystem idmap directory dentry error = Operations
  { directoryFilesystem :: directory -> filesystem
  , emergencyQueries :: EmergencyQueries m filesystem
  , emergencyErrno :: EmergencyFailure -> error
  , invalidArgument :: error
  , prepareEncryptedRename :: Arguments idmap directory dentry -> m (Either error ())
  , crossRename :: directory -> dentry -> directory -> dentry -> m (Either error ())
  , ordinaryRename :: Arguments idmap directory dentry -> m (Either error ())
  }

dispatchRename
  :: Monad m
  => Operations m filesystem idmap directory dentry error
  -> Arguments idmap directory dentry
  -> m (Either error ())
dispatchRename ops args = do
  emergency <- queryEmergencyState (emergencyQueries ops)
    (directoryFilesystem ops (oldDirectory args))
  case emergency of
    Just failure -> pure (Left (emergencyErrno ops failure))
    Nothing
      | flags args .&. complement (noReplace .|. exchange .|. whiteout) /= 0 ->
          pure (Left (invalidArgument ops))
      | otherwise -> do
          prepared <- prepareEncryptedRename ops args
          case prepared of
            Left err -> pure (Left err)
            Right ()
              | flags args .&. exchange /= 0 -> crossRename ops
                  (oldDirectory args) (oldEntry args)
                  (newDirectory args) (newEntry args)
              | otherwise -> ordinaryRename ops args
