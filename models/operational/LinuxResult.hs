-- Author: Carter Schonwald
-- Shared result representation, not filesystem-specific semantics.
module LinuxResult where

data Errno = EIO | ENOSPC | EROFS | ENOMEM | OtherErrno Int
  deriving (Eq, Show)

type Result = Either Errno ()

firstError :: Result -> Result -> Result
firstError earlier later = case earlier of
  Left _ -> earlier
  Right () -> later
