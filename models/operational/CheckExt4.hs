{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE GADTs #-}

-- Author: Carter Schonwald. Differential caller-control-flow check against C.
module Main where

import Control.Monad (forM_, unless)
import Ext4Fsync
import Foreign (Ptr, alloca, allocaArray, peek, peekArray, withArray)
import Foreign.C.Types (CInt (..))

foreign import ccall unsafe "oracle_ext4"
  oracle :: Ptr CInt -> Ptr CInt -> Ptr CInt -> IO CInt

data Inputs = Inputs
  { emergency :: CInt, readOnly :: Bool, writeback :: CInt, journal :: Bool
  , metadata :: CInt, barrier :: Bool, flush :: CInt, cursor :: CInt
  } deriving Show

decode :: CInt -> Result
decode 0 = Right ()
decode n = Left (OtherErrno (fromIntegral (negate n)))

encode :: Result -> CInt
encode (Right ()) = 0
encode (Left e) = negate $ case e of
  EIO -> 5
  ENOSPC -> 28
  EROFS -> 30
  ENOMEM -> 12
  OtherErrno n -> fromIntegral n

respond :: Inputs -> Call a -> (CInt, a)
respond p call = case call of
  EmergencyState -> (1, decode (emergency p))
  ReadOnlyMount -> (2, readOnly p)
  WriteAndWaitRange -> (3, decode (writeback p))
  HasJournal -> (4, journal p)
  SyncWithoutJournal -> (5, (decode (metadata p), barrier p))
  SyncJournal -> (6, (decode (metadata p), barrier p))
  IssueFlush -> (7, decode (flush p))
  CheckAndAdvanceWritebackError -> (8, decode (cursor p))

interpret :: Inputs -> Step -> ([CInt], CInt)
interpret _ (Returned ret) = ([], encode ret)
interpret p (Await call continue) =
  let (event, answer) = respond p call
      (events, ret) = interpret p (continue answer)
  in (event : events, ret)

inputs :: [Inputs]
inputs = [Inputs e r w j m b f c
         | e <- returns, r <- bools, w <- returns, j <- bools
         , m <- returns, b <- bools, f <- returns, c <- returns]
  where
    returns = [0, -5, -28, -30, -12]
    bools = [False, True]

main :: IO ()
main = do
  forM_ inputs $ \p -> do
    let bit b = if b then 1 else 0
        raw = [emergency p, bit (readOnly p), writeback p, bit (journal p),
               metadata p, bit (barrier p), flush p, cursor p]
        expected = interpret p ext4SyncFile
    actual <- withArray raw $ \args -> allocaArray 16 $ \events -> alloca $ \len -> do
      ret <- oracle args events len
      count <- peek len
      unless (count >= 0 && count <= 16) $ fail "Invalid oracle trace length"
      trace <- peekArray (fromIntegral count) events
      pure (trace, ret)
    unless (actual == expected) $
      fail (show p ++ "\nC: " ++ show actual ++ "\nHaskell: " ++ show expected)
  putStrLn $ "C/Haskell call-order and return agreement: " ++ show (length inputs)
    ++ " supplied boundary environments. Not full-kernel conformance."
