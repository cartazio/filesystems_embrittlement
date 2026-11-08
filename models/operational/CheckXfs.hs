{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald. C/Haskell caller differential check.
module Main where

import Control.Monad (forM_, unless)
import Foreign (Ptr, alloca, allocaArray, peek, peekArray, withArray)
import Foreign.C.Types (CInt (..))
import LinuxResult
import XfsFsync

foreign import ccall unsafe "oracle_xfs"
  oracle :: Ptr CInt -> Ptr CInt -> Ptr CInt -> IO CInt

data Inputs = Inputs
  { writeback :: CInt, shutdown :: Bool, logItem :: Bool, logResult :: CInt
  , logFlushed :: Bool, flushResult :: CInt, datasync :: Bool }
  deriving Show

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

respond :: Inputs -> Call a -> ([CInt], a)
respond p call = case call of
  WriteAndWaitRange -> ([1], decode (writeback p))
  IsShutdown -> ([2], shutdown p)
  ClearTruncatedFlag -> ([3], ())
  HasLogItem -> ([], logItem p) -- plain field read in the C oracle
  ForceLog sync -> ([if sync then 5 else 4], (decode (logResult p), logFlushed p))
  FlushDataTarget -> ([6], decode (flushResult p))

interpret :: Inputs -> Step -> ([CInt], CInt)
interpret _ (Returned result) = ([], encode result)
interpret p (Await call k) =
  let (events, answer) = respond p call
      (rest, result) = interpret p (k answer)
  in (events ++ rest, result)

main :: IO ()
main = do
  let returns = [0, -5, -28, -30, -12]
      bools = [False, True]
      inputs = [Inputs w s i r l f d | w <- returns, s <- bools, i <- bools,
                r <- returns, l <- bools, f <- returns, d <- bools]
      bit b = if b then 1 else 0
  forM_ inputs $ \p -> do
    let raw = [writeback p, bit (shutdown p), bit (logItem p), logResult p,
               bit (logFlushed p), flushResult p, bit (datasync p)]
        expected = interpret p (xfsSyncFile (datasync p))
    actual <- withArray raw $ \args -> allocaArray 16 $ \events -> alloca $ \len -> do
      ret <- oracle args events len
      count <- peek len
      unless (count >= 0 && count <= 16) $ fail "invalid trace length"
      trace <- peekArray (fromIntegral count) events
      pure (trace, ret)
    unless (actual == expected) $ fail (show p ++ "\nC: " ++ show actual ++ "\nHaskell: " ++ show expected)
  putStrLn "XFS C/Haskell call order, datasync forwarding and return agree across supplied boundary environments."
  putStrLn "This does not validate helper effects or feasibility of response combinations."
