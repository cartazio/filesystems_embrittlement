{-# LANGUAGE ForeignFunctionInterface #-}
-- Author: Carter Schonwald. Differential insertion-policy/side-effect check.
module Main where

import BlockFlush
import Control.Monad (forM_, unless)
import qualified Data.Set as S
import Foreign (Ptr, allocaArray, peekArray, withArray)
import Foreign.C.Types (CInt (..))

foreign import ccall unsafe "oracle_block_flush"
  oracle :: Ptr CInt -> Ptr CInt -> IO ()

encode :: Insertion -> [CInt]
encode insertion = case insertion of
  EndImmediately flags _ -> [1, bits flags, 0, 0, 1, 0]
  DirectData flags -> [0, bits flags, 0, 0, 0, 0]
  StartDataWithPostflush flags state -> [0, bits flags, mask state, 1, 0, 1]
  StartSequence flags action -> case action of
    QueueFlush _ state -> [1, bits flags, mask state, 0, 0, 1]
    _ -> error "unexpected initial sequenced action"
  where
    bits flags = 8 + (if preflush flags then 1 else 0)
      + (if fua flags then 2 else 0) + (if synchronous flags then 4 else 0)
    mask = sum . map phaseBit . S.toList . completed
    phaseBit Preflush = 1
    phaseBit DataWrite = 2
    phaseBit Postflush = 4

main :: IO ()
main = do
  let choices = [False, True]
      bit b = if b then 1 else 0
  forM_ [(c,f,d,p,u,s) | c <- choices, f <- choices, d <- choices,
         p <- choices, u <- choices, s <- choices] $ \(cache,native,hasData,pre,force,sync) -> do
    let raw = map bit [cache,native,hasData,pre,force,sync]
        expected = encode (insertFlush (Features cache native) hasData (Flags pre force sync))
    actual <- withArray raw $ \inputs -> allocaArray 6 $ \output -> do
      oracle inputs output
      peekArray 6 output
    unless (actual == expected) $ fail (show raw ++ " C=" ++ show actual ++ " HS=" ++ show expected)
  putStrLn "Original blk_insert_flush agrees on consumed/direct disposition, driver flags, sequence mask, in-flight count and completion."
  putStrLn "Shared flush-queue execution is stubbed; this checks insertion decisions only."
