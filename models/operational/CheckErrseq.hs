{-# LANGUAGE ForeignFunctionInterface #-}
-- Author: Carter Schonwald. Compare shared state, cursor and return against C.
module Main where

import Control.Monad (forM_, unless)
import Data.Word (Word32)
import Errseq
import Foreign (Ptr, allocaArray, peekArray)
import Foreign.C.Types (CInt (..))

foreign import ccall unsafe "oracle_errseq"
  oracle :: CInt -> Word32 -> Word32 -> Word32 -> CInt -> Word32 -> Ptr Word32 -> IO ()

runSet :: Maybe Word32 -> Word32 -> SetPC -> (Word32, Word32)
runSet _ shared (SetDone ret) = (shared, ret)
runSet interference shared pc =
  let (current, remaining) = case (pc, interference) of
        (SetCAS {}, Just other) -> (other, Nothing)
        _ -> (shared, interference)
      (next, pc') = stepSet current pc
  in runSet remaining next pc'

runAdvance :: Maybe Word32 -> Word32 -> AdvancePC -> (Word32, Int, Word32)
runAdvance _ shared (AdvanceDone ret cursor) = (shared, ret, cursor)
runAdvance interference shared pc =
  let (current, remaining) = case (pc, interference) of
        (AdvanceCAS {}, Just other) -> (other, Nothing)
        _ -> (shared, interference)
      (next, pc') = stepAdvance current pc
  in runAdvance remaining next pc'

expected :: CInt -> Word32 -> Word32 -> Word32 -> Maybe Word32 -> [Word32]
expected operation initial cursor e interference = case operation of
  0 -> case errorCode e of
    Nothing -> error "Invalid test errno"
    Just code -> let (shared, ret) = runSet interference initial (startSet code)
                 in [shared, cursor, ret]
  1 -> [initial, cursor, sample initial]
  2 -> [initial, cursor, fromIntegral (check initial cursor)]
  3 -> let (shared, ret, nextCursor) = runAdvance interference initial (AdvanceRead cursor)
       in [shared, nextCursor, fromIntegral ret]
  _ -> error "Invalid test operation"

main :: IO ()
main = do
  -- Includes initial, unseen, seen, later-counter and wrapping-counter words.
  -- Some supplied bit patterns/cursor pairs need not share a reachable history.
  let wordsToCheck = [0, 5, 28, 4095, 4101, 4124, 12293, 0xffffe005, 0xfffff005]
      cases = [(op, s, c, e, interference)
              | op <- [0..3], s <- wordsToCheck, c <- wordsToCheck
              , e <- [5, 28, 4095], interference <- Nothing : map Just wordsToCheck]
  forM_ cases $ \test@(op, initial, cursor, e, interference) -> do
    actual <- allocaArray 3 $ \out -> do
      let (flag, other) = case interference of
            Nothing -> (0, 0)
            Just n -> (1, n)
      oracle op initial cursor e flag other out
      peekArray 3 out
    let wanted = expected op initial cursor e interference
    unless (actual == wanted) $
      fail (show test ++ "\nC: " ++ show actual ++ "\nHaskell: " ++ show wanted)
  putStrLn "C/Haskell agreement: set, sample, check, advance; shared word, cursor, return."
  putStrLn "Includes first-CAS interference, unseen error replacement, and counter wrap."
  let wrap = expected 0 0xfffff005 4101 5 Nothing
  putStrLn $ "Wrap witness [shared,cursor,debug-return]: " ++ show wrap
