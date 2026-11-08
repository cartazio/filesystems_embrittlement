-- Author: Carter Schonwald. Named state witnesses, not a filesystem model.
module Main where

import Control.Monad (unless)
import Data.Word (Word32)
import Errseq

code :: Word32 -> ErrorCode
code n = case errorCode n of
  Just e -> e
  Nothing -> error "Invalid example errno"

finishSet :: Word32 -> SetPC -> Word32
finishSet shared (SetDone _) = shared
finishSet shared pc = uncurry finishSet (stepSet shared pc)

finishAdvance :: Word32 -> AdvancePC -> (Word32, Int, Word32)
finishAdvance shared (AdvanceDone ret cursor) = (shared, ret, cursor)
finishAdvance shared pc = uncurry finishAdvance (stepAdvance shared pc)

main :: IO ()
main = do
  let ioFailure = finishSet 0 (startSet (code 5))
      (_, readerLoaded) = stepAdvance ioFailure (AdvanceRead 0)
      spaceFailure = finishSet ioFailure (startSet (code 28))
      (afterCAS, readerStore) = stepAdvance spaceFailure readerLoaded
      (shared, reported, cursor) = finishAdvance afterCAS readerStore
      (shared2, reported2, cursor2) = finishAdvance shared (AdvanceRead cursor)
      (_, coalesced, _) = finishAdvance spaceFailure (AdvanceRead 0)
  unless (reported == -5 && reported2 == -28 && coalesced == -28
          && afterCAS == spaceFailure && cursor /= shared
          && cursor2 == shared2 && sample spaceFailure == 0) $
    fail "Errseq state witness disagrees with the source-derived transitions"
  putStrLn "Reader starts observing EIO:"
  print (view ioFailure, readerLoaded)
  putStrLn "Writer records ENOSPC before reader compare/exchange:"
  print (view spaceFailure)
  putStrLn "Reader loses compare/exchange, returns EIO with its older cursor:"
  print (view shared, reported, view cursor)
  putStrLn "Next observation returns ENOSPC and catches cursor up:"
  print (view shared2, reported2, view cursor2)
  putStrLn "If nobody observed between the two writes, only ENOSPC is reported:"
  print coalesced
