{-# LANGUAGE GADTs #-}
{-# LANGUAGE ForeignFunctionInterface #-}
-- Author: Carter Schonwald. Original-C / Haskell caller comparison.
module Main where
import BtrfsFsync
import LinuxResult
import Foreign (Ptr,alloca,allocaArray,peek,peekArray,withArray)
import Foreign.C.Types (CInt(..))
import Control.Monad (forM_,unless)

foreign import ccall unsafe "oracle_btrfs"
  oracle :: Ptr CInt -> Ptr CInt -> Ptr CInt -> IO CInt

decode :: CInt -> Result
decode 0 = Right ()
decode n = Left (OtherErrno (fromIntegral (-n)))
encode :: Result -> CInt
encode (Right ()) = 0
encode (Left e) = negate $ case e of
  EIO -> 5; ENOSPC -> 28; EROFS -> 30; ENOMEM -> 12; OtherErrno n -> fromIntegral n

interpret :: [CInt] -> ([CInt],CInt)
interpret inputs = go False 0 btrfsSyncFile
  where
    at n = inputs !! n
    bit n = at n /= 0
    transaction n = case decode (at n) of Left e -> Left e; Right () -> Right (Transaction 1)
    go :: Bool -> Int -> Step -> ([CInt],CInt)
    go _ _ (Returned r) = ([],encode r)
    go scratch starts (Await op k) =
      let next events answer = continue scratch starts events answer
          continue s n events answer = let (rest,r) = go s n (k answer) in (events++rest,r)
      in case op of
        IsDioWriteStub -> next [] (bit 0)
        ClearJournalInfo -> next [] ()
        InitLogContext -> next [1] ()
        StartOrderedOps -> continue scratch (starts+1) [2] (decode (at (starts+1)))
        LockInodeAndMmap skip -> next [if skip then 3 else 5] ()
        UnlockInodeAndMmap skip -> next [if skip then 4 else 6] ()
        NeedsFullSync -> next [7] (bit 3)
        IsZoned -> next [8] (bit 4)
        WaitOrderedRange -> next [9] (decode (at 5))
        ClearCowWriteError -> next [10] ()
        GetOrderedExtentsForLogging -> next [11] ()
        WaitMappingWriteback -> next [12] (decode (at 6))
        TestAndClearCowWriteError -> next [13] (bit 7)
        SkipInodeLogging -> next [14] (bit 8)
        ClearNeedsFullSync -> next [15] ()
        InitScratch -> continue (bit 11) starts [16] ()
        StartTransaction -> next [17] (transaction 9)
        MarkInFsync _ -> next [] ()
        LogDentrySafe _ -> next [18] (fromIntegral (at 10))
        ReleaseScratchIfPresent -> continue False starts [19 | scratch] ()
        ReleaseLogExtents -> next [21] ()
        EndTransaction _ -> next [22] (decode (at 12))
        SyncLog _ -> next [23] (decode (at 13))
        AttachTransactionBarrier -> next [24] (transaction 14)
        CommitTransaction _ -> next [25] (decode (at 15))
        FreeScratch -> next [if scratch then 19 else 20] ()
        CheckAndAdvanceWritebackError -> next [26] (decode (at 16))

main :: IO ()
main = do
  let set n value xs = take n xs ++ [value] ++ drop (n+1) xs
      -- All Boolean branch contexts, varied logging/fallback responses, plus
      -- each error-return boundary against every such context. Other helpers
      -- remain supplied: this does not prove their combination reachable.
      contexts = [[skip,0,0,full,zoned,0,0,cow,skipLog,0,logged,scratch,0,synced,attached,0,0]
        | skip <- [0,1], full <- [0,1], zoned <- [0,1], cow <- [0,1], skipLog <- [0,1],
          scratch <- [0,1], logged <- [0,256,-5,-4096], synced <- [0,-5], attached <- [0,-2,-30]]
      inputs = [set n value context | context <- contexts,
        n <- [1,2,5,6,9,12,15,16], value <- [0,-5,-12,-28,-30]]
  forM_ inputs $ \p -> do
    actual <- withArray p $ \args -> allocaArray 64 $ \events -> alloca $ \len -> do
      r <- oracle args events len
      count <- peek len
      unless (count >= 0 && count <= 64) (fail "invalid C trace length")
      trace <- peekArray (fromIntegral count) events
      pure (trace,r)
    let expected = interpret p
    unless (actual == expected) (fail (show p ++ "\nC: " ++ show actual ++ "\nHaskell: " ++ show expected))
  putStrLn "Btrfs original C / Haskell agree on ordered helper calls, cleanup and return across supplied contexts."
  putStrLn "C range assertions checked full-file normalization; helper semantics/concurrency remain outside this comparison."
