{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald
module Main where
import FileWriteback
import BtrfsLogAttachment
import BtrfsCompletion (removeExtent)
import qualified OrderedRemovalObject as O
import qualified Data.Set as S
import Control.Monad (unless)

data Cut = BeforeLock | BeforeIncrement

atCut :: Cut -> O.Object -> Program a -> (O.Object,Program a)
atCut _ _ (Done _) = error "returned before scheduling cut"
atCut BeforeLock s p@(Request (LockOrderedObject OrderedTreeLock) _) = (s,p)
atCut BeforeIncrement s p@(Request (IncrementPendingOrdered _) _) = (s,p)
atCut cut s (Request op k) = case O.meaning s op of
  O.Answer answer s' -> atCut cut s' (k answer)
  O.AwaitingComplete _ -> error "unexpected attachment wait"

finish :: O.Object -> Program a -> (a,O.Object)
finish s p = case O.run s p of
  O.Finished a s' -> (a,s')
  O.Suspended _ _ _ -> error "unexpected suspended execution"

main :: IO ()
main = do
  let e = OrderedExtent 1
      entry = O.unloggedInitial {O.logContextMember=True,O.extentRefs=2}
      attach = attachEntry (RunningTransaction 1) e
      check label ok = unless ok (error label)
      (gap,rest) = atCut BeforeIncrement entry attach
  check "bit set before counter increment, while holding tree lock"
    (O.logged gap && O.pending gap && O.pendingCount gap==0
      && not (O.logContextMember gap) && O.extentRefs gap==2
      && S.member OrderedTreeLock (O.locks gap))
  let ((),attached) = finish gap rest
      ((),removed) = finish attached (removeExtent e)
  check "attachment creates exactly one obligation and releases context ref"
    (O.pending attached && O.pendingCount attached==1 && O.extentRefs attached==1
      && S.null (O.locks attached))
  check "removal discharges that obligation"
    (O.complete removed && not (O.pending removed) && O.pendingCount removed==0
      && O.transactionWake removed)
  -- First test sees incomplete; removal then wins the tree lock. The second
  -- test must see completion and refrain from attaching a new obligation.
  let (beforeLock,afterTest) = atCut BeforeLock entry attach
      ((),completed) = finish beforeLock (removeExtent e)
      ((),raced) = finish completed afterTest
  check "second completion check closes the attachment/removal race"
    (O.complete raced && O.logged raced && not (O.pending raced)
      && O.pendingCount raced==0 && not (O.transactionWake raced)
      && O.extentRefs raced==1 && S.null (O.locks raced))
  let ((),failedRemoval) = finish (entry {O.orderedFailed=True}) (removeExtent e)
      ((),alreadyDone) = finish failedRemoval attach
  check "complete failed entry is released without IOERR propagation or attachment"
    (O.orderedFailed alreadyDone && O.logged alreadyDone
      && not (O.logContextMember alreadyDone) && O.extentRefs alreadyDone==1
      && not (O.pending alreadyDone) && O.pendingCount alreadyDone==0)
  putStrLn "Attachment: pending-bit/counter gap; balanced removal; removal between completion tests; completed failed entry released."
