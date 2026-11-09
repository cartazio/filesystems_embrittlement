-- Author: Carter Schonwald
module Main where
import BtrfsCompletion
import FileWriteback
import qualified OrderedErrorObject as W
import qualified OrderedRemovalObject as O
import qualified ErrorMachine as E
import qualified Data.Set as S
import Control.Monad (unless)
import LinuxResult

must :: Maybe a -> a
must = maybe (error "unexpected suspension") id

main :: IO ()
main = do
  let e = OrderedExtent 1
      writer = E.Actor 1
      finish bytes ok w = snd (must (W.run writer Nothing w (expandErrorRecording (finishIO e bytes ok))))
      partial = finish 2048 True W.initial
      failed = finish 2048 False partial
      obj = W.extent failed
      (observed,_) = must (W.run (E.Actor 2) (Just (E.FileId 1)) failed observeError)
      nocowInitial = W.initial {W.extent=(W.extent W.initial) {O.noCow=True}}
      nocow = W.extent (finish 4096 False nocowInitial)
      badAccounting = W.extent (finish 8192 True W.initial)
      check label ok = unless ok (error label)
  check "partial IO does not queue finalizer"
    (O.bytesLeft (W.extent partial)==2048 && not (O.ioDone (W.extent partial)) && O.queuedWorkers (W.extent partial)==0)
  check "last failed IO queues worker but does not complete metadata"
    (O.bytesLeft obj==0 && O.ioDone obj && not (O.complete obj)
      && O.orderedFailed obj && O.cowWriteError obj && O.queuedWorkers obj==1
      && O.extentRefs obj==2 && O.conditionalWakeCalls obj==1 && S.null (O.locks obj))
  case W.run (E.Actor 2) Nothing failed (perform (WaitOrderedComplete e)) of
    Nothing -> pure ()
    Just _ -> error "IO_DONE incorrectly satisfied COMPLETE wait"
  check "failure publishes real mapping error" (observed==Left EIO)
  check "NOCOW failure does not set COW error" (O.orderedFailed nocow && not (O.cowWriteError nocow))
  check "over-accounting warns and clamps, as source does"
    (O.accountingWarnings badAccounting==1 && O.bytesLeft badAccounting==0 && O.queuedWorkers badAccounting==1)
  putStrLn "Partial IO -> failed last IO -> IO_DONE + queued worker + mapping EIO; COMPLETE waiter stays suspended."
