-- Author: Carter Schonwald
module Main where
import BtrfsCompletion
import FileWriteback
import qualified OrderedErrorObject as W
import qualified OrderedRemovalObject as O
import qualified ErrorMachine as E
import LinuxResult
import Control.Monad (unless)

must :: Maybe a -> a
must = maybe (error "unexpected suspension") id

main :: IO ()
main = do
  let e = OrderedExtent 1
      actor = E.Actor 1
      run p w = must (W.run actor Nothing w (expandErrorRecording p))
      -- A lookup/waiter retains a reference across worker and tree removal.
      ((),held) = run (perform (GetOrderedExtent e)) W.initial
      ((),failed) = run (finishIO e 4096 False) held
      (result,final) = run (finishIfAlreadyFailed e) failed
      obj = W.extent final
      check label ok = unless ok (error label)
  check "failed worker removes unusable maps before completion"
    (result==Just (Left EIO) && not (O.extentMapsPresent obj) && O.complete obj)
  check "ordinary COW releases reservations and worker/tree references"
    (O.reservationFreed obj && O.qgroupFreed obj && O.biocsCleaned obj
      && O.extentRefs obj==1 && O.clearedBits obj==[DelallocNew,Defrag])
  let special change = snd (run (finishIfAlreadyFailed e) (failed {W.extent=change (W.extent failed)}))
      nocow = W.extent (special (\s -> s {O.noCow=True}))
      prealloc = W.extent (special (\s -> s {O.preallocated=True}))
      discard = W.extent (special (\s -> s {O.discardSync=True,O.discardResult=Left EIO}))
  check "NOCOW and preallocation avoid freeing an ordinary COW reservation"
    (not (O.reservationFreed nocow) && not (O.reservationFreed prealloc)
      && null (O.clearedBits nocow) && O.clearedBits prealloc==[Defrag])
  check "discard failure does not skip reservation release or completion"
    (O.discards discard==1 && O.reservationFreed discard && O.complete discard)
  case W.run (E.Actor 2) Nothing final (perform (WaitOrderedComplete e)) of
    Just ((),_) -> pure ()
    _ -> error "retained waiter did not complete"
  let (unsupported,_) = run (finishIfAlreadyFailed e) W.initial
  check "success branch remains explicitly unhandled" (unsupported==Nothing)
  putStrLn "Failed IO -> failed finalizer -> extent maps dropped, reservations handled, COMPLETE published, waiter reference retained."
