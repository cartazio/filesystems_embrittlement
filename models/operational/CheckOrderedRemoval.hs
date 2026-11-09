-- Author: Carter Schonwald
module Main where
import OrderedRemovalObject
import BtrfsCompletion
import FileWriteback
import Control.Monad (unless)
import qualified Data.Set as S

main :: IO ()
main = do
  let e = OrderedExtent 1
      (middle,rest) = untilComplete initial (removeExtent e)
      -- A second handle denotes e, not a cloned object. SC predicate read.
      ((),observed) = meaning middle (WaitOrderedComplete e)
      ((),final) = run observed rest
      ((),once) = run initial (markError e)
      ((),twice) = run once (markError e)
      check label ok = unless ok (error label)
  check "publication precedes transaction discharge and wake"
    (complete middle && not (inTree middle) && pendingCount middle==1
      && inRoot middle && not (extentWake middle))
  check "observer sees same object without modifying it" (observed==middle)
  check "removal finishes accounting, membership, references and notification"
    (pendingCount final==0 && transactionRefs final==1 && transactionWake final
      && rootCount final==0 && not (rootListed final) && not (inRoot final)
      && extentWake final && S.null (locks final) && outstanding final==0
      && orderedBytes final==0 && releasedMetadata final==[(4096,False)])
  check "ordered IOERR publishes mapping error only on first marking"
    (orderedFailed twice && publishedErrors twice==1)
  putStrLn "SC schedule: COMPLETE observed with pending=1 and no extent wake; resumed removal reaches pending=0 and wake."
  putStrLn "Object identity, lock requirements, accounting and one-time error publication checked."
