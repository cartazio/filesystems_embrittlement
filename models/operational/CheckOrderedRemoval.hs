-- Author: Carter Schonwald
module Main where
import OrderedRemovalObject
import BtrfsCompletion
import FileWriteback
import Control.Monad (unless)
import qualified Data.Set as S

finished :: Execution a -> (a,Object)
finished (Finished a s) = (a,s)
finished (Suspended _ _ _) = error "expected completed computation"

main :: IO ()
main = do
  let e = OrderedExtent 1
      (middle,rest) = untilComplete initial (removeExtent e)
      -- A second handle denotes e, not a cloned object. SC predicate read.
      ((),observed) = finished (run middle (perform (WaitOrderedComplete e)))
      ((),final) = finished (run observed rest)
      ((),once) = finished (run initial (markError e))
      ((),twice) = finished (run once (markError e))
      check label ok = unless ok (error label)
  check "publication precedes transaction discharge and wake"
    (complete middle && not (inTree middle) && pendingCount middle==1
      && inRoot middle && not (extentWake middle))
  check "observer sees same object without modifying it" (observed==middle)
  case run initial (perform (WaitOrderedComplete e) >> perform (ReadOrderedIOError e)) of
    Finished _ _ -> error "unsatisfied wait returned"
    Suspended target blocked continuation -> do
      check "suspension preserves identity and state" (target==e && blocked==initial)
      case run (blocked {extentWake=True}) continuation of
        Finished _ _ -> error "notification mistaken for predicate"
        Suspended _ _ _ -> pure ()
      let (failed,after) = finished (run middle continuation)
      check "same continuation resumes on later object state" (not failed && after==middle)
  check "removal finishes accounting, membership, references and notification"
    (pendingCount final==0 && transactionRefs final==1 && transactionWake final
      && rootCount final==0 && not (rootListed final) && not (inRoot final)
      && extentWake final && S.null (locks final) && outstanding final==0
      && orderedBytes final==0 && releasedMetadata final==[(4096,False)])
  check "ordered IOERR publishes mapping error only on first marking"
    (orderedFailed twice && publishedErrors twice==1)
  putStrLn "SC schedule: COMPLETE observed with pending=1 and no extent wake; resumed removal reaches pending=0 and wake."
  putStrLn "Object identity, lock requirements, accounting and one-time error publication checked."
  putStrLn "Unmet predicate suspends; wake alone does not release it; later COMPLETE resumes the retained continuation."
