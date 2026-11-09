-- Author: Carter Schonwald
module Main where
import OrderedErrorObject
import BtrfsCompletion (markError)
import FileWriteback
import qualified OrderedRemovalObject as O
import qualified ErrorMachine as E
import qualified Errseq
import qualified Data.Map.Strict as M
import Control.Monad (unless)
import LinuxResult

must :: Maybe a -> a
must = maybe (error "unexpected blocked call in selected schedule") id

main :: IO ()
main = do
  let writer = E.Actor 1
      otherWriter = E.Actor 2
      reader = E.Actor 3
      file = Just (E.FileId 1)
      marking = expandErrorRecording (markError (OrderedExtent 1))
      (flagged,publication) = must (step writer Nothing initial marking)
      -- A second marker sees IOERR already set and returns without publishing.
      ((),secondReturned) = must (run otherWriter Nothing flagged marking)
      (early,observedEarly) = must (run reader file secondReturned observeError)
      ((),published) = must (run writer Nothing observedEarly publication)
      (later,consumed) = must (run reader file published observeError)
      ((),remarked) = must (run otherWriter Nothing consumed marking)
      (again,final) = must (run reader file remarked observeError)
      check label ok = unless ok (error label)
  check "extent flag and mapping publication are separate"
    (O.orderedFailed (extent flagged) && early==Right () && secondReturned==flagged)
  check "original marker later publishes EIO through existing errseq semantics"
    (later==Left EIO && Errseq.errno (Errseq.view (E.superblocks (errors published) M.! E.SuperId 1))==5)
  check "remarking the same extent does not republish consumed error"
    (again==Right () && O.publishedErrors (extent final)==0)
  putStrLn "IOERR flag -> second marker returns -> observer sees success -> first marker publishes -> observer sees EIO -> remark does not republish."
