{-# LANGUAGE DeriveFunctor #-}
-- Author: Carter Schonwald.
-- Exact control/environment keys relative to ONE indexJumps-validated program.
-- Static bodies are identified by their unique owner/point, not duplicated in
-- every key. Choosing a non-injective datum key explicitly abstracts values.
module CPSStateKey (ControlKey, controlKey) where
import qualified ParLet as P
import qualified Data.IntMap.Strict as I
import qualified CPSMachine as K
import qualified LocalANF as A
import qualified Data.Map.Strict as M

data ValueKey v = Datum v | Global A.Symbol | Record A.V (M.Map A.V (ValueKey v))
                | Entry A.Owner (M.Map A.V (ValueKey v)) | ParEntry (P.Plan ())
  | Resume K.Point (P.Plan ()) [ValueKey v] (ValueKey v) (I.IntMap (ValueKey v)) Int | Halt
  deriving (Eq,Ord,Show,Functor)
data ControlKey v = At K.Point (M.Map A.V (ValueKey v))
                  | Call K.Point (ValueKey v) [ValueKey v] | Finished v
  deriving (Eq,Ord,Show,Functor)

controlKey :: (v -> k) -> K.Control op v -> ControlKey k
controlKey datum control = case control of
  K.Running point env _ -> At point (M.map value env)
  K.Calling point target args -> Call point (value target) (map value args)
  K.Finished result -> Finished (datum result)
  where
    value (K.Data v) = Datum (datum v)
    value (K.GlobalEntry name) = Global name
    value (K.RecordValue self _ env) = Record self (M.map value env)
    value (K.LocalEntry owner _ _ env) = Entry owner (M.map value env)
    value (K.ParEntryValue p) = ParEntry p
    value (K.ResumeOperand point p entries join done slot) =
      Resume point p (map value entries) (value join) (I.map value done) slot
    value K.Halt = Halt
