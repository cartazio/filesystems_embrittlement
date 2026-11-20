-- Author: Carter Schonwald. The same scalar/control interpreter, with
-- layout-resolved shared storage instead of independent named cells.
module CByteFlow (operations) where
import CFrontend (Op(..),atomicAccess)
import qualified CData as D
import qualified CFlow as C
import qualified CObjectBytes as O
import qualified CRecordLayout as L
import qualified LocalANF as A
import qualified Language.C as LC
import qualified Data.Map.Strict as M
import Control.Monad (unless)

operations :: L.Layout -> Either String (C.OpOn O.Memory)
operations layout = do
  unless (L.target layout=="x86_64-unknown-linux-gnu")
    (Left "byte execution requires the x86-64 Linux LP64 little-endian target")
  pure interpret
  where
    interpret op args h = case (op,args) of
      (Member p,[C.ObjectRef r]) -> project False p r
      (AddressMember p,[C.ObjectRef r]) -> project True p r
      (Load _ m,_) | atomicAccess m -> atomicUnsupported
      (Store _ m,_) | atomicAccess m -> atomicUnsupported
      (AtomicModify {},_) -> atomicUnsupported
      (Load (A.Bits w) _,[C.ObjectRef r]) -> do
        n <- O.loadInteger (toInteger w) r h
        unless (w/=1 || n==0 || n==1) (Left "unsupported _Bool object representation")
        pure (C.value w n,h)
      (Store (A.Bits w) _,[C.ObjectRef r,v]) -> do
        stored <- C.conv False (A.Bits w) v
        case stored of
          C.B _ _ (Just n) -> do
            (x,h') <- O.storeInteger (toInteger w) r n h
            pure (C.value w x,h')
          _ -> Left "byte store needs a concrete integer"
      (Binary _ cmp,[C.ObjectRef x@(O.Address _ _),C.ObjectRef y@(O.Address _ _)]) | equality cmp ->
        bool ((x==y)==(cmp==LC.CEqOp))
      (Binary _ cmp,[C.ObjectRef (O.Address _ _),C.P "null"]) | equality cmp -> bool (cmp==LC.CNeqOp)
      (Binary _ cmp,[C.P "null",C.ObjectRef (O.Address _ _)]) | equality cmp -> bool (cmp==LC.CNeqOp)
      (Unary LC.CNegOp,[C.ObjectRef (O.Address _ _)]) -> bool False
      (Convert {},_) -> scalar
      (Binary {},_) -> scalar
      (Unary {},_) -> scalar
      (Uninitialized {},_) -> scalar
      _ -> Left ("unsupported byte-storage operation: "++show (op,args))
      where
        atomicUnsupported = Left "atomic representation not established for byte storage"
        project takeAddress p r = do
          v <- L.view layout p
          location <- O.member h takeAddress (D.signedField p) v r
          pure (C.ObjectRef location,h)
        scalar = do (v,_) <- C.primitive op args M.empty; pure (v,h)
        bool b = pure (C.value 32 (if b then 1 else 0),h)
        equality cmp = cmp==LC.CEqOp || cmp==LC.CNeqOp
