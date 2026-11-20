-- Author: Carter Schonwald. Scalar/SMT interpretation of the jump-only syntax.
-- CPSMachine supplies control; this particular domain supplies named-pointer
-- storage, symbolic ite merging, expansion policy, and an unfolding bound.
module CPSFlow (run,runWith,runWithOrder) where
import LocalCPS (Function)
import qualified LocalANF as A
import qualified CFlow as C
import qualified CPSMachine as M
import CFrontend (Op)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Cont (ContT(..), runContT)

type Answer r = Either String r

run :: [Function Op] -> C.Branch r -> Int -> A.Symbol -> [C.Val] -> C.Heap
    -> (C.Val -> C.Heap -> Answer r) -> Answer r
run = runWith C.primitive C.boundary

runWith :: C.OpOn h -> C.BoundaryOn h r -> [Function Op] -> C.Branch r -> Int -> A.Symbol -> [C.Val] -> h
        -> (C.Val -> h -> Answer r) -> Answer r
runWith = runWithOrder (const (Left "par-let requires an order interpretation"))

runWithOrder :: ([Answer r] -> Answer r) -> C.OpOn h -> C.BoundaryOn h r -> [Function Op]
             -> C.Branch r -> Int -> A.Symbol -> [C.Val] -> h
             -> (C.Val -> h -> Answer r) -> Answer r
runWithOrder choose operation external fs branch fuel name args heap done = do
  book <- fault (M.program fs)
  runContT (drive book fuel (M.start name args,heap)) (uncurry done)
  where
    fault = either (Left . show) Right
    domain = M.Domain
      { M.literal = \lit -> pure $ case lit of
          M.IntegerLiteral w n -> C.value w n
          M.AddressLiteral s -> C.P (show s)
          M.NullLiteral _ -> C.P "null"
          M.UnitLiteral -> C.U A.Void
      , M.coerce = \ty v -> lift (C.conv False ty v)
      , M.operation = \_ _ op vs h -> lift (operation op vs h)
      , M.condition = \_ v h -> ContT $ \k -> branch v (\b -> k (b,h))
      , M.chooseOperand = \_ slots h -> ContT $ \k -> choose [k (i,h) | i<-slots]
      , M.selection = \_ _ _ _ -> lift (Left "CPS switch execution not implemented")
      , M.global = \_ s vs definition h -> case definition of
          Just _ -> pure (M.Expand,h)
          Nothing -> case reverse vs of
            k:revargs -> do
              actual <- lift (fault (mapM M.datum (reverse revargs)))
              ContT $ \resume -> external s actual h $ \v h' ->
                resume (M.Transfer k [M.Data v],h')
            [] -> lift (Left "external jump lacks continuation argument")
      }
    drive book remaining config@(control,h) = case control of
      M.Finished result -> pure (result,h)
      _ -> do
        nextFuel <- case control of
          M.Calling {} | remaining<=0 -> lift (Left "CPS unfolding bound reached")
                       | otherwise -> pure (remaining-1)
          _ -> pure remaining
        next <- M.step domain book config >>= lift . fault
        drive book nextFuel next
