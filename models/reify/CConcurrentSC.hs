-- Author: Carter Schonwald.
-- A concrete, sequentially consistent named-cell interpretation of LocalCPS.
-- Not LKMM, C data-race UB, real kernel locking, or a byte-addressed heap.
-- Fixed threads; each modeled memory/synchronization operation is one event.
module CConcurrentSC
  ( Thread(..), Access(..), Action(..), Event(..), Shared(..), System(..),
    Key, key, program, start, successors, results ) where
import qualified CFlow as C
import CFrontend (Op(..),AccessMode(..),Update)
import qualified LocalANF as A
import qualified LocalCPS as L
import qualified CPSMachine as K
import CPSStateKey (ControlKey,controlKey)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Control.Monad (unless)
import Control.Monad.Trans.Except (ExceptT,runExceptT,throwE)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Writer.Strict (WriterT,runWriterT,tell)

newtype Thread = Thread Int deriving (Eq,Ord,Show)
data Access = Source AccessMode | ReadOnce deriving (Eq,Ord,Show)
data Action = Read Access String C.Val | Write AccessMode String C.Val
            | Modify AccessMode Update String C.Val C.Val
            | CompareExchange String C.Val C.Val C.Val Bool
            | ClearBit String Integer C.Val C.Val
            | ChooseOperand Int | Acquire String | Release String | Return C.Val deriving (Eq,Show)
data Event = Event Thread (Maybe K.Point) Action deriving (Eq,Show)
data Shared = Shared { cells :: C.Heap, locks :: M.Map String Thread } deriving (Eq,Show)
data System = System { threads :: M.Map Thread (K.Control Op C.Val), shared :: Shared }
  deriving Show
type Key = (M.Map Thread (ControlKey String),M.Map String String,M.Map String Thread)
key :: System -> Key
key (System ts (Shared heap owners)) = (M.map (controlKey show) ts,M.map show heap,owners)

program :: [L.Function Op] -> Either String (K.Program Op)
program = either (Left . show) Right . K.program

start :: [(A.Symbol,[C.Val])] -> C.Heap -> System
start entries heap = System (M.fromList
  [(Thread n,K.start name args) | (n,(name,args))<-zip [0..] entries]) (Shared heap M.empty)

results :: System -> M.Map Thread C.Val
results = M.mapMaybe done . threads where
  done (K.Finished v) = Just v
  done _ = Nothing

data Stop = Blocked | Unsupported String deriving Show
type Step = WriterT [Event] (ExceptT Stop [])
checked :: Either String a -> Step a
checked = either (lift . throwE . Unsupported) pure
fault :: Either K.Fault a -> Step a
fault = either (lift . throwE . Unsupported . show) pure

domain :: Thread -> K.Domain Step Op C.Val Shared
domain thread = K.Domain
  { K.literal = \lit -> pure $ case lit of
      K.IntegerLiteral w n -> C.value w n
      K.NullLiteral _ -> C.P "null"
      K.AddressLiteral name -> C.P (show name)
      K.UnitLiteral -> C.U A.Void
  , K.coerce = \ty v -> checked (C.conv False ty v)
  , K.operation = \point _ op args state -> do
      (value,heap) <- checked (C.primitive op args (cells state))
      case (op,args) of
        (Load _ vol,[C.P address]) -> emit point (Read (Source vol) address value)
        (AtomicModify _ mode upd,[C.P address,_]) -> do
          old<-checked (maybe (Left "atomic modification missing cell") Right (M.lookup address (cells state)))
          emit point (Modify mode upd address old value)
        (Store _ vol,[C.P address,_]) -> emit point (Write vol address value)
        _ -> pure ()
      pure (value,state {cells=heap})
  , K.condition = \_ v state -> do
      b <- checked (C.concreteBranch v Right)
      pure (b,state)
  , K.chooseOperand = \point slots state -> do
      i<-lift(lift slots)
      emit point (ChooseOperand i)
      pure(i,state)
  , K.selection = \_ v cases state -> case v of
      C.B width _ (Just n) -> case [c | c<-S.toList cases,c `mod` (2^width)==n] of
        [] -> pure (Nothing,state)
        [c] -> pure (Just c,state)
        _ -> checked (Left "switch keys collide after width conversion")
      _ -> checked (Left "SC selection needs a concrete integer")
  , K.global = \point name args definition state -> case definition of
      Just _ -> pure (K.Expand,state)
      Nothing -> do
        actuals <- case reverse args of
          _:rest -> fault (mapM K.datum (reverse rest))
          [] -> checked (Left "external call has no return entry")
        (reply,next) <- external point name actuals state
        choice <- fault (K.returning args reply)
        pure (choice,next)
  }
  where
    emit point action = tell [Event thread (Just point) action]
    external point name args state@(Shared heap owners) = case (name,args) of
      (A.External "spin_lock",[C.P address]) -> case M.lookup address owners of
        Just _ -> lift (throwE Blocked)
        Nothing -> do
          emit point (Acquire address)
          pure (C.U A.Void,state {locks=M.insert address thread owners})
      (A.External "spin_unlock",[C.P address]) -> do
        unless (M.lookup address owners==Just thread) (checked (Left "unlock by nonowner"))
        emit point (Release address)
        pure (C.U A.Void,state {locks=M.delete address owners})
      (A.External "__reify_read_once_errseq",[C.P address]) -> do
        (v,h) <- checked (C.primitive (Load (A.Bits 32) VolatileAccess) args heap)
        emit point (Read ReadOnce address v)
        pure (v,state {cells=h})
      (A.External "cmpxchg",[C.P address,expected,new]) -> do
        old <- checked (maybe (Left "cmpxchg missing cell") Right (M.lookup address heap))
        success <- case (old,expected,new) of
          (C.B w _ (Just a),C.B v _ (Just b),C.B u _ (Just _)) | w==v && v==u -> pure (a==b)
          _ -> checked (Left "SC cmpxchg needs matching concrete integers")
        let h=if success then M.insert address new heap else heap
        emit point (CompareExchange address expected new old success)
        pure (old,state {cells=h})
      (A.External "clear_bit",[C.B _ _ (Just bit),C.P address]) -> do
        unless (bit>=0) (checked (Left "negative bit index"))
        old <- checked (maybe (Left "clear_bit missing cell") Right (M.lookup address heap))
        (v,h) <- checked (C.boundary name args heap (\v h -> Right (v,h)))
        new <- checked (maybe (Left "clear_bit lost cell") Right (M.lookup address h))
        emit point (ClearBit address bit old new)
        pure (v,state {cells=h})
      -- This analysis forgets tracing, not arbitrary unresolved calls.
      (A.External "trace_file_check_and_advance_wb_err",[C.P _,C.B 32 _ _]) ->
        pure (C.U A.Void,state)
      _ -> checked (Left ("SC boundary not interpreted: "++show (name,args)))

-- Contract deterministic local steps, never a choice of what to do next:
-- committing to an operand can block even if a sibling could run. Choice is
-- a local control edge, not a shared memory or synchronization operation.
-- Bound exhaustion is a refusal, not a missing edge or successful fixed point.
successors :: Int -> K.Program Op -> System -> Either String [(Event,System)]
successors localBound book system = concat <$> mapM advance (M.toList (threads system)) where
  advance (_,K.Finished _) = Right []
  advance (thread,control) = walk localBound control (shared system) where
    walk remaining current state
      | remaining<=0 = Left "SC event-free normalization bound reached"
      | otherwise = concat <$> mapM nextStep (runExceptT(runWriterT(K.step (domain thread) book (current,state))))
      where
        nextStep outcome=case outcome of
            Left Blocked -> Right []
            Left (Unsupported reason) -> Left reason
            Right (Left reason,_) -> Left (show reason)
            Right (Right (next,state'),events) -> case events of
              [event] -> pure [(event,system {threads=M.insert thread next (threads system),shared=state'})]
              [] -> case next of
                K.Finished v -> pure [(Event thread Nothing (Return v),
                  system {threads=M.insert thread next (threads system),shared=state'})]
                _ -> walk (remaining-1) next state'
              _ -> Left "SC microstep emitted multiple shared events"
