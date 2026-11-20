{-# LANGUAGE OrPatterns, TemplateHaskell, PatternSynonyms #-}
{-# OPTIONS_GHC -Werror=incomplete-patterns #-}
-- Author: Carter Schonwald.
-- Small-step control for LocalCPS. No C memory model, event alphabet, scheduler,
-- unknown policy, path merger, or exploration bound is built into this module.
module CPSMachine
  ( Program, program, Point(..), Arm(..), Literal(..), Value(..), pattern RuntimeValueV1, Env,
    Control(..), Call(..), Domain(..), Fault(..), start, step, datum, returning
  ) where

import ClosedCases (closedCases)
import Data.List.NonEmpty (NonEmpty((:|)))
import qualified ParLet as P
import qualified Data.IntSet as IS
import qualified Data.IntMap.Strict as I
import CPSIndex (indexJumps)
import LocalCPS
import qualified LocalANF as A
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Numeric.Natural (Natural)
import Control.Monad (unless, (>=>))
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (runExceptT, throwE)

newtype Program op = Program (M.Map A.Symbol (Function op))

-- Coordinates in the existing syntax, not dynamic allocation identities.
data Point = Point A.Owner Int [Arm] deriving (Eq,Ord,Show)
data Arm = Yes | No | Case Integer | Default deriving (Eq,Ord,Show)
data Literal = IntegerLiteral Natural Integer | NullLiteral Natural
             | AddressLiteral A.Symbol | UnitLiteral deriving (Eq,Show)

type Env op v = M.Map A.V (Value op v)
data Value op v
  = Data v
  | GlobalEntry A.Symbol
  | RecordValue A.V (M.Map A.Label (Field op)) (Env op v)
  | LocalEntry A.Owner [Binder] (Block op) (Env op v)
  | ParEntryValue (P.Plan ())
  | ResumeOperand Point (P.Plan ()) [Value op v] (Value op v) (I.IntMap (Value op v)) Int
  | Halt
  deriving (Eq,Show)

-- Records store captures WITHOUT tying a Haskell knot through self. Selection
-- installs self into the selected entry's environment. Configurations are thus
-- finite data, including under recursive local jumps (not infinite Show/Eq).
data Control op v
  = Running Point (Env op v) (Block op)
  | Calling Point (Value op v) [Value op v]
  | Finished v
  deriving (Eq,Show)

data Call op v = Expand | Transfer (Value op v) [Value op v] | Terminate v
  deriving (Eq,Show)

-- m chooses branching/error/effect machinery; v and s choose abstract values
-- and state. These are interpretations of the syntax, not another language.
-- A global policy sees the available definition BEFORE choosing expansion.
-- No default says that an unknown call succeeds, fails, or changes nothing.
data Domain m op v s = Domain
  { literal :: Literal -> m v
  , coerce :: A.Ty -> v -> m v
  , operation :: Point -> Maybe A.Ty -> op -> [v] -> s -> m (v,s)
  , condition :: Point -> v -> s -> m (Bool,s)
  -- Choose an existing case key, or Nothing for the default arm.
  , selection :: Point -> v -> S.Set Integer -> s -> m (Maybe Integer,s)
  , chooseOperand :: Point -> [Int] -> s -> m (Int,s)
  , global :: Point -> A.Symbol -> [Value op v] -> Maybe (Function op)
           -> s -> m (Call op v,s)
  }

-- Malformed control is distinct from an analysis's unresolved semantics.
-- Domain-specific failures/holes live in m, v, or s, as that analysis chooses.
data Fault
  = InvalidProgram String
  | Unbound A.V
  | MissingField A.Label
  | NotARecord
  | NotData
  | NestedSourceVariable A.V
  | Arity Int Int
  | ArgumentKind Type
  | NotAnEntry
  | MissingDefinition A.Symbol
  | InvalidCase Integer
  | InvalidOperand Int
  | StuckOperands
  | MissingContinuation
  deriving (Eq,Show)

$(closedCases "RuntimeValueV1" ''Value
    ('Data :| ['GlobalEntry,'RecordValue,'LocalEntry,'ParEntryValue,'ResumeOperand,'Halt]))

program :: [Function op] -> Either Fault (Program op)
program fs=do
  (indexed,_)<-either (Left . InvalidProgram) Right (indexJumps fs)
  pure(Program(M.fromList[(s,f) | f@(Function s _ _)<-indexed]))

start :: A.Symbol -> [v] -> Control op v
start name args = Calling (Point (A.InFunction name) 0 [])
                         (GlobalEntry name) (map Data args ++ [Halt])

datum :: Value op v -> Either Fault v
datum (Data v) = Right v
datum (GlobalEntry {}; RecordValue {}; LocalEntry {}; ParEntryValue {}; ResumeOperand {}; Halt) = Left NotData

-- Convenience for the C calling convention: the last actual is the return
-- entry. Still just a jump; the control language has no special return action.
returning :: [Value op v] -> v -> Either Fault (Call op v)
returning args result = case reverse args of
  k:_ -> Right (Transfer k [Data result])
  [] -> Left MissingContinuation

step :: Monad m => Domain m op v s -> Program op -> (Control op v,s)
     -> m (Either Fault (Control op v,s))
step domain (Program book) (control,state) = runExceptT $ case control of
  Finished _ -> pure (control,state)
  Calling point entry values -> case entry of
    ParEntryValue plan -> case splitAt(length(P.operands plan)) values of
      (entries,[join])->dispatch point plan entries join I.empty
      (_,([]; _:_:_))->throwE(Arity(length(P.operands plan)+1)(length values))
    ResumeOperand origin plan entries join done slot->do
      v<-one values
      dispatch origin plan entries join (I.insert slot v done)
    Halt -> do
      v<-one values >>= dataValue
      pure (Finished v,state)
    LocalEntry owner pars body captured -> do
      local <- bind pars values
      pure (Running (Point owner 0 []) (M.union local captured) body,state)
    GlobalEntry name -> do
      let definition = M.lookup name book
      (choice,state') <- lift (global domain point name values definition state)
      case choice of
        Expand -> case definition of
          Nothing -> throwE (MissingDefinition name)
          Just (Function _ pars body) -> do
            local <- bind pars values
            pure (Running (Point (A.InFunction name) 0 []) local body,state')
        Transfer target actuals -> pure (Calling point target actuals,state')
        Terminate result -> pure (Finished result,state')
    (Data {}; RecordValue {}) -> throwE NotAnEntry
  Running point env (Block statements end) -> case statements of
    Let (A.Bind name ty) op args : rest -> do
      actuals <- mapM (atom env >=> dataValue) args
      (v,state') <- lift (operation domain point (Just ty) op actuals state)
      v' <- lift (coerce domain ty v)
      pure (Running (next point) (M.insert name (Data v') env) (Block rest end),state')
    Do op args : rest -> do
      actuals <- mapM (atom env >=> dataValue) args
      (_,state') <- lift (operation domain point Nothing op actuals state)
      pure (Running (next point) env (Block rest end),state')
    TupleLet slots rhs : rest -> do
      env'<-struct env slots rhs
      pure(Running (next point) env' (Block rest end),state)
    Define group : rest -> do
      captured <- mapM (atom env . snd) (captures group)
      let object = RecordValue (self group) (fields group) captured
      pure (Running (next point) (M.insert (self group) object env) (Block rest end),state)
    [] -> case end of
      BindExit slots rhs ex -> do
        env'<-struct env slots rhs
        pure(Running (next point) env' (Block [] ex),state)
      Jump _ target args -> do
        entry <- atom env target
        actuals <- mapM (atom env) args
        pure (Calling point entry actuals,state)
      If guard yes no -> do
        v <- atom env guard >>= dataValue
        (takeYes,state') <- lift (condition domain point v state)
        pure (Running (arm point (if takeYes then Yes else No)) env
                      (Block [] (if takeYes then yes else no)),state')
      Switch scrutinee cases other -> do
        v <- atom env scrutinee >>= dataValue
        (chosen,state') <- lift (selection domain point v (M.keysSet cases) state)
        (label,body) <- case chosen of
          Nothing -> pure (Default,other)
          Just key -> maybe (throwE (InvalidCase key)) (pure . (,) (Case key)) (M.lookup key cases)
        pure (Running (arm point label) env (Block [] body),state')
  where
    dispatch point plan entries join done = do
      let packet=mapM(\i->maybe (throwE(InvalidOperand i)) pure(I.lookup i done))
          choices=[(i,(entry,P.inputs operand)) | (i,(entry,operand))<-zip [0..](zip entries(P.operands plan)),
                       I.notMember i done,P.after operand `IS.isSubsetOf` I.keysSet done]
      if I.size done==length entries then do
        args<-packet(P.outputs plan)
        pure(Calling point join args,state)
      else do
        (i,state')<-case choices of
          []->throwE StuckOperands
          [(n,_)]->pure(n,state)
          _:_:_->lift(chooseOperand domain point (map fst choices) state)
        (entry,inputs)<-maybe(throwE(InvalidOperand i)) pure(lookup i choices)
        args<-packet inputs
        pure(Calling point entry (args++[ResumeOperand point plan entries join done i]),state')
    one [x] = pure x
    one xs@([]; _:_:_) = throwE (Arity 1 (length xs))
    checked = either throwE pure
    dataValue = checked . datum
    next (Point owner offset _) = Point owner (offset+1) []
    arm (Point owner offset path) label = Point owner offset (path++[label])
    atom env expression = case expression of
      Var name -> maybe (throwE (Unbound name)) pure (M.lookup name env)
      ParEntry p -> pure (ParEntryValue (fmap (const ()) p))
      Global name -> pure (GlobalEntry name)
      Unit -> Data <$> lift (literal domain UnitLiteral)
      Scalar source -> Data <$> case source of
        A.BitLit width number -> lift (literal domain (IntegerLiteral width number))
        A.NullPtr space -> lift (literal domain (NullLiteral space))
        A.Addr name -> lift (literal domain (AddressLiteral name))
        A.Var name -> throwE (NestedSourceVariable name)
      Select target label -> do
        object <- atom env target
        case object of
          RecordValue selfName fs captured -> do
            Field pars body <- maybe (throwE (MissingField label)) pure (M.lookup label fs)
            pure (LocalEntry (A.InField selfName label) pars body (M.insert selfName object captured))
          (Data {}; GlobalEntry {}; LocalEntry {}; ParEntryValue {}; ResumeOperand {}; Halt) -> throwE NotARecord
    struct env slots rhs=do
      values<-case rhs of
        Split a->replicate(length slots) <$> atom env a
        Drop as->mapM_ (atom env) as >> pure []
      unless(length slots==length values)(throwE(Arity(length slots)(length values)))
      let used (Var v)=[v]
          used (Select a _)=used a
          used (Scalar {}; Global {}; Unit; ParEntry {})=[]
          inputs=case rhs of Split a->[a]; Drop as->as
          residual=foldr M.delete env(concatMap used inputs)
      outputs<-sequence [case slot of
        Live (Bind v t)->do x'<-argument t x; pure[(v,x')]
        Dead t->argument t x >> pure []
        | (slot,x)<-zip slots values]
      pure(M.union(M.fromList(concat outputs))residual)
    bind pars values = do
      unless (length pars == length values) (throwE (Arity (length pars) (length values)))
      M.fromList <$> sequence
        [do v <- argument ty value; pure (name,v) | (Bind name ty,value) <- zip pars values]
    argument (DataType t) (Data x) = Data <$> lift (coerce domain t x)
    argument (Record {}) v@(RecordValue {}) = pure v
    argument (Entry {}) v@(GlobalEntry {}; LocalEntry {}; ResumeOperand {}; ParEntryValue {}; Halt) = pure v
    argument ty@ControlTypeV1 RuntimeValueV1 = throwE (ArgumentKind ty)
