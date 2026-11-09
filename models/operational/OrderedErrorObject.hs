{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald
-- Composition of one ordered extent and its mapping/file/superblock objects.
-- Fixed identities and SC, as in the constituent interpretations. No open,
-- close, reclamation or Linux weak-memory semantics are added by composition.
module OrderedErrorObject where
import qualified OrderedRemovalObject as O
import qualified ErrorMachine as E
import qualified Data.Map.Strict as M
import FileWriteback

data World = World { extent :: O.Object, errors :: E.World } deriving (Eq,Show)

initial :: World
initial = World O.initial (E.World
  (M.singleton (E.MappingId 1) (E.Mapping 0 (Just (E.SuperId 1)) False False))
  (M.singleton (E.FileId 1) (E.File (E.MappingId 1) 0 Nothing))
  (M.singleton (E.SuperId 1) 0) M.empty)

-- The extent's IOERR method is interpreted by its object; mapping publication
-- and file observation use the existing error-object clauses. No placeholder
-- RecordMappingError counter is used: expandErrorRecording exposes its body.
meaning :: E.Actor -> Maybe E.FileId -> World -> Op a -> Maybe (a,World)
meaning actor file w op = case op of
  ReadErrorWord -> errorObject
  CompareExchangeError _ _ -> errorObject
  MappingHasHost -> errorObject
  ReadSuperblockError -> errorObject
  CompareExchangeSuperblockError _ _ -> errorObject
  SetLegacyEIO -> errorObject
  SetLegacyENOSPC -> errorObject
  ClearLegacyEIO -> errorObject
  ClearLegacyENOSPC -> errorObject
  ReadMappingErrorFlag _ -> errorObject
  TestClearMappingErrorFlag _ -> errorObject
  ReadCursor -> errorObject
  WriteCursor _ -> errorObject
  LockFile -> errorObject
  UnlockFile -> errorObject
  RecordMappingError _ -> error "expand mapping publication before interpretation"
  _ -> case O.meaning (extent w) op of
    O.Answer answer object -> Just (answer,w {extent=object})
    O.AwaitingComplete _ -> Nothing
  where
    errorObject = do
      (_,object,answer) <- E.evaluate actor (E.MappingId 1) file (errors w) op
      pure (answer,w {errors=object})

-- One selected interaction, preserving the rest for a synthetic schedule.
step :: E.Actor -> Maybe E.FileId -> World -> Program a -> Maybe (World,Program a)
step _ _ w program@(Done _) = Just (w,program)
step actor file w (Request op k) = do
  (answer,w') <- meaning actor file w op
  pure (w',k answer)

run :: E.Actor -> Maybe E.FileId -> World -> Program a -> Maybe (a,World)
run _ _ w (Done a) = Just (a,w)
run actor file w program = do
  (w',rest) <- step actor file w program
  run actor file w' rest
