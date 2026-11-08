-- Author: Carter Schonwald
-- First-order residuals for mapping_set_error and file_check_and_advance_wb_err
-- at Linux fa4ad798f6f681031775266044ba1b0cf3c670bd. Uses Errseq's existing
-- transitions. Objects are fixed/live for an execution; no open/close/reclaim.
-- SC, atomic word accesses/CAS/flag operations, explicit per-file lock.
module ErrorMachine where

import qualified Data.Map.Strict as M
import Data.Word (Word32)
import qualified Errseq as E

newtype Actor = Actor Int deriving (Eq, Ord, Show)
newtype MappingId = MappingId Int deriving (Eq, Ord, Show)
newtype FileId = FileId Int deriving (Eq, Ord, Show)
newtype SuperId = SuperId Int deriving (Eq, Ord, Show)

data Mapping = Mapping
  { errorWord :: Word32, hostSuper :: Maybe SuperId, legacyEIO :: Bool, legacyENOSPC :: Bool }
  deriving (Eq, Ord, Show)
data File = File { mappingId :: MappingId, cursor :: Word32, lockOwner :: Maybe Actor }
  deriving (Eq, Ord, Show)
data PublishPC = MappingSequence E.SetPC | ReadHost | SuperSequence SuperId E.SetPC | LegacyFlag
  deriving (Eq, Ord, Show)
data ObservePC = ReadCursor | CheckWord Word32 | Acquire | ReloadCursor
  | Advance E.AdvancePC | Unlock Int | ClearEIO Int | ClearENOSPC Int
  deriving (Eq, Ord, Show)
data Task = Publish MappingId E.ErrorCode PublishPC | Observe FileId ObservePC | Finished Int
  deriving (Eq, Ord, Show)
data World = World
  { mappings :: M.Map MappingId Mapping, files :: M.Map FileId File
  , superblocks :: M.Map SuperId Word32, tasks :: M.Map Actor Task }
  deriving (Eq, Ord, Show)

stepActor :: Actor -> World -> Maybe (String, World)
stepActor actor world = case M.lookup actor (tasks world) of
  Nothing -> Nothing
  Just (Finished _) -> Nothing
  Just (Publish mid code pc) ->
    let m = mappings world M.! mid
        continue label w next = done label w (Publish mid code next)
        update w = world {mappings = M.insert mid w (mappings world)}
    in case pc of
      MappingSequence (E.SetDone _) -> continue "mapping publication complete" world ReadHost
      MappingSequence micro ->
        let (word, next) = E.stepSet (errorWord m) micro
        in continue ("mapping " ++ show micro) (update (m {errorWord = word})) (MappingSequence next)
      ReadHost -> continue "read mapping host" world $ case hostSuper m of
        Nothing -> LegacyFlag
        Just sid -> SuperSequence sid (E.startSet code)
      SuperSequence _ (E.SetDone _) -> continue "superblock publication complete" world LegacyFlag
      SuperSequence sid micro ->
        let (word, next) = E.stepSet (superblocks world M.! sid) micro
            w = world {superblocks = M.insert sid word (superblocks world)}
        in continue ("superblock " ++ show micro) w (SuperSequence sid next)
      LegacyFlag ->
        let m' = if E.errorNumber code == 28 then m {legacyENOSPC = True} else m {legacyEIO = True}
        in done "publish legacy flag" (update m') (Finished 0)
  Just (Observe fid pc) ->
    let f = files world M.! fid
        mid = mappingId f
        m = mappings world M.! mid
        continue label w next = done label w (Observe fid next)
        putFile f' w = w {files = M.insert fid f' (files w)}
        putMapping m' w = w {mappings = M.insert mid m' (mappings w)}
        owned result | lockOwner f == Just actor = result
                     | otherwise = error "observer lacks file lock"
    in case pc of
      ReadCursor -> continue "read file cursor" world (CheckWord (cursor f))
      CheckWord old -> continue "check mapping error word" world
        (if E.check (errorWord m) old == 0 then ClearEIO 0 else Acquire)
      Acquire | lockOwner f == Nothing ->
        continue "acquire file lock" (putFile (f {lockOwner = Just actor}) world) ReloadCursor
              | otherwise -> Nothing
      ReloadCursor -> owned $ continue "reread locked cursor" world (Advance (E.AdvanceRead (cursor f)))
      Advance (E.AdvanceDone result _) -> owned $ continue "advance complete" world (Unlock result)
      Advance micro -> owned $
        let (word, next) = E.stepAdvance (errorWord m) micro
            w = putMapping (m {errorWord = word}) world
            w' = case micro of
              E.AdvanceStore value -> putFile (f {cursor = value}) w
              _ -> w
        in continue ("observe " ++ show micro) w' (Advance next)
      Unlock result -> owned $ continue "release file lock"
        (putFile (f {lockOwner = Nothing}) world) (ClearEIO result)
      ClearEIO result -> continue "clear legacy EIO"
        (putMapping (m {legacyEIO = False}) world) (ClearENOSPC result)
      ClearENOSPC result -> done "clear legacy ENOSPC and return"
        (putMapping (m {legacyENOSPC = False}) world) (Finished result)
  where
    done label w task = Just (label, w {tasks = M.insert actor task (tasks w)})

successors :: World -> [((Actor, String), World)]
successors world =
  [((actor, label), w) | actor <- M.keys (tasks world), Just (label,w) <- [stepActor actor world]]

finished :: World -> Bool
finished = all isFinished . tasks
  where isFinished (Finished _) = True
        isFinished _ = False
