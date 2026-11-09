{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald
-- First-order residuals for mapping_set_error and file_check_and_advance_wb_err
-- at Linux fa4ad798f6f681031775266044ba1b0cf3c670bd. Uses Errseq's existing
-- transitions. Objects are fixed/live for an execution; no open/close/reclaim.
-- SC, atomic word accesses/CAS/flag operations, explicit per-file lock.
module ErrorMachine where

import qualified Data.Map.Strict as M
import Data.Word (Word32)
import qualified Errseq as E
import qualified FileWriteback as F
import Data.Maybe (isJust)

newtype Actor = Actor Int deriving (Eq, Ord, Show)
newtype MappingId = MappingId Int deriving (Eq, Ord, Show)
newtype FileId = FileId Int deriving (Eq, Ord, Show)
newtype SuperId = SuperId Int deriving (Eq, Ord, Show)

data Mapping = Mapping
  { errorWord :: Word32, hostSuper :: Maybe SuperId, legacyEIO :: Bool, legacyENOSPC :: Bool }
  deriving (Eq, Ord, Show)
data File = File { mappingId :: MappingId, cursor :: Word32, lockOwner :: Maybe Actor }
  deriving (Eq, Ord, Show)
data Task = Publish MappingId E.ErrorCode F.PublishPC | Observe FileId F.ObservePC | Finished Int
  deriving (Eq, Ord, Show)
data World = World
  { mappings :: M.Map MappingId Mapping, files :: M.Map FileId File
  , superblocks :: M.Map SuperId Word32, tasks :: M.Map Actor Task }
  deriving (Eq, Ord, Show)

stepActor :: Actor -> World -> Maybe (String, World)
stepActor actor world = case M.lookup actor (tasks world) of
  Nothing -> Nothing
  Just (Finished _) -> Nothing
  Just (Publish _ _ F.PublicationComplete) -> done "publisher return" world (Finished 0)
  Just (Publish mid code pc) -> do
    (label, w, next) <- stepOne actor mid Nothing world (F.publicationStep code pc)
    done label w (Publish mid code next)
  Just (Observe _ (F.ObservationComplete result)) -> done "observer return" world (Finished result)
  Just (Observe fid pc) -> do
    let mid = mappingId (files world M.! fid)
    (label, w, next) <- stepOne actor mid (Just fid) world (F.observationStep pc)
    done label w (Observe fid next)
  where
    done label w task = Just (label, w {tasks = M.insert actor task (tasks w)})

-- The same one-step definitions drive both Program execution and this graph.
-- Only primitive object interactions are interpreted here; no wrapper branches
-- or errseq arithmetic are duplicated. Local transitions are explicit tau edges.
stepOne :: Actor -> MappingId -> Maybe FileId -> World -> F.Program pc -> Maybe (String, World, pc)
stepOne _ _ _ w (F.Done pc) = Just ("local", w, pc)
stepOne actor mid fid w (F.Request op k) = do
  (label, w', answer) <- evaluate actor mid fid w op
  case k answer of
    F.Done pc -> Just (label, w', pc)
    _ -> error "control rule contains more than one primitive interaction"

evaluate :: Actor -> MappingId -> Maybe FileId -> World -> F.Op a -> Maybe (String, World, a)
evaluate actor mid fileContext w op = case op of
  F.ReadErrorWord -> result "read mapping word" w (errorWord m)
  F.CompareExchangeError old new -> result ("mapping CAS " ++ show (old,new,errorWord m))
    (putMapping (m {errorWord = if errorWord m == old then new else errorWord m})) (errorWord m)
  F.MappingHasHost -> result "read mapping host" w (isJust (hostSuper m))
  F.ReadSuperblockError -> result "read superblock word" w superWord
  F.CompareExchangeSuperblockError old new -> result "superblock CAS"
    (w {superblocks = M.insert sid (if superWord == old then new else superWord) (superblocks w)}) superWord
  F.SetLegacyEIO -> result "set legacy EIO" (putMapping (m {legacyEIO = True})) ()
  F.SetLegacyENOSPC -> result "set legacy ENOSPC" (putMapping (m {legacyENOSPC = True})) ()
  F.ClearLegacyEIO -> result "clear legacy EIO" (putMapping (m {legacyEIO = False})) ()
  F.ClearLegacyENOSPC -> result "clear legacy ENOSPC" (putMapping (m {legacyENOSPC = False})) ()
  F.ReadMappingErrorFlag F.MappingEIO -> result "read legacy EIO" w (legacyEIO m)
  F.ReadMappingErrorFlag F.MappingENOSPC -> result "read legacy ENOSPC" w (legacyENOSPC m)
  F.TestClearMappingErrorFlag F.MappingEIO -> result "test-clear legacy EIO"
    (putMapping (m {legacyEIO=False})) (legacyEIO m)
  F.TestClearMappingErrorFlag F.MappingENOSPC -> result "test-clear legacy ENOSPC"
    (putMapping (m {legacyENOSPC=False})) (legacyENOSPC m)
  F.ReadCursor -> result "read cursor" w (cursor f)
  F.WriteCursor value -> owned $ result "write cursor" (putFile (f {cursor = value})) ()
  F.LockFile | lockOwner f == Nothing ->
    result "acquire file lock" (putFile (f {lockOwner = Just actor})) ()
             | otherwise -> Nothing
  F.UnlockFile -> owned $ result "release file lock" (putFile (f {lockOwner = Nothing})) ()
  _ -> error "operation outside error machine's primitive vocabulary"
  where
    m = mappings w M.! mid
    fid = case fileContext of Just value -> value; Nothing -> error "missing file context"
    f = files w M.! fid
    sid = case hostSuper m of Just value -> value; Nothing -> error "missing superblock context"
    superWord = superblocks w M.! sid
    putMapping m' = w {mappings = M.insert mid m' (mappings w)}
    putFile f' = w {files = M.insert fid f' (files w)}
    result label w' a = Just (label, w', a)
    owned answer | lockOwner f == Just actor = answer
                 | otherwise = error "observer lacks file lock"

successors :: World -> [((Actor, String), World)]
successors world =
  [((actor, label), w) | actor <- M.keys (tasks world), Just (label,w) <- [stepActor actor world]]

finished :: World -> Bool
finished = all isFinished . tasks
  where isFinished (Finished _) = True
        isFinished _ = False
