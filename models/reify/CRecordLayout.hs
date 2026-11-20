{-# OPTIONS_GHC -Wno-incomplete-record-selectors #-}
-- Position constructors are private to language-c; isSourcePos below guards posOffset.
-- Author: Carter Schonwald. Resolve a semantic field path against one Clang
-- target and the same preprocessed bytes. Type alignment is not a promise of
-- atomic access, nor necessarily the alignment of an embedded packed field.
module CRecordLayout (Layout, View(..), loadLayoutUnit, view, target) where
import CNames (Unit(..),loadUnit,nodeKey)
import CData (FieldPath(..),FieldStep(..))
import qualified Language.C as C
import qualified Language.C.Analysis as A
import Language.C.Data.Position (posOffset,isSourcePos)
import qualified Data.ByteString as B
import qualified Data.Map.Strict as M
import Data.Foldable (toList)
import Data.Maybe (isJust)
import Control.Exception (bracket,finally)
import Control.Monad (foldM,unless)
import System.Directory (getTemporaryDirectory,removeFile)
import System.IO (openBinaryTempFile,hClose)
import System.Exit (ExitCode(..))
import System.Process (readProcessWithExitCode)
import Text.Read (readMaybe)

-- All quantities are target bytes except bitOffset and bitWidth.
data View = View { recordBytes,recordAlign,bitOffset,typeBytes,typeAlign :: Integer,
                   bitWidth :: Maybe Integer } deriving (Eq,Show)
data Field = Field Integer Integer Integer (Maybe Integer) (Maybe Integer) deriving (Eq,Show)
data Layout = Layout { target :: String, unitKey :: String, origins :: M.Map Int Integer,
                       records :: M.Map Integer (Integer,Integer),
                       fields :: M.Map (Integer,Int) Field }

-- Parse both front ends from an owned byte snapshot; #line presumed paths
-- and reused tag spellings are deliberately not part of the join.
loadLayoutUnit :: FilePath -> String -> String -> FilePath -> IO (Unit,Layout)
loadLayoutUnit helper triple key input = do
  bytes <- B.readFile input
  temp <- getTemporaryDirectory
  bracket (do (p,h) <- openBinaryTempFile temp "layout.i"
              B.hPut h bytes `finally` hClose h
              pure p) removeFile $ \p -> do
    u <- loadUnit key p
    (rc,out,err) <- readProcessWithExitCode helper [triple,p] ""
    unless (rc==ExitSuccess) (fail ("Clang layout: "++err))
    l <- either fail pure (decode u out)
    pure (u,l)

decode :: Unit -> String -> Either String Layout
decode u output = case map words (lines output) of
  ["T",triple]:rows -> do
    os <- mapM origin (M.elems (composites u))
    foldM row (Layout triple (sourceUnit u) (M.fromList os) M.empty M.empty) rows
  _ -> Left "missing target in Clang layout"
  where
    origin (A.CompType _ _ _ _ ni) = do
      k <- nodeKey ni
      let pos=C.posOf ni
      unless (isSourcePos pos) (Left "composite without physical source position")
      pure (k,toInteger (posOffset pos))
    number s = maybe (Left ("bad layout number "++s)) Right (readMaybe s)
    opt (-1) = Right Nothing
    opt n | n>=0 = Right (Just n)
          | otherwise = Left "unexpected negative field metadata"
    insert k v m = case M.lookup k m of
      Just w | w/=v -> Left ("conflicting layout at "++show k)
      _ -> Right (M.insert k v m)
    row l ["R",k,n,a] = do
      key <- number k; size <- number n; align <- number a
      rs <- insert key (size,align) (records l)
      pure l {records=rs}
    row l ["F",k,i,o,n,a,w,c] = do
      key <- number k; ordinal <- number i
      f <- Field <$> number o <*> number n <*> number a <*> (number w >>= opt) <*> (number c >>= opt)
      fs <- insert (key,ordinal) f (fields l)
      pure l {fields=fs}
    row _ r = Left ("invalid Clang layout row "++show r)

view :: Layout -> FieldPath -> Either String View
view l p = do
  unless (fieldUnit p==unitKey l) (Left "layout from a different translation unit")
  steps <- mapM resolve (toList (fieldSteps p))
  case steps of
    (root,_):_ -> do
      (n,a) <- get "record" root (records l)
      unless (n>=0 && a>0) (Left "record has no complete target layout")
      walk n a 0 steps
    _ -> Left "empty member path"
  where
    get what k = maybe (Left ("missing "++what++" at "++show k)) Right . M.lookup k
    resolve (FieldStep node i) = do
      pos <- get "composite origin" node (origins l)
      f <- get "field" (pos,i) (fields l)
      pure (pos,f)
    walk n a base ((_,Field o size align width child):rest) = do
      unless (o>=0 && size>=0 && align>0) (Left "field has no fixed target layout")
      case rest of
        [] -> do
          unless (isJust width==isJust (bitWidthExpression p)) (Left "bit-field declaration mismatch")
          pure (View n a (base+o) size align width)
        (next,_):_ -> do
          unless (child==Just next && width==Nothing) (Left "anonymous member definition mismatch")
          walk n a (base+o) rest
    walk _ _ _ [] = Left "empty member path"
