-- Author: Carter Schonwald
-- Reify the finite coalgebra on a selected alphabet, NOT a transcript of
-- the history to be checked. TLC applies its own pc/product construction.
module TlcTarget (exportPair) where

import Control.Monad (forM_)
import Data.List (elemIndex, intercalate, nub)
import qualified Data.Map.Strict as M
import qualified Data.Sequence as Q
import KernelAppend
import Observations
import Queries
import System.Directory (createDirectoryIfMissing,copyFile)
import System.FilePath ((</>))

tseq :: [String] -> String
tseq xs = "<<" ++ intercalate ", " xs ++ ">>"

table :: Book -> Path -> World -> [Action] -> Either String String
table b p w alphabet = walk (Q.singleton initial) (M.singleton initial 2) [outside]
  where
    outside = tseq [cell 1 "OUTSIDE" | _ <- alphabet]
    cell :: Int -> String -> String
    cell j r = tseq [show j,show r]
    walk queue ids rows = case Q.viewl queue of
      Q.EmptyL -> Right (tseq (reverse rows))
      s Q.:< rest -> do
        let add (q,m,rs) a = case transition b p w s a of
              Left _ -> (q,m,cell 1 "OUTSIDE":rs)
              Right (r,t) -> case M.lookup t m of
                Just j -> (q,m,cell j r:rs)
                Nothing -> let j = M.size m+2 in (q Q.|> t,M.insert t j m,cell j r:rs)
            (next,m',row) = foldl add (rest,ids,[]) alphabet
        if M.size m' > 128 then Left "export state budget exceeded"
        else walk next m' (tseq (reverse row):rows)

exportPair :: Book -> Path -> Path -> [Action] -> IO ()
exportPair b p q as = do
  let alphabet = nub as
      indexes = [i+1 | a <- as, Just i <- [elemIndex a alphabet]]
      cs = cubeCover [w | w <- worlds, disagree b p q as w == Yes]
      predicted = [show i | (w,i) <- zip worlds [(1::Int)..], any (`matches` w) cs]
      root = ".generated" </> "append" </> "tlc"
  left <- either fail pure (mapM (\w -> table b p w alphabet) worlds)
  right <- either fail pure (mapM (\w -> table b q w alphabet) worlds)
  createDirectoryIfMissing True root
  writeFile (root </> "ExportedAppend.tla") $ unlines
    ["---- MODULE ExportedAppend ----","\\* Generated from the C-linked Haskell observation model.",
     "Worlds == " ++ tseq (map (show . worldText) worlds),
     "Alphabet == " ++ tseq (map (show . actionName) alphabet),
     "Input == " ++ tseq (map show indexes),
     "LeftTable == " ++ tseq left,"RightTable == " ++ tseq right,
     "Predicted == {" ++ intercalate "," predicted ++ "}","===="]
  forM_ ["ObservePair.tla","Backward.cfg","Agreement.cfg"] $ \n ->
    copyFile ("models" </> "append" </> n) (root </> n)
  putStrLn (root ++ " : " ++ pathName p ++ " <> " ++ pathName q ++ "; " ++ show (map actionName as))
