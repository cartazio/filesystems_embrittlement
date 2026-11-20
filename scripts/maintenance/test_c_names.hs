{-# LANGUAGE ScopedTypeVariables #-}
-- Author: Carter Schonwald
module Main where
import CNames
import qualified Language.C as C
import System.Environment (getArgs)
import Control.Monad (forM_)
main :: IO ()
main = do
  args <- getArgs
  forM_ args $ \p -> do
    u <- loadUnit p p
    forM_ (uses (syntax u)) $ \i -> do
      d <- either fail pure (resolve u i)
      putStrLn (show (C.posOf i)++" "++C.identToString i++" -> "++show (identity d))
