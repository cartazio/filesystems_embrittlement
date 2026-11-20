-- Author: Carter Schonwald. Analyse only; never execute fixture pointers.
module Main where
import CNames (loadUnit)
import System.Environment (getArgs)
main :: IO ()
main=do
  [path]<-getArgs
  _<-loadUnit path path
  putStrLn "accepted"
