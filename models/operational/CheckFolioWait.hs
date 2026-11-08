{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald
-- Source-derived control-flow witnesses, not an implementation of RCU lookup
-- or the wait queue. Scripts below supply outcomes at those open boundaries.
module Main where

import FileWriteback
import Data.Word (Word64)

data Event
  = Select PageRange | ReadBit Folio | Wake Folio
  | Release [Folio] | Yield
  deriving (Eq, Show)

run :: [Bool] -> [([Folio], Word64)] -> Program () -> [Event]
run bits batches (Done ())
  | null bits && null batches = []
  | otherwise = error "unconsumed witness input"
run bits batches (Request op k) = case op of
  SelectWritebackBatch range -> case batches of
    (fs, next) : rest -> Select range : run bits rest (k (next, fs))
    [] -> error "missing batch witness"
  ReadWritebackBit f -> case bits of
    b : rest -> ReadBit f : run rest batches (k b)
    [] -> error "missing bit witness"
  SharedWritebackWait f -> Wake f : run bits batches (k ())
  ReleaseBatch fs -> Release fs : run bits batches (k ())
  CondResched -> Yield : run bits batches (k ())
  _ -> error "unexpected or unexpanded operation"

main :: IO ()
main = do
  let f = Folio 1
      g = Folio 2
      check name got expected = if got == expected then pure () else error (name ++ show got)
      expanded = expandWaiting 12 (Request (WaitRange (Range 0 8191)) Done)
  check "wake followed by restarted writeback must wait again"
    (run [True, True, False] [] (waitFolio f))
    [ReadBit f, Wake f, ReadBit f, Wake f, ReadBit f]
  check "clear bit takes no wait"
    (run [False] [] (waitFolio f)) [ReadBit f]
  check "batch references released before rescheduling and selecting again"
    (run [True, False, False] [([f],1),([g],2)] expanded)
    [Select (PageRange 0 1), ReadBit f, Wake f, ReadBit f, Release [f], Yield,
     Select (PageRange 1 1), ReadBit g, Release [g], Yield]
  check "empty batch terminates without release or reschedule"
    (run [] [([],2)] expanded) [Select (PageRange 0 1)]
  check "inclusive byte end" (pageRange 12 (Range 4095 4096)) (PageRange 0 1)
  putStrLn "Folio wait: recheck after wake, successive batches, release order and range witnesses passed."
