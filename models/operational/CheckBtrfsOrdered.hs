{-# LANGUAGE GADTs #-}
-- Author: Carter Schonwald. Controlled helper witnesses, not kernel executions.
module Main where
import BtrfsOrdered
import FileWriteback
import LinuxResult
import qualified BtrfsFsync as B
import Control.Monad (unless)

run :: Result -> Result -> Program a -> ([String],a)
run _ _ (Done a) = ([],a)
run submitted writeback (Request op k) = case op of
  StartBlockPlug -> next "plug" ()
  FinishBlockPlug -> next "unplug" ()
  BtrfsFdatawrite _ -> next "submit all" submitted
  MappingFdatawait _ -> next "wait mapping" writeback
  LookupFirstOrdered upper -> next ("lookup " ++ show upper)
    (Just (if upper >= 4096 then OrderedExtent 2 else OrderedExtent 1))
  ReadOrderedBounds (OrderedExtent n) -> next "bounds" (if n==2 then (4096,4096) else (0,4096))
  ReadOrderedDirect (OrderedExtent n) -> next "direct?" (n==1)
  MappingFdatawrite _ -> next "submit extent (fails)" (Left ENOMEM)
  WaitOrderedComplete (OrderedExtent n) -> next ("wait COMPLETE " ++ show n) ()
  ReadOrderedIOError (OrderedExtent n) -> next "IOERR?" (n==2)
  PutOrderedExtent (OrderedExtent n) -> next ("put " ++ show n) ()
  _ -> error "unexpected operation"
  where next label answer = let (rest,a) = run submitted writeback (k answer) in (label:rest,a)

main :: IO ()
main = do
  let check label ok = unless ok (error label)
      (trace,result) = run (Right ()) (Left ENOSPC) waitOrderedRange
      (early,failed) = run (Left ENOMEM) (Right ()) waitOrderedRange
      (_,ioerr) = run (Right ()) (Right ()) waitOrderedRange
      (plugged,plugResult) = run (Left ENOMEM) (Right ()) startOrderedOps
      composed = run (Right ()) (Left ENOSPC)
        (expandOrdered (expandBtrfs (B.Await B.WaitOrderedRange B.Returned)))
  check "caller expansion uses the same ordered definition" (composed == (trace,result))
  check "writeback error does not skip ordered completion"
    (result == Left ENOSPC && filter (\s -> take 13 s == "wait COMPLETE") trace == ["wait COMPLETE 2","wait COMPLETE 1"])
  check "ordered error does not skip later extent" (ioerr == Left EIO && "put 1" `elem` trace)
  check "initial submission error returns immediately" (failed == Left ENOMEM && early == ["submit all"])
  check "plug finishes even after submission error" (plugResult == Left ENOMEM && plugged == ["plug","submit all","unplug"])
  check "direct extent skips extra submission" (length (filter (== "submit extent (fails)") trace) == 1)
  putStrLn "Btrfs ordered wait: waits survive errors, writeback error precedence, direct branch and plug cleanup checked."
