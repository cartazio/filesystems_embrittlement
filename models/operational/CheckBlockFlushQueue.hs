-- Author: Carter Schonwald
module Main where

import qualified BlockFlush as B
import BlockFlushQueue
import Control.Monad (unless)
import qualified Data.Map.Strict as M

assert :: String -> Bool -> IO ()
assert label ok = unless ok (error label)

must :: Either String a -> a
must = either error id

main :: IO ()
main = do
  let a = RequestId 1
      b = RequestId 2
      c = RequestId 3
      policy = B.insertFlush (B.Features True False) True (B.Flags True True False)
      (q1,e1) = must (insert 0 a policy (empty 500))
      (q2,e2) = must (insert 1 b policy q1)
      (q3,e3) = must (finishFlush 2 (B.Status 0) q2)
      (q4,e4) = must (finishData 3 a (B.Status 0) q3)
      (q5,e5) = must (finishFlush 4 (B.Status 10) q4)
  assert "A starts first preflush" (e1 == [IssueFlush [(a,B.Preflush)]])
  assert "B waits behind running flush" (null e2)
  assert "A data defers B preflush" (e3 == [QueueData a] && running q3 == Nothing)
  assert "one flush serves B pre and A post"
    (e4 == [IssueFlush [(b,B.Preflush),(a,B.Postflush)]])
  assert "shared failure ends both at distinct phases"
    (e5 == [Finish b (B.Status 10),Finish a (B.Status 10)]
      && M.null (sequences q5) && null (pending q5))
  -- No timer event is invented: expiry is observed by a subsequent insertion.
  let simple = B.insertFlush (B.Features True False) False (B.Flags True False False)
      (_,before) = must (insert 500 c simple q3)
      (expired,atDeadline) = must (insert 501 c simple q3)
  assert "before deadline data still defers flush" (null before)
  assert "at deadline a queue-changing event can issue while data runs"
    (atDeadline == [IssueFlush [(b,B.Preflush),(c,B.Preflush)]]
      && M.member a (sequences expired))
  -- Completing the old batch kicks inside its member loop, not after it.
  let (r1,_) = must (insert 0 a simple (empty 500))
      (r2,_) = must (insert 1 b simple r1)
      (_,ordered) = must (finishFlush 2 (B.Status 0) r2)
  assert "finishing a member kicks the next batch"
    (ordered == [Finish a (B.Status 0),IssueFlush [(b,B.Preflush)]])
  let d = RequestId 4
      (s1,_) = must (insert 1 c simple r2)
      (s2,_) = must (finishFlush 2 (B.Status 0) s1)
      (s3,_) = must (insert 3 d simple s2)
      (_,interleaved) = must (finishFlush 4 (B.Status 0) s3)
  assert "next flush issues between endings of old batch members"
    (interleaved == [Finish b (B.Status 0),IssueFlush [(d,B.Preflush)],Finish c (B.Status 0)])
  let (_,failedData) = must (finishData 3 a (B.Status 10) q3)
  assert "failed data skips its postflush but kicks pending preflush"
    (failedData == [Finish a (B.Status 10),IssueFlush [(b,B.Preflush)]])
  assert "jiffies wrap comparison" (timeBefore (maxBound - 2) 2 && not (timeBefore 2 (maxBound - 2)))
  putStrLn "shared flush: mixed phases, failure fanout, deadline, completion kick, wrap checked"
