-- Author: Carter Schonwald
module Main (main) where

import Control.Monad (forM_,unless)
import CProjection (loadProgram,Program)
import Data.List (intercalate,nub)
import KernelAppend
import Observations
import Queries
import System.Environment (getArgs)
import System.Exit (die)
import System.IO (hFlush,isEOF,stdout)
import TlcTarget (exportPair)
import SizePullback (exportPullback)
import qualified Ext4Join as J

help :: String
help = unlines
  ["Paths: ext4-bh | ext4-iomap | xfs | btrfs. Commands:",
   "  outcomes PATH HISTORY              partition worlds by the last answer",
   "  why-not PATH REPLY HISTORY         conditions for the last answer to violate REPLY",
   "  why-violate PATH OP[=REPLY] ... LAST=EXPECTED   condition on actual earlier replies",
   "  why-differ LEFT RIGHT HISTORY      same inputs, different last answer",
   "  distinguish LEFT RIGHT [PREFIX]    search for a shortest distinguishing continuation",
   "  trace PATH WORLD HISTORY           every reply in one world",
   "  kernel PATH ok|eio                 C control decisions, writes and boundary effects",
   "  pullback-eof                       symbolic preimage at ext4's update_disksize C join",
   "  join-fields | join-why DEMAND      actual incoming C edges; their guarded inverse images",
   "  join-run [name=value ...]          one source-shaped writeback iteration, including backedge",
   "  join-proof | join-test | join-tlc  SMT obligations / forward-backward check / TLC target",
   "  join-raw DEMAND                    unreduced guarded inverse images (SMT-LIB)",
   "  DEMAND: error | eof | crosses | error-crosses (old EOF to new in-range)",
   "  export-tlc LEFT RIGHT HISTORY      export finite machines, not just this trace",
   "  scope | selftest | help | quit",
   "HISTORY: append stat read read:OFFSET:COUNT sync advise settle remount; separate with spaces.",
   "WORLD: three bits, in order data-error / early-completion / effective-advice. E.g. 101.",
   "Example: why-differ ext4-bh xfs append sync sync remount read",
   "Example: why-violate xfs append sync=EIO sync=OK remount read=B:4096",
   "Results such as 0:4096 (zero-valued bytes), EOF (no bytes at original EOF), and EIO differ."]

pathOf :: String -> Either String Path
pathOf s = case [p | p <- paths, pathName p == s] of
  [p] -> Right p; _ -> Left ("unknown path: " ++ s)

wordOf :: [String] -> Either String [Action]
wordOf [] = Left "empty history"
wordOf as | length as > 64 = Left "history budget: 64 interactions"
          | otherwise = mapM parseAction as

showVerdict :: (World -> Verdict) -> String
showVerdict predicate =
  let rows = [(w,predicate w) | w <- worlds]
      yes = [w | (w,Yes) <- rows]
      out = nub [msg | (_,Outside msg) <- rows]
      fmt ws = conditions ws ++ " [" ++ show (length ws) ++ "/" ++ show (length worlds) ++ " worlds]"
  in unlines $ ("iff " ++ fmt yes) :
               ["OUTSIDE: " ++ msg ++ " iff " ++ fmt [w | (w,Outside m) <- rows,m==msg] | msg <- out]

query :: Program -> Book -> [String] -> Either String (IO ())
query pg b args = case args of
  ["join-fields"] -> putStr . J.fieldReport <$> J.build pg
  ["join-why",s] -> do m <- J.build pg; d <- J.parseDemand s; pure (putStr (J.whyReport m d))
  ["join-raw",s] -> do m <- J.build pg; d <- J.parseDemand s; pure (putStr (J.rawReport m d))
  ["join-tlc"] -> J.exportTlc <$> J.build pg
  "join-run":xs -> do m <- J.build pg; env <- J.readInputs xs; putStr <$> J.runReport m env
  ["join-proof"] -> J.build pg >>= J.exportChecks
  ["join-test"] -> putStrLn <$> (J.build pg >>= J.testJoin)
  ["join-oracle-rows"] -> putStr <$> (J.build pg >>= J.oracleRows)
  ["pullback-eof"] -> pure (exportPullback pg)
  ["scope"] -> pure (putStr scope)
  ["help"] -> pure (putStr help)
  ["selftest"] -> case selfTest b of
    Left err -> Left ("selftest: " ++ err)
    Right n -> pure (putStrLn ("PASS: all " ++ show n ++ " world predicates, all path/world protocol regressions, C transfer and cursor projections"))
  ["kernel",fs,status] -> do
    p <- pathOf fs
    f <- case status of "ok" -> Right False; "eio" -> Right True; _ -> Left "expected ok or eio"
    let d = delta b p f
    pure $ do putStrLn ("recorded-bytes=" ++ show (recorded d) ++ " tail-mapping-installed=" ++ show (tailInstalled d)
                         ++ " completion-errno=" ++ show (completionError d))
              forM_ (evidence d) $ \(site,e) -> putStrLn (site ++ "  " ++ unwords (words e))
  "outcomes":fs:rest -> do
    p <- pathOf fs; as <- wordOf rest
    let rows = [(w,outcome b p as w) | w <- worlds]
    pure $ forM_ (nub (map snd rows)) $ \r ->
      putStrLn (either ("OUTSIDE: " ++) id r ++ " iff " ++ conditions [w | (w,v) <- rows, v==r])
  "why-not":fs:expected:rest -> do
    p <- pathOf fs; as <- wordOf rest
    unless (validReply (last as) expected) (Left ("invalid reply for " ++ actionName (last as) ++ ": " ++ expected))
    pure $ putStr (showVerdict (\w -> classify ((/=expected) <$> outcome b p as w)))
  "why-violate":fs:rest -> do
    p <- pathOf fs
    let spec token = do
          let (cmd,guard) = break (=='=') token
          a <- parseAction cmd
          case guard of
            [] -> Right (a,Nothing)
            '=':r | validReply a r -> Right (a,Just r)
            _ -> Left ("invalid observation constraint: " ++ token)
    unless (not (null rest) && length rest <= 64) (Left "expected 1 to 64 operations")
    obs <- mapM spec rest
    case reverse obs of
      (lastOp,Just expected):revPrefix -> do
        let run f [] = do (r,_) <- answer f lastOp; pure (if r == expected then "holds" else "VIOLATED")
            run f ((a,m):qs) = do
              (r,t) <- answer f a
              if maybe True (==r) m then run t qs else pure "antecedent not observed"
            rows = [(w,either ("OUTSIDE: "++) id (run (initialFile b p w) (reverse revPrefix))) | w <- worlds]
        pure $ forM_ (nub (map snd rows)) $ \r -> putStrLn (r ++ " iff " ++ conditions [w | (w,v) <- rows,v==r])
      _ -> Left "the last operation needs an expected reply, e.g. read=B:4096"
  "distinguish":f:g:rest -> do
    p <- pathOf f; q <- pathOf g; as <- if null rest then pure [] else wordOf rest
    rows <- mapM (\w -> (,) w <$> distinguish b p q w as) worlds
    pure $ do
      putStrLn "Shortest continuation over append/sync/advise/settle/remount/stat/read(tail); fixed common inputs."
      let explain (Gap msg) = "prefix outside: " ++ msg
          explain Equivalent = "no distinguishing common defined continuation in this alphabet"
          explain (Witness word l r) = unwords (map actionName word) ++ " => " ++ l ++ " vs " ++ r
      forM_ (nub (map snd rows)) $ \r -> putStrLn (explain r ++ " iff " ++ conditions [w | (w,v) <- rows, v==r])
  cmd:f:g:rest | cmd `elem` ["why-differ","export-tlc"] -> do
    p <- pathOf f; q <- pathOf g; as <- wordOf rest
    pure $ if cmd == "export-tlc" then exportPair b p q as else putStr (showVerdict (disagree b p q as))
  "trace":fs:ws:rest -> do
    p <- pathOf fs; as <- wordOf rest
    w <- case [x | x <- worlds, [if v then '1' else '0' | v <- bits x] == ws] of
      [x] -> Right x; _ -> Left "WORLD must be three bits, for example 101"
    pure $ do
      putStrLn (pathName p ++ " | " ++ worldText w)
      let go _ [] = pure ()
          go f (a:more) = case answer f a of
            Left msg -> putStrLn (actionName a ++ " => OUTSIDE: " ++ msg)
            Right (r,t) -> putStrLn (actionName a ++ " => " ++ r) >> go t more
      go (initialFile b p w) as
  _ -> Left ("unknown command: " ++ intercalate " " args ++ " (try help)")

repl :: Program -> Book -> IO ()
repl pg b = do
  putStr help
  let loop = do
        putStr "fs> "; hFlush stdout; done <- isEOF
        unless done $ do
          cmd <- words <$> getLine
          unless (cmd == ["quit"]) $ do
            unless (null cmd) (either (putStrLn . ("error: "++)) id (query pg b cmd))
            loop
  loop

main :: IO ()
main = do
  args <- getArgs
  case args of
    unit:cmd -> do
      pg <- loadProgram unit
      b <- either die pure (deriveBook pg)
      if null cmd || cmd == ["repl"] then repl pg b else either die id (query pg b cmd)
    [] -> die "use scripts/maintenance/append_semantics.py --kernel PATH [command]"
