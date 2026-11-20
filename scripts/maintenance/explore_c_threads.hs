-- Author: Carter Schonwald.
-- Explore named SC interpretations of imported functions, not handwritten
-- errseq transitions. Event/state graphs are reproducible ignored outputs.
{-# LANGUAGE OrPatterns #-}
module Main where
import CNames (loadUnit)
import CFrontend (reify,functionSignatures,Op,AccessMode(..))
import LocalANFIndex (indexCallers)
import qualified LocalANF as A
import qualified LocalCPS as L
import qualified CPSMachine as K
import qualified CPSFlow
import qualified CFrontend as F
import qualified CFlow as C
import qualified CConcurrentSC as SC
import qualified Data.Map.Strict as M
import qualified Data.Sequence as Q
import qualified Data.Set as S
import Data.Foldable (toList)
import Control.Monad (unless,foldM)
import System.Environment (getArgs)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))

data Graph = Graph (M.Map SC.Key (Int,SC.System)) [(Int,Int,SC.Event)] [Int]

explore :: Int -> K.Program Op -> SC.System -> Either String Graph
explore bound book initial = visit 0 (M.singleton (SC.key initial) (0,initial)) (Q.singleton initial) [] where
  visit count nodes queue edges
    | count>=bound = pure (Graph nodes (reverse edges) [number nodes s | s<-toList queue])
    | otherwise = case Q.viewl queue of
        Q.EmptyL -> pure (Graph nodes (reverse edges) [])
        state Q.:< rest -> do
          next <- SC.successors 2048 book state
          (nodes',queue',edges') <- foldM (add (number nodes state)) (nodes,rest,edges) next
          visit (count+1) nodes' queue' edges'
  number nodes s = fst (nodes M.! SC.key s)
  add source (nodes,queue,edges) (event,state) = case M.lookup (SC.key state) nodes of
    Just (target,_) -> pure (nodes,queue,(source,target,event):edges)
    Nothing -> let target=M.size nodes in pure
      (M.insert (SC.key state) (target,state) nodes,queue Q.|> state,(source,target,event):edges)

writeGraph :: K.Program Op -> SC.System -> FilePath -> Graph -> IO ()
writeGraph book initial folder (Graph nodes edges frontier) = do
  createDirectoryIfMissing True folder
  let outgoing=S.fromList [a | (a,_,_)<-edges]
      status n s
        | M.size(SC.results s)==M.size(SC.threads s) = "finished"
        | n `elem` frontier = "frontier"
        | S.member n outgoing = "live"
        | otherwise = "deadlock"
      value (C.B w _ (Just n)) = show w++":"++show n
      value v = show v
      returns s = unwords [show t++"="++value v | (SC.Thread t,v)<-M.toList(SC.results s)]
      duplicate s = case map snd (M.toList (SC.results s)) of
        [C.B 32 _ (Just a),C.B 32 _ (Just b)] -> a==4294967291 && b==4294967291
        _ -> False
      row = unwords . map (\x->show x)
  writeFile (folder</>"nodes.tsv") (unlines
    [show n++"\t"++status n s++"\t"++show(duplicate s)++"\t"++returns s
      | (n,s)<-M.elems nodes])
  writeFile (folder</>"edges.tsv") (unlines
    [show i++"\t"++show a++"\t"++show b++"\t"++show event
      | (i,(a,b,event))<-zip [0::Int ..] edges])
  let eventLabel (SC.Event (SC.Thread thread) _ action) =
        let (kind,address)=case action of
              SC.Read SC.ReadOnce a _ -> ("read-once",a)
              SC.Read (SC.Source m) a _ -> (tag m "read",a)
              SC.Write m a _ -> (tag m "write",a)
              SC.Modify m _ a _ _ -> (tag m "rmw",a)
              SC.CompareExchange a _ _ _ _ -> ("cmpxchg",a)
              SC.ClearBit a _ _ _ -> ("clear-bit",a)
              SC.ChooseOperand i -> ("choose-operand",show i)
              SC.Acquire a -> ("acquire",a)
              SC.Release a -> ("release",a)
              SC.Return _ -> ("return","")
            tag PlainAccess = id
            tag VolatileAccess = ("volatile-"++)
            tag AtomicAccess = ("atomic-sc-"++)
            tag VolatileAtomicAccess = ("volatile-atomic-sc-"++)
        in show thread++"\t"++kind++"\t"++show address
  writeFile (folder</>"events.tsv") (unlines
    [show i++"\t"++eventLabel event | (i,(_,_,event))<-zip [0::Int ..] edges])
  writeFile (folder</>"states.txt") (unlines
    [row [show n,show(SC.shared s),returns s] | (n,s)<-M.elems nodes])
  writeFile (folder</>"frontier.tsv") (unlines(map show frontier))
  -- Replayable predecessor witnesses to every distinct final observation.
  let parents=M.fromListWith (\_ old->old) [(b,(a,e)) | (a,b,e)<-edges,b/=0]
      path 0=[]
      path n=case M.lookup n parents of
        Just (p,e)->path p++[e]
        Nothing->[]
      final=M.fromListWith (\_ old->old)
        [(returns s,(n,s)) | (n,s)<-M.elems nodes,status n s=="finished"]
  let replay current [] = pure current
      replay current (event:rest) = do
        next <- either fail pure (SC.successors 2048 book current)
        case [s | (e,s)<-next,e==event] of
          [s] -> replay s rest
          _ -> fail "witness replay is missing or ambiguous"
  mapM_ (\(_, (n,target))->do
    replayed <- replay initial (path n)
    unless (SC.key replayed==SC.key target) (fail "witness replay reached different state")) (M.toList final)
  writeFile (folder</>"witnesses.txt") (unlines
    ["RESULT "++r++"\n"++unlines(map show(path n)) | (r,(n,_))<-M.toList final])
  putStrLn (folder++": "++show(M.size nodes)++" states, "++show(length edges)++
    " edges, "++show(length frontier)++" frontier, outcomes "++show(M.keys final))

-- Start both threads with no lock owned; classify only fully explored leaves.
checkOperandLocks :: FilePath -> IO ()
checkOperandLocks path = do
  u <- loadUnit path path
  (anf,_) <- either fail pure (reify [u] >>= indexCallers)
  sigs <- either fail pure (functionSignatures [u])
  book <- either fail pure (L.normalize sigs anf >>= SC.program)
  let initial = SC.start [(A.External name,[]) | name <- ["caller","peer"]] M.empty
  Graph nodes edges frontier <- either fail pure (explore 4096 book initial)
  unless (null frontier) (fail "operand-lock test reached exploration bound")
  let outgoing = S.fromList [from | (from,_,_) <- edges]
      leaves = [s | (i,s) <- M.elems nodes, S.notMember i outgoing]
      owned = M.fromList [(show (A.External name),SC.Thread t) | (name,t) <- [("lock_a",0),("lock_b",1)]]
      classify s = case (M.toAscList (SC.results s), SC.locks (SC.shared s)) of
        ([],ls) | ls == owned -> pure "deadlock"
        ([(SC.Thread 0,C.B 32 _ (Just 3)),(SC.Thread 1,C.B 32 _ (Just 4))],ls)
          | M.null ls -> pure "returned"
        other -> fail ("unexpected terminal observation " ++ show other)
  observed <- S.fromList <$> mapM classify leaves
  unless (observed == S.fromList ["deadlock","returned"])
    (fail ("reachable terminal observations: " ++ show observed))
  putStrLn ("operand-lock observations: " ++ show observed)

-- Read the C objects through the same importer as the filesystem workloads.
checkAccessModes :: FilePath -> IO ()
checkAccessModes path = do
  u <- loadUnit path path
  fs <- either fail pure (reify [u])
  sigs <- either fail pure (functionSignatures [u])
  js <- either fail pure (L.normalize sigs fs)
  book <- either fail pure (SC.program js)
  let access op = case op of
        F.Load t m -> [("load",t,m)]
        F.Store t m -> [("store",t,m)]
        F.AtomicModify t m upd -> [(show upd,t,m)]
        (F.Uninitialized {}; F.Automatic {}; F.Unary {}; F.Binary {}; F.Convert {};
         F.Member {}; F.AddressMember {}) -> []
      signatures ops=concatMap access (toList ops)
      direct=M.fromList [(n,signatures f) | f@(A.Function n _ _ _)<-fs]
      lowered=M.fromList [(n,signatures f) | f@(L.Function n _ _)<-js]
      word=A.Bits 32
      pair m=[("store",word,m),("load",word,m)]
      expected=M.fromList [(A.External n,s) | (n,s)<-
        [("plain_access",pair PlainAccess),("volatile_access",pair VolatileAccess),
         ("atomic_type",pair AtomicAccess),("atomic_qual",pair AtomicAccess),("both",pair VolatileAtomicAccess),
         ("read_atomic_pointer",[("load",A.Ptr 0,AtomicAccess),("load",word,PlainAccess)]),
         ("indivisible",[("AddWord",word,AtomicAccess)]),("split",reverse (pair AtomicAccess))]]
      counter=show (A.External "counter")
      check n want=do
        let initial=SC.start (replicate 2 (A.External n,[])) (M.singleton counter (C.value 32 0))
        Graph nodes edges frontier <- either fail pure (explore 1024 book initial)
        unless (null frontier) (fail "atomic test reached exploration bound")
        let outgoing=S.fromList [a | (a,_,_)<-edges]
            terminal=[s | (i,s)<-M.elems nodes,S.notMember i outgoing]
            tuples=[(r0,r1,end) | s<-terminal,
              [C.B 32 _ (Just r0),C.B 32 _ (Just r1)]<-[M.elems (SC.results s)],
              Just (C.B 32 _ (Just end))<-[M.lookup counter (SC.cells (SC.shared s))]]
        unless (length tuples==length terminal && S.fromList tuples==S.fromList want)
          (fail (n++": incomplete or unexpected terminal states: "++show tuples))
        putStrLn (n++" (return0,return1,counter): "++show (S.toAscList (S.fromList tuples)))
  unless (direct==expected && lowered==expected) (fail ("incorrect source access modes: "++show (direct,lowered)))
  check "indivisible" [(1,2,2),(2,1,2)]
  check "split" [(1,2,2),(2,1,2),(1,1,1)]

main :: IO ()
main = do
  args<-getArgs
  case args of
    ["--access-modes",path] -> checkAccessModes path
    ["--operand-locks",path] -> checkOperandLocks path
    folder:paths | not(null paths)->do
      units<-mapM (\p->loadUnit p p) paths
      (anf,open)<-either fail pure (reify units >>= indexCallers)
      unless (null open) (fail "unresolved ANF field calls")
      sigs<-either fail pure (functionSignatures units)
      cps<-either fail pure (L.normalize sigs anf)
      book<-either fail pure (SC.program cps)
      let heap=M.fromList [("mapping.wb_err",C.value 32 0),("mapping.flags",C.value 64 3),
                           ("file.f_wb_err",C.value 32 0),("file.f_mapping",C.P "mapping")]
      -- Establish the recorded error by executing the imported writer itself.
      recorded<-either fail pure (CPSFlow.run cps C.concreteBranch 2048 (A.External "errseq_set")
        [C.P "mapping.wb_err",C.value 32 (-5)] heap (\_ h->Right h))
      mapM_ (\(name,entry,actuals)->do
        let initial=SC.start (replicate 2 (A.External entry,actuals)) recorded
        graph<-either fail pure (explore 50000 book initial)
        writeGraph book initial (folder</>name) graph)
        [("unprotected","errseq_check_and_advance",[C.P "mapping.wb_err",C.P "file.f_wb_err"]),
         ("file-locked","file_check_and_advance_wb_err",[C.P "file"])]
    _->fail "usage: explore_c_threads output-directory inputs.i"
