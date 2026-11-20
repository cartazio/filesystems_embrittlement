-- Author: Carter Schonwald
-- Link the parsed C bodies to a single inode, one folio and one ioend.
-- Classify the *path*, not just the filesystem. A bookkeeping field is
-- not a durability fact. Successful clean publication belongs to the caller.
module KernelAppend
  ( Path(..), paths, pathName, Delta(..), Book, deriveBook, delta, block,
    Notice(..), observeNotice ) where

import CProjection
import Control.Monad (unless)
import Data.Bits (clearBit, testBit)
import qualified Data.Map.Strict as M

data Path = Ext4BH | Ext4Iomap | Xfs | Btrfs deriving (Eq,Ord,Show,Enum,Bounded)
paths :: [Path]
paths = [minBound..maxBound]
pathName :: Path -> String
pathName p = case p of
  Ext4BH -> "ext4-bh"; Ext4Iomap -> "ext4-iomap"; Xfs -> "xfs"; Btrfs -> "btrfs"

block :: Integer
block = 4096
data Delta = Delta { recorded :: Integer, tailInstalled :: Bool, completionError :: Integer,
                     evidence :: [(Loc,String)] } deriving Show
data Notice = Clean | PendingEIO | Consumed deriving (Eq,Ord,Show,Enum,Bounded)
data Book = Book (M.Map (Path,Bool) Delta) (M.Map Notice (Integer,Notice))
delta :: Book -> Path -> Bool -> Delta
delta (Book m _) p f = m M.! (p,f)  -- all enum inhabitants constructed together
observeNotice :: Book -> Notice -> (Integer,Notice)
observeNotice (Book _ m) n = m M.! n
deriveBook :: Program -> Either String Book
deriveBook pg = Book <$> (M.fromList <$> mapM row [(p,f) | p <- paths, f <- [False,True]])
                     <*> (M.fromList <$> mapM (reportRow pg) [minBound..maxBound])
  where row k@(p,f) = case derive pg p f of
          Left e -> Left (pathName p ++ ", data-error=" ++ show f ++ ": " ++ e)
          Right d -> Right (k,d)

-- Closed three-state projection of a single publication on one description.
-- Generate the observer, including the cursor store, rather than scripting
-- "first fsync EIO, second fsync OK" as two independent helper answers.
reportRow :: Program -> Notice -> Either String (Notice,(Integer,Notice))
reportRow pg initial = do
  let wordsOf Clean = (0,0); wordsOf PendingEIO = (5,0); wordsOf Consumed = (4101,4101)
      (word,cursor) = wordsOf initial
      mem = M.fromList [("file.f_mapping",Ptr "map"),("map.wb_err",N word),("file.f_wb_err",N cursor),
                        ("map.flags",N 3),("ERRSEQ_SEEN",N 4096),("ERRNO_MASK",N 4095),
                        ("AS_EIO",N 0),("AS_ENOSPC",N 1)]
  ((ret,w,c),_,_) <- run pg ground mem $ do
    ret <- invoke "observer" "file_check_and_advance_wb_err" [Ptr "file"] >>= number
    flags <- peek "map.flags" >>= number
    unless (flags == 0) (stop "observer did not clear legacy flags")
    (,,) ret <$> (peek "map.wb_err" >>= number) <*> (peek "file.f_wb_err" >>= number)
  case [s | s <- [minBound..maxBound], wordsOf s == (w,c)] of
    [s] -> Right (initial,(ret,s))
    _ -> Left ("reporting state escapes single-publication projection: " ++ show (w,c))
  where
    ground p name args = case (name,args) of
      ("READ_ONCE",[v]) -> pure v
      ("likely",[v]) -> pure v
      ("cmpxchg",[Ptr k,old,new]) -> do
        actual <- peek k
        if actual == old then poke k new else pure ()
        pure actual
      ("clear_bit",[N i,Ptr k]) -> do
        old <- peek k >>= number; poke k (N (clearBit old (fromInteger i))); pure Void
      _ | name `elem` words "spin_lock spin_unlock trace_file_check_and_advance_wb_err" -> pure Void
        | otherwise -> stop ("missing observer primitive at " ++ p ++ ": " ++ name)

derive :: Program -> Path -> Bool -> Either String Delta
derive pg path failed = do
  ((bytes,mapped,err),_,logbook) <- run pg hooks initial $ do
    let call = invoke "entry"
    e <- case path of
      Ext4BH -> do
        rc <- call "mpage_map_and_submit_extent" [Ptr "handle",Ptr "mpd",Ptr "giveUp"]
        submitted <- peek "submitted"
        unless (rc == N 0 && submitted == N block) (stop ("not one full folio submission: " ++ show (rc,submitted)))
        call "ext4_end_io_end" [Ptr "end"] >>= number
      Ext4Iomap -> call "ext4_iomap_finish_ioend" [Ptr "io"] >> peek "completed" >>= number
      Xfs -> call "xfs_end_ioend_write" [Ptr "io"] >> peek "completed" >>= number
      Btrfs -> call "btrfs_finish_one_ordered" [Ptr "oe"] >>= number
    let field = case path of
          Ext4BH -> "inode.i_disksize"; Ext4Iomap -> "inode.i_disksize"
          Xfs -> "inode.i_disk_size"; Btrfs -> "inode.disk_i_size"
    r <- peek field >>= number
    m <- peek "tailMapped" >>= truth
    pure (r,m,e)
  pure (Delta bytes mapped err logbook)
  where
    n k x = (k,N x); ptr k x = (k,Ptr x)
    failBit = if failed then 1 else 0
    initial = M.fromList $
      [n "NULL" 0,n "false" 0,n "true" 1,n "EIO" 5,
       n "live" (2*block),n "tailMapped" 0,
       n "inode.i_disksize" block,n "inode.i_disk_size" block,n "inode.disk_i_size" block,
       ptr "mpd.inode" "inode",ptr "mpd.wbc" "wbc",n "wbc.nr_to_write" 1,
       n "mpd.start_pos" block,ptr "mpd.io_submit.io_end" "end",n "mpd.map.m_len" 1,
       n "mpd.map.m_lblk" 1,n "folio.index" 1,ptr "inode.i_mapping" "mapping",
       ptr "end.inode" "inode",ptr "end.handle" "handle",ptr "inode.i_sb" "sb",
       ptr "io.io_inode" "inode",ptr "inode.i_mount" "mount",n "io.io_size" block,
       n "io.io_offset" block,n "io.io_bio.bi_status" failBit,n "io.io_private" 0,
       n "EXT4_IOMAP_IOEND_DISKSIZE_GROW_IO" 1,n "io.io_flags" 2,
       n "IOMAP_IOEND_SHARED" 1,n "IOMAP_IOEND_UNWRITTEN" 2,n "IOMAP_IOEND_DIRECT" 4,
       n "EXT4_IO_END_FAILED" 1,n "EXT4_IO_END_UNWRITTEN" 2,n "end.flag" (2+failBit),
       ptr "oe.inode" "inode",ptr "inode.root" "root",ptr "root.fs_info" "fs",
       ptr "fs.tree_root" "otherRoot",n "oe.file_offset" block,n "oe.num_bytes" block,
       n "oe.flags" failBit,n "inode.file_extent_tree" 0,
       n "EXTENT_DELALLOC_NEW" 1,n "EXTENT_DEFRAG" 2,n "EXTENT_LOCKED" 4,
       n "EXTENT_FINISHING_ORDERED" 8,n "XFS_BMAPI_CONVERT_ONLY" 2,
       n "ENOSR" 63] ++ zip (words "BTRFS_ORDERED_IOERR BTRFS_ORDERED_NOCOW BTRFS_ORDERED_PREALLOC BTRFS_ORDERED_DIRECT BTRFS_ORDERED_ENCODED BTRFS_ORDERED_TRUNCATED BTRFS_ORDERED_COMPRESSED") (map N [0..])

    hooks site fun args = case (fun,args) of
      ("filemap_get_folios",[Ptr "mapping",Ptr cursor,N end,Ptr batch]) -> do
        current <- peek cursor >>= number
        if current == 1 && end == 1 then do
          poke cursor (N 2); poke (batch ++ ".folios[0]") (Ptr "folio"); pure (N 1)
        else stop ("outside singleton folio batch at " ++ site)
      ("mpage_process_folio",[_,Ptr "folio",_,_,Ptr more]) -> do
        note site "boundary: this folio fully mapped; no further mapping pass or submission in helper"
        poke more (N 0); pure (N 0)
      ("ext4_bio_write_folio",[_,Ptr "folio",N len]) -> do
        note site ("boundary: submit " ++ show len ++ " bytes, not a completion")
        poke "submitted" (N len); pure Void
      ("folio_pos",_) -> pure (N block)
      ("folio_size",_) -> pure (N block)
      ("folio_nr_pages",_) -> pure (N 1)
      ("ext4_alloc_io_end_vec",_) -> pure (Ptr "vec")
      ("i_size_read",_) -> peek "live"
      ("EXT4_I",[x]) -> pure x
      ("XFS_I",[x]) -> pure x
      ("VFS_I",[x]) -> pure x
      ("M_RES",_) -> pure (Ptr "reservations")
      ("EXT4_SB",_) -> pure (Ptr "sb")
      ("IS_ERR",[_]) -> pure (N 0) -- acquired handles/objects are valid in this scope
      ("READ_ONCE",[x]) -> pure x
      ("unlikely",[x]) -> pure x
      ("min",[N x,N y]) -> pure (N (min x y))
      ("blk_status_to_errno",[N s]) | s == 0 || s == 1 -> pure (N (if s == 0 then 0 else -5))
      ("iomap_finish_ioends",[_,e]) -> note site ("completion errno " ++ show e) >> poke "completed" e >> pure Void
      ("ext4_journal_start",_) -> pure (Ptr "handle")
      ("btrfs_join_transaction",_) -> pure (Ptr "trans")
      ("EXT4_LBLK_TO_B",[_,N l]) -> pure (N (l*block))
      ("EXT4_PG_TO_LBLK",[_,x]) -> pure x
      ("EXT4_LBLK_TO_PG",[_,x]) -> pure x
      ("WARN_ON_ONCE",[v]) -> do bad <- truth v; if bad then stop ("unexpected warning at " ++ site) else pure (N 0)
      ("btrfs_test_opt",_) -> pure (N 0) -- no sync discard
      ("test_opt",_) -> pure (N 0) -- no ext4 DATA_ERR_ABORT
      ("test_bit",[N i,Ptr ref]) | i >= 0 && i < 32 -> do
        w <- peek ref >>= number
        pure (N (if testBit w (fromInteger i) then 1 else 0))
      ("BUG_ON",[v]) -> do bad <- truth v; if bad then stop ("BUG_ON at " ++ site) else pure Void
      ("WRITE_ONCE",_) -> stop "WRITE_ONCE must be lowered as a store, not a function"
      ("xfs_valid_startblock",_) -> pure (N 1)
      ("XFS_B_TO_FSBT",[_,N b]) -> pure (N (b `div` block))
      ("XFS_B_TO_FSB",[_,N b]) -> pure (N ((b+block-1) `div` block))
      ("XFS_FSB_TO_B",[_,N b]) -> pure (N (b*block))
      ("xfs_bmapi_write",xs) | [_,_,_,N count,_,_,Ptr imap,_] <- xs -> do
        poke (imap ++ ".br_blockcount") (N count)
        poke (imap ++ ".br_startblock") (N 1)
        convert site fun
      ("xfs_trans_alloc_inode",xs) | Ptr out:_ <- reverse xs -> poke out (Ptr "tx") >> pure (N 0)
      ("xfs_trans_alloc",xs) | Ptr out:_ <- reverse xs -> poke out (Ptr "tx") >> pure (N 0)
      ("ext4_convert_unwritten_io_end_vec",_) -> convert site fun
      ("ext4_convert_unwritten_extents",_) -> convert site fun
      ("insert_ordered_extent_file_extent",_) -> convert site fun
      _ | fun `elem` returnsZero -> note site ("boundary: " ++ fun ++ " => 0") >> pure (N 0)
        | fun `elem` words "ext4_chunk_trans_blocks EXT4_MAX_BLOCKS XFS_DIOSTRAT_SPACE_RES btrfs_root_id" ->
            pure (Unknown ("unobserved result of " ++ fun))
        | fun `elem` framed -> pure Void
        | otherwise -> stop ("missing boundary for " ++ fun ++ " at " ++ site ++ " " ++ show args)

    convert site fun = do
      note site ("boundary: " ++ fun ++ " successfully converts/inserts the tail mapping")
      poke "tailMapped" (N 1)
      pure (N 0)
    -- Projected frame/return agreements, NOT independent implementations.
    -- No unlisted call silently succeeds. No concurrent truncate or metadata
    -- failure; nonzoned buffered I/O, no shutdown, ordinary COW for Btrfs.
    returnsZero = words $ unwords
      ["mpage_map_one_extent ext4_mark_inode_dirty ext4_emergency_state xfs_is_shutdown",
       "ext4_journal_stop xfs_qm_dqattach xfs_iext_count_extend xfs_trans_commit",
       "btrfs_zone_finish_endio btrfs_insert_raid_extent btrfs_unpin_extent_cache",
       "add_pending_csums btrfs_update_inode_fallback"]
    framed = words $ unwords
      ["folio_batch_init folio_batch_release folio_clear_dirty_for_io folio_unlock down_write up_write ext4_debug jbd2_journal_free_reserved ext4_msg",
       "ext4_clear_io_unwritten_flag ext4_release_io_end ext4_iomap_wb_disksize_pending_wait",
       "trace_ext4_iomap_wb_update_disksize trace_xfs_unwritten_convert xfs_trans_log_inode",
       "xfs_iunlock trace_xfs_setfilesize xfs_ilock xfs_trans_ijoin spin_lock spin_unlock",
       "btrfs_lockdep_acquire btrfs_lock_extent_bits btrfs_release_delalloc_bytes",
       "btrfs_clear_extent_bit btrfs_end_transaction btrfs_mark_ordered_extent_error",
       "btrfs_drop_extent_map_range btrfs_free_reserved_extent btrfs_qgroup_free_refroot",
       "btrfs_remove_ordered_extent btrfs_cleanup_ordered_bioc_list btrfs_put_ordered_extent"]
