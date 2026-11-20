/* Author: Carter Schonwald.
 * Field-address projection for Linux fa4ad798f6f681031775266044ba1b0cf3c670bd.
 * NOT a configured kernel ABI/layout. No helper result is supplied here.
 * EXT4_I remains the container/view boundary; EXT4_SB's real body is retained.
 * File f_inode and mapping host remain separate pointers.
 */
#pragma once
#define bool _Bool /* avoid language-c treating the typedef name as a C23 keyword */
typedef long long loff_t;
typedef unsigned int tid_t;
typedef unsigned int errseq_t;
typedef struct journal_s { unsigned long j_flags; } journal_t;
struct block_device;
struct super_block { void *s_fs_info; struct block_device *s_bdev; };
struct inode { struct super_block *i_sb; unsigned short i_mode; };
struct dentry { struct inode *d_inode; };
struct ext4_inode_info { tid_t i_datasync_tid, i_sync_tid; };
struct ext4_sb_info { journal_t *s_journal; unsigned long s_mount_opt; };
struct address_space { errseq_t wb_err; unsigned long flags; struct inode *host;
                       unsigned long nrpages; };
struct file { errseq_t f_wb_err; struct address_space *f_mapping; int f_lock;
              struct inode *f_inode; };

/* ext4.h:1881-1884, retained source body, not an arbitrary pointer answer. */
static inline struct ext4_sb_info *EXT4_SB(struct super_block *sb)
{
    return sb->s_fs_info;
}
extern struct ext4_inode_info *EXT4_I(struct inode *);
/* ext4.h:2042-2048 enum specialization, starting at zero. */
#define EXT4_STATE_NEWENTRY 5
/* ext4.h:1281,1330; jbd2.h:1410; uapi/linux/stat.h. */
#define EXT4_MOUNT_BARRIER 0x20000
#define test_opt(sb,opt) (EXT4_SB(sb)->s_mount_opt & EXT4_MOUNT_##opt)
#define JBD2_BARRIER 0x020
#define S_ISREG(mode) (((mode) & 00170000) == 0100000)
#define true 1
#define false 0
#define NULL ((void *)0)
#define likely(x) (x)
#define unlikely(x) (x)
/* Preserve the assertion failure branch; logging/BUG is an explicit boundary. */
#define ASSERT(c) do { if (!(c)) reify_assert_fail(); } while (0)
extern void reify_assert_fail(void);
extern void *ext4_journal_current_handle(void);
extern int ext4_test_inode_state(struct inode *,int);
extern void ext4_clear_inode_state(struct inode *,int);
extern struct dentry *d_find_any_alias(struct inode *), *dget_parent(struct dentry *);
extern void dput(struct dentry *);
extern int sync_inode_metadata(struct inode *,int);
extern int jbd2_trans_will_send_data_barrier(journal_t *,tid_t);
extern int ext4_fc_commit(journal_t *,tid_t), ext4_force_commit(struct super_block *);
extern int ext4_emergency_state(struct super_block *), sb_rdonly(struct super_block *);
extern int file_write_and_wait_range(struct file *,loff_t,loff_t);
extern int filemap_fdatawrite_range(struct address_space *,loff_t,loff_t);
/* This omitted body is file-local in mm/filemap.c; retain its lexical linkage. */
static void __filemap_fdatawait_range(struct address_space *,loff_t,loff_t);
extern int blkdev_issue_flush(struct block_device *);
extern void trace_ext4_sync_file_enter(struct file *,int);
extern void trace_ext4_sync_file_exit(struct inode *,int);

/* The shared errseq/observer projection, with the same object layout above. */
#define MAX_ERRNO 4095
#define EIO 5 /* include/uapi/asm-generic/errno-base.h */
#define ilog2(x) 11
/* Projection intrinsic: all READ_ONCE operands in these pinned inputs are
 * errseq_t. Retain the marked access, not a claim about arbitrary volatile C.
 * No ordering or atomicity interpretation is imposed by this declaration. */
extern errseq_t __reify_read_once_errseq(const volatile errseq_t *);
#define READ_ONCE(x) __reify_read_once_errseq(&(x))
#define WARN(cond,...) (cond)
#define EXPORT_SYMBOL(x)
#define AS_EIO 0
#define AS_ENOSPC 1
extern errseq_t cmpxchg(errseq_t *,errseq_t,errseq_t);
extern void spin_lock(int *), spin_unlock(int *);
extern void clear_bit(int,unsigned long *);
extern void trace_file_check_and_advance_wb_err(struct file *,errseq_t);
extern int errseq_check(errseq_t *,errseq_t), errseq_check_and_advance(errseq_t *,errseq_t *);
extern int file_check_and_advance_wb_err(struct file *);
