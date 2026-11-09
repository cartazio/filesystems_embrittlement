/* Author: Carter Schonwald. Original caller, controlled helper responses.
 * No kernel execution, helper effects, concurrency, or feasibility claim. */
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <limits.h>
#include <stdlib.h>
typedef long long loff_t;
typedef uint64_t u64;
#define ENOENT 2
#define BTRFS_TRANS_DIO_WRITE_STUB ((void *)1)
#define BTRFS_ILOCK_MMAP 1
#define BTRFS_INODE_NEEDS_FULL_SYNC 1
#define BTRFS_INODE_COW_WRITE_ERROR 2
#define BTRFS_NO_LOG_SYNC 256
#define BTRFS_LOG_FORCE_COMMIT (-4096)
#define IS_ERR(p) ((intptr_t)(p) < 0)
#define PTR_ERR(p) ((int)(intptr_t)(p))
#define ASSERT(...) ((void)0)
#define trace_btrfs_sync_file_enter(...) ((void)0)
#define trace_btrfs_sync_file_exit(...) ((void)0)
#define btrfs_assert_inode_locked(...) ((void)0)
struct btrfs_fs_info { int unused; };
struct btrfs_root { struct btrfs_fs_info *fs_info; };
struct btrfs_inode { struct btrfs_root *root; int i_mmap_lock; unsigned long runtime_flags;
    struct { void *i_mapping; } vfs_inode; };
struct dentry { struct btrfs_inode *inode; };
struct file { struct dentry *dentry; };
struct btrfs_trans_handle { bool in_fsync; };
struct btrfs_log_ctx { int ordered_extents; void *scratch_eb; };
struct task { void *journal_info; };
static struct task task;
#define current (&task)
#define file_dentry(f) ((f)->dentry)
#define d_inode(d) ((d)->inode)
#define BTRFS_I(i) (i)
static const int *a;
static int *events, count, starts;
static struct btrfs_trans_handle transaction;
static void event(int n) { if (count >= 64) abort(); events[count++] = n; }
static void range(loff_t start,loff_t end) { if(start != 0 || end != LLONG_MAX) abort(); }
static void btrfs_init_log_ctx(struct btrfs_log_ctx *c,struct btrfs_inode *i)
{ (void)i; event(1); c->scratch_eb=NULL; }
static int start_ordered_ops(struct btrfs_inode *i,loff_t s,loff_t e)
{ (void)i; range(s,e); event(2); return a[++starts]; }
static void down_write(int *p) { (void)p; event(3); }
static void up_write(int *p) { (void)p; event(4); }
static void btrfs_inode_lock(struct btrfs_inode *i,int f) { (void)i;(void)f;event(5); }
static void btrfs_inode_unlock(struct btrfs_inode *i,int f) { (void)i;(void)f;event(6); }
static bool test_bit(int bit,unsigned long *p) { (void)p;if(bit!=1)abort();event(7);return a[3]; }
static bool btrfs_is_zoned(struct btrfs_fs_info *i) { (void)i;event(8);return a[4]; }
static int btrfs_wait_ordered_range(struct btrfs_inode *i,loff_t s,u64 len)
{ (void)i;if(s!=0 || len != ((u64)1<<63))abort();event(9);return a[5]; }
static void clear_bit(int bit,unsigned long *p) { (void)p;event(bit==2?10:15); }
static void btrfs_get_ordered_extents_for_logging(struct btrfs_inode *i,int *p)
{ (void)i;(void)p;event(11); }
static int filemap_fdatawait_range(void *p,loff_t s,loff_t e)
{ (void)p;range(s,e);event(12);return a[6]; }
static bool test_and_clear_bit(int b,unsigned long *p) { (void)b;(void)p;event(13);return a[7]; }
static bool skip_inode_logging(struct btrfs_log_ctx *c) { (void)c;event(14);return a[8]; }
static void btrfs_init_log_ctx_scratch_eb(struct btrfs_log_ctx *c)
{ event(16);c->scratch_eb=a[11]?&transaction:NULL; }
static struct btrfs_trans_handle *btrfs_start_transaction(struct btrfs_root *r,int n)
{ (void)r;(void)n;event(17);return a[9]?(void *)(intptr_t)a[9]:&transaction; }
static int btrfs_log_dentry_safe(struct btrfs_trans_handle *t,struct dentry *d,struct btrfs_log_ctx *c)
{ (void)d;(void)c;if(!t->in_fsync)abort();event(18);return a[10]; }
static void free_extent_buffer(void *p) { event(p?19:20); }
static void btrfs_release_log_ctx_extents(struct btrfs_log_ctx *c) { (void)c;event(21); }
static int btrfs_end_transaction(struct btrfs_trans_handle *t) { (void)t;event(22);return a[12]; }
static int btrfs_sync_log(struct btrfs_trans_handle *t,struct btrfs_root *r,struct btrfs_log_ctx *c)
{ (void)t;(void)r;(void)c;event(23);return a[13]; }
static struct btrfs_trans_handle *btrfs_attach_transaction_barrier(struct btrfs_root *r)
{ (void)r;event(24);return a[14]?(void *)(intptr_t)a[14]:&transaction; }
static int btrfs_commit_transaction(struct btrfs_trans_handle *t) { (void)t;event(25);return a[15]; }
static int file_check_and_advance_wb_err(struct file *f) { (void)f;event(26);return a[16]; }
#include "btrfs_sync_file.inc"
int oracle_btrfs(const int *inputs,int *trace,int *length)
{
    struct btrfs_fs_info info={0}; struct btrfs_root root={&info};
    struct btrfs_inode inode={.root=&root}; struct dentry dentry={&inode}; struct file file={&dentry};
    a=inputs;events=trace;count=0;starts=0;transaction.in_fsync=false;
    task.journal_info=a[0]?BTRFS_TRANS_DIO_WRITE_STUB:NULL;
    int result=btrfs_sync_file(&file,123,456,0);
    if(task.journal_info!=NULL)abort();
    *length=count;return result;
}
