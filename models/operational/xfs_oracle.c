/* Author: Carter Schonwald. Controlled boundaries around the extracted,
 * unmodified xfs_file_fsync. No kernel execution or helper fidelity claim. */
#include <stdbool.h>
#include <stddef.h>
#define STATIC static
#define EIO 5
#define XFS_ITRUNCATED 1
typedef long long loff_t;
struct xfs_buftarg { void *bt_bdev; };
struct xfs_inode { void *i_mount; void *i_itemp; struct xfs_buftarg target; };
struct address_space { struct xfs_inode *host; };
struct file { struct address_space *f_mapping; };
static const int *answers;
static int *events;
static int count;
static void event(int id) { events[count++] = id; }
#define XFS_I(inode) (inode)
#define trace_xfs_file_fsync(ip) ((void)0)
static int file_write_and_wait_range(struct file *f, loff_t start, loff_t end)
{ (void)f; (void)start; (void)end; event(1); return answers[0]; }
static bool xfs_is_shutdown(void *mount)
{ (void)mount; event(2); return answers[1] != 0; }
static void xfs_iflags_clear(struct xfs_inode *ip, int flag)
{ (void)ip; (void)flag; event(3); }
static int xfs_log_force_inode(struct xfs_inode *ip, bool datasync, int *flushed)
{ (void)ip; event(datasync ? 5 : 4); *flushed = answers[4]; return answers[3]; }
static struct xfs_buftarg *xfs_inode_buftarg(struct xfs_inode *ip)
{ return &ip->target; }
static int blkdev_issue_flush(void *device)
{ (void)device; event(6); return answers[5]; }
#include "xfs_file_fsync.inc"
int oracle_xfs(const int *inputs, int *trace, int *length)
{
    struct xfs_inode inode = {NULL, inputs[2] ? &inode : NULL, {NULL}};
    struct address_space mapping = {&inode};
    struct file file = {&mapping};
    answers = inputs; events = trace; count = 0;
    int result = xfs_file_fsync(&file, 0, 4095, inputs[6]);
    *length = count;
    return result;
}
