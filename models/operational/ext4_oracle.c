/* Author: Carter Schonwald.
 * Controlled call boundaries around an UNMODIFIED extracted kernel function.
 * No helper implementation, filesystem state, or kernel execution is claimed.
 * Trace IDs match the Haskell validator's Call constructors.
 */
#include <stdbool.h>
#include <stddef.h>

typedef long long loff_t;
struct super_block { void *s_bdev; void *s_journal; };
struct inode { struct super_block *i_sb; };
struct address_space { struct inode *host; };
struct file { struct address_space *f_mapping; };

static const int *answers;
static int *events;
static int event_count;
static void event(int id) { events[event_count++] = id; }

static int ext4_emergency_state(struct super_block *sb)
{ (void)sb; event(1); return answers[0]; }
static bool sb_rdonly(struct super_block *sb)
{ (void)sb; event(2); return answers[1] != 0; }
static int file_write_and_wait_range(struct file *f, loff_t start, loff_t end)
{ (void)f; (void)start; (void)end; event(3); return answers[2]; }
static struct super_block *get_ext4_sb(struct super_block *sb)
{ event(4); return sb; }
static int ext4_fsync_nojournal(struct file *f, loff_t start, loff_t end,
                               int datasync, bool *needs_barrier)
{
    (void)f; (void)start; (void)end; (void)datasync;
    event(5); *needs_barrier = answers[5] != 0; return answers[4];
}
static int ext4_fsync_journal(struct inode *inode, bool datasync, bool *needs_barrier)
{
    (void)inode; (void)datasync;
    event(6); *needs_barrier = answers[5] != 0; return answers[4];
}
static int blkdev_issue_flush(void *device)
{ (void)device; event(7); return answers[6]; }
static int file_check_and_advance_wb_err(struct file *f)
{ (void)f; event(8); return answers[7]; }

#define EXT4_SB(sb) get_ext4_sb(sb)
#define unlikely(x) (x)
#define ASSERT(x) ((void)0)
#define trace_ext4_sync_file_enter(inode, datasync) ((void)0)
#define trace_ext4_sync_file_exit(inode, ret) ((void)0)

/* Generated from the pinned Git blob, never manually transcribed. */
#include "ext4_sync_file.inc"

int oracle_ext4(const int *inputs, int *trace, int *length)
{
    struct super_block sb = {NULL, inputs[3] ? &sb : NULL};
    struct inode inode = {&sb};
    struct address_space mapping = {&inode};
    struct file file = {&mapping};
    answers = inputs;
    events = trace;
    event_count = 0;
    int ret = ext4_sync_file(&file, 0, 4095, 0);
    *length = event_count;
    return ret;
}
