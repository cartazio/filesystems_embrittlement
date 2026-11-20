/* Author: Carter Schonwald.
 * Host C oracle for one iteration; *include*, do not retype, the pinned
 * function. This runs helper mocks, not a filesystem, kernel or filesystem IO.
 */
#include <stdbool.h>
#include <setjmp.h>
#include <stdio.h>
#include <stdlib.h>

typedef long long shim_off_t;
#define loff_t shim_off_t
typedef int handle_t;
typedef int ext4_io_end_t;
struct super_block { int placeholder; };
struct inode {
    struct super_block *i_sb;
    loff_t live, i_disksize;
    int i_data_sem;
    unsigned long long i_ino;
};
struct ext4_map_blocks { unsigned m_lblk, m_len; };
struct ext4_io_end_vec { loff_t offset; };
struct mpage_da_data {
    struct inode *inode;
    struct ext4_map_blocks map;
    struct { ext4_io_end_t *io_end; } io_submit;
    loff_t start_pos;
};
enum { ENOMEM = 12, EAGAIN = 11, ENOSPC = 28 };
#define EXT4_I(i) (i)
#define READ_ONCE(x) (x)
#define EXT4_LBLK_TO_B(i, b) ((void)(i), (loff_t)(b))
#define IS_ERR(p) ((p) == NULL)
#define PTR_ERR(p) ((void)(p), -ENOMEM)
#define down_write(p) ((void)(p))
#define up_write(p) ((void)(p))
#define ext4_msg(...) ((void)0)
#define ext4_error_err(...) ((void)0)
#define ext4_print_free_blocks(i) ((void)(i))
#define i_size_read(i) ((i)->live)

/* Input order follows the Haskell public integer protocol. Keep post-state
 * and return on the very same call; do not let the C driver pick a join. */
enum { OLD, LIVE, OFFSET, DIRTY, MAP_RC, SUB_RC, PART_RC, PROGRESS,
       EMERGENCY, FREE_CLUSTERS, MORE, ENTRY_POS, SUB_POS, PART_POS, COUNT };
static long long v[COUNT];
static int round_no, leading;
static jmp_buf backedge;
static struct ext4_io_end_vec vec;
static struct inode ino;
static struct mpage_da_data data;
static struct super_block sb;

static struct ext4_io_end_vec *ext4_alloc_io_end_vec(ext4_io_end_t *p) {
    (void)p; return &vec;
}
static int ext4_emergency_state(struct super_block *p) {
    (void)p; return (int)v[EMERGENCY];
}
static long long ext4_count_free_clusters(struct super_block *p) {
    (void)p; return v[FREE_CLUSTERS];
}
static int ext4_mark_inode_dirty(handle_t *h, struct inode *i) {
    (void)h; (void)i; return (int)v[DIRTY];
}
static int mpage_submit_partial_folio(struct mpage_da_data *m) {
    if (v[PART_RC] == 0) m->start_pos = v[PART_POS];
    return (int)v[PART_RC];
}
static int mpage_map_one_extent(handle_t *h, struct mpage_da_data *m) {
    (void)h; (void)m;
    ++round_no;
    if (round_no > leading + 1) longjmp(backedge, 1);
    return round_no <= leading ? 0 : (int)v[MAP_RC];
}
static int mpage_map_and_submit_buffers(struct mpage_da_data *m) {
    if (round_no <= leading) {
        m->start_pos = v[ENTRY_POS]; m->map.m_len = 1; return 0;
    }
    m->start_pos = v[SUB_POS]; m->map.m_len = (unsigned)v[MORE];
    return (int)v[SUB_RC];
}

#include "pinned_join_body.inc"

static void run(void) {
    bool give_up = false;
    ino = (struct inode){.i_sb = &sb, .live = v[LIVE], .i_disksize = v[OLD]};
    data = (struct mpage_da_data){.inode = &ino, .map = {.m_len = 1},
                                  .start_pos = v[ENTRY_POS]};
    round_no = 0; leading = v[PROGRESS] != 0;
    if (setjmp(backedge) == 0) {
        int rc = mpage_map_and_submit_extent(NULL, &data, &give_up);
        printf("return %d %lld\n", rc, ino.i_disksize);
    } else {
        /* Only an actual further mapper entry jumps here.  A further entry
         * has already run the source assignment progress=1 in the last pass. */
        printf("again 1 %lld\n", data.start_pos);
    }
}

int main(void) {
    int n;
    while ((n = scanf("%lld", &v[0])) == 1) {
        for (int i = 1; i < COUNT; ++i)
            if (scanf("%lld", &v[i]) != 1) return EXIT_FAILURE;
        run();
    }
    return n == EOF && !ferror(stdin) ? EXIT_SUCCESS : EXIT_FAILURE;
}
