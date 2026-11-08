/* Author: Carter Schonwald. Original blk_insert_flush with controlled helper
 * effects. Valid single-bio request, initially not part of a flush sequence. */
#include <stdbool.h>
#include <stddef.h>
#define REQ_PREFLUSH 1u
#define REQ_FUA 2u
#define REQ_SYNC 4u
#define BLK_FEAT_FUA 16u
#define REQ_FSEQ_PREFLUSH 1u
#define REQ_FSEQ_DATA 2u
#define REQ_FSEQ_POSTFLUSH 4u
#define REQ_FSEQ_ACTIONS 7u
#define WARN_ON_ONCE(x) ((void)(x))
#define spin_lock_irq(x) ((void)(x))
#define spin_unlock_irq(x) ((void)(x))
struct request_queue { struct { unsigned features; } limits; bool cache; };
struct blk_flush_queue { int mq_flush_lock; unsigned flush_data_in_flight; };
struct request {
    struct request_queue *q;
    void *mq_ctx, *bio, *biotail;
    unsigned cmd_flags, sectors;
    struct { unsigned seq; } flush;
};
static struct blk_flush_queue fq;
static int ended, initialized;
static struct blk_flush_queue *blk_get_flush_queue(void *ctx)
{ (void)ctx; return &fq; }
static unsigned blk_rq_sectors(struct request *rq) { return rq->sectors; }
static bool blk_queue_write_cache(struct request_queue *q) { return q->cache; }
static void blk_mq_end_request(struct request *rq, int status)
{ (void)rq; (void)status; ended++; }
static void blk_rq_init_flush(struct request *rq)
{ rq->flush.seq = 0; initialized++; }
static void blk_flush_complete_seq(struct request *rq, struct blk_flush_queue *queue,
                                   unsigned seq, int status)
{ (void)queue; (void)status; rq->flush.seq |= seq; }
#include "blk_insert_flush.inc"

void oracle_block_flush(const int *inputs, int *output)
{
    struct request_queue q = {{inputs[1] ? BLK_FEAT_FUA : 0}, inputs[0] != 0};
    struct request rq = {&q, NULL, NULL, NULL,
        (inputs[3] ? REQ_PREFLUSH : 0) | (inputs[4] ? REQ_FUA : 0) |
        (inputs[5] ? REQ_SYNC : 0) | 8u, inputs[2] ? 8u : 0u, {0}};
    fq.flush_data_in_flight = 0; ended = 0; initialized = 0;
    output[0] = blk_insert_flush(&rq);
    output[1] = rq.cmd_flags;
    output[2] = rq.flush.seq;
    output[3] = fq.flush_data_in_flight;
    output[4] = ended;
    output[5] = initialized;
}
