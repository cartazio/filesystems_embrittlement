/* Author: Carter Schonwald. Original errseq C with controlled atomic primitives.
 * Single-threaded oracle; optional replacement immediately before the first
 * cmpxchg represents a supplied interference step, not a memory-model proof.
 */
#include <stdint.h>
typedef uint32_t errseq_t;
#define MAX_ERRNO 4095
#define ilog2(n) (31 - __builtin_clz((unsigned int)(n)))
#define READ_ONCE(x) (x)
#define likely(x) (x)
#define unlikely(x) (x)
#define WARN(condition, ...) (condition)
#define EXPORT_SYMBOL(x)

static int inject;
static errseq_t replacement;
static errseq_t controlled_cmpxchg(errseq_t *p, errseq_t old, errseq_t new)
{
    if (inject) { *p = replacement; inject = 0; }
    errseq_t actual = *p;
    if (actual == old) *p = new;
    return actual;
}
#define cmpxchg(p, old, new) controlled_cmpxchg(p, old, new)
#include "errseq_original.inc"

void oracle_errseq(int operation, uint32_t initial, uint32_t cursor,
                   uint32_t error, int interfere, uint32_t other, uint32_t *out)
{
    errseq_t shared = initial;
    uint32_t ret = 0;
    inject = interfere;
    replacement = other;
    switch (operation) {
    case 0: ret = errseq_set(&shared, -(int)error); break;
    case 1: ret = errseq_sample(&shared); break;
    case 2: ret = (uint32_t)errseq_check(&shared, cursor); break;
    case 3: ret = (uint32_t)errseq_check_and_advance(&shared, &cursor); break;
    }
    out[0] = shared;
    out[1] = cursor;
    out[2] = ret;
}
