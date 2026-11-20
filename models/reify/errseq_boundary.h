/* Author: Carter Schonwald. Single observer, sequential helper boundary.
 * These are projection layouts, NOT offsets in a configured Linux build. */
#pragma once
typedef unsigned int errseq_t;
struct address_space { errseq_t wb_err; unsigned long flags; };
struct file { errseq_t f_wb_err; struct address_space *f_mapping; int f_lock; };
#define MAX_ERRNO 4095
#define ilog2(x) (31 - __builtin_clz(x))
/* Projection intrinsic: all READ_ONCE operands in these pinned inputs are
 * errseq_t. Retain the marked access, not a claim about arbitrary volatile C.
 * No ordering or atomicity interpretation is imposed by this declaration. */
extern errseq_t __reify_read_once_errseq(const volatile errseq_t *);
#define READ_ONCE(x) __reify_read_once_errseq(&(x))
#define likely(x) (x)
#define unlikely(x) (x)
#define WARN(cond,...) (cond)
#define EXPORT_SYMBOL(x)
#define AS_EIO 0
#define AS_ENOSPC 1
extern errseq_t cmpxchg(errseq_t *,errseq_t,errseq_t);
extern void spin_lock(int *), spin_unlock(int *);
extern void clear_bit(int,unsigned long *);
extern void trace_file_check_and_advance_wb_err(struct file *,errseq_t);
extern int errseq_check(errseq_t *,errseq_t), errseq_check_and_advance(errseq_t *,errseq_t *);
