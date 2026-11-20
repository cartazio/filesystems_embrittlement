/* Author: Carter Schonwald. Sequential helper implementations shared by oracles. */
#include "errseq_boundary.h"
/* Sequential oracle interpretation, not an implementation of Linux concurrency. */
errseq_t __reify_read_once_errseq(const volatile errseq_t *p) { return *p; }
errseq_t cmpxchg(errseq_t *p, errseq_t old, errseq_t new_value)
{
    errseq_t actual=*p;
    if(actual==old) *p=new_value;
    return actual;
}
void spin_lock(int *p) { (void)p; }
void spin_unlock(int *p) { (void)p; }
void trace_file_check_and_advance_wb_err(struct file *p, errseq_t old)
{ (void)p; (void)old; }
void clear_bit(int i, unsigned long *p) { *p &= ~(1UL << i); }
