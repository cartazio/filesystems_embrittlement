/* Author: Carter Schonwald. Host execution of the same pinned functions.
 * Kernel helper effects are a single-observer sequential boundary. */
#include "errseq_boundary.h"
#include <stdio.h>

extern int file_check_and_advance_wb_err(struct file *);

int main(void)
{
    unsigned wb, cursor;
    while (scanf("%u %u", &wb, &cursor) == 2) {
        struct address_space mapping = { .wb_err = wb, .flags = 3 };
        struct file file = { .f_wb_err = cursor, .f_mapping = &mapping };
        unsigned first = (unsigned)file_check_and_advance_wb_err(&file);
        unsigned next = (unsigned)file_check_and_advance_wb_err(&file);
        printf("%u %u %u %u %lu\n", first, next, mapping.wb_err, file.f_wb_err, mapping.flags);
    }
    return ferror(stdin) ? 1 : 0;
}
