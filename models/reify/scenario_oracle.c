/* Author: Carter Schonwald. Native calls implementing the scenario protocols.
 * This is a sequential helper harness, not a kernel execution. */
#include "errseq_boundary.h"
#include <stdio.h>
#include <string.h>
extern errseq_t errseq_set(errseq_t *, int), errseq_sample(errseq_t *);
extern int file_check_and_advance_wb_err(struct file *);
static void row(const char *step, int is_void, unsigned result,
                const struct address_space *m, const struct file *a, const struct file *b)
{
    printf("%s ", step);
    if (is_void) printf("void"); else printf("32:%u", result);
    printf(" 32:%u 32:%u 32:%u 64:%llu\n", m->wb_err, a->f_wb_err,
           b->f_wb_err, (unsigned long long)m->flags);
}
int main(void)
{
    char scenario[64]; unsigned error;
    while (scanf("%63s %u", scenario, &error)==2) {
        struct address_space m={.wb_err=0,.flags=3};
        struct file a={.f_wb_err=0,.f_mapping=&m};
        struct file b={.f_wb_err=0,.f_mapping=&m};
        unsigned r=errseq_set(&m.wb_err,(int)error);
        row("record",0,r,&m,&a,&b);
        if (strcmp(scenario,"sample_before")==0) {
            r=errseq_sample(&m.wb_err); row("sample",0,r,&m,&a,&b);
            b.f_wb_err=r; row("store:file_b.f_wb_err",1,0,&m,&a,&b);
        }
        r=(unsigned)file_check_and_advance_wb_err(&a); row("first",0,r,&m,&a,&b);
        if (strcmp(scenario,"sample_after")==0) {
            r=errseq_sample(&m.wb_err); row("sample",0,r,&m,&a,&b);
            b.f_wb_err=r; row("store:file_b.f_wb_err",1,0,&m,&a,&b);
        }
        struct file *second=strcmp(scenario,"shared_cursor")==0 ? &a : &b;
        r=(unsigned)file_check_and_advance_wb_err(second); row("second",0,r,&m,&a,&b);
    }
    return ferror(stdin) ? 1 : 0;
}
