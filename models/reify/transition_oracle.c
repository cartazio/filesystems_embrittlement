/* Author: Carter Schonwald. Native single-action transition oracle. */
#include "errseq_boundary.h"
#include <stdio.h>
#include <string.h>
extern errseq_t errseq_set(errseq_t *, int), errseq_sample(errseq_t *);
extern int file_check_and_advance_wb_err(struct file *);
int main(void)
{
    char action[64]; unsigned wb,ca,cb; unsigned long long flags;
    while(scanf("%63s %u %u %u %llu",action,&wb,&ca,&cb,&flags)==5) {
        struct address_space m={.wb_err=wb,.flags=(unsigned long)flags};
        struct file a={.f_wb_err=ca,.f_mapping=&m},b={.f_wb_err=cb,.f_mapping=&m};
        unsigned result;
        if(strcmp(action,"record_eio")==0) result=errseq_set(&m.wb_err,-5);
        else if(strcmp(action,"record_enospc")==0) result=errseq_set(&m.wb_err,-28);
        else if(strcmp(action,"observe_a")==0) result=(unsigned)file_check_and_advance_wb_err(&a);
        else if(strcmp(action,"observe_b")==0) result=(unsigned)file_check_and_advance_wb_err(&b);
        else if(strcmp(action,"sample_b")==0) { result=errseq_sample(&m.wb_err); b.f_wb_err=result; }
        else return 2;
        printf("32:%u 32:%u 32:%u 32:%u 64:%llu\n",result,m.wb_err,a.f_wb_err,b.f_wb_err,(unsigned long long)m.flags);
    }
    return ferror(stdin) ? 1 : 0;
}
