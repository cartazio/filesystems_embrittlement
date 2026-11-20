/* Author: Carter Schonwald. Independent native execution of scalar fixtures. */
#include <stdio.h>
#include <string.h>
#include "fixtures/scalars.c"
volatile int vg;
int main(void) {
  char name[64]; unsigned long long x, y;
  while (scanf("%63s %llu %llu", name, &x, &y) == 3) {
#define CASE(n, w, t, args) if (strcmp(name, #n) == 0) { \
  printf("%u %llu\n", w, (unsigned long long)(t)n args); continue; }
    CASE(negative,32,unsigned,((int)x))
    CASE(widen,64,unsigned long long,((int)x))
    CASE(boolcast,32,unsigned,((int)x))
    CASE(shortc,32,unsigned,())
    CASE(narrow,8,unsigned char,((unsigned)x))
    CASE(promote,32,unsigned,((unsigned char)x))
    CASE(unary_promote,32,unsigned,((unsigned char)x))
    CASE(store_result,32,unsigned,((unsigned)x))
    CASE(sum_chars,32,unsigned,((unsigned char)x,(unsigned char)y))
    CASE(widen_not,64,unsigned long long,((unsigned char)x))
    CASE(widen_neg,64,unsigned long long,((unsigned char)x))
    CASE(call_not,64,unsigned long long,((unsigned char)x))
    CASE(nested_not,64,unsigned long long,((unsigned char)x))
    CASE(add_not,64,unsigned long long,((unsigned char)x))
    CASE(compare_not,32,unsigned,((unsigned char)x))
    CASE(assign_not,64,unsigned long long,((unsigned char)x))
    CASE(init_not,64,unsigned long long,((unsigned char)x))
    CASE(compound_not,64,unsigned long long,((unsigned char)x))
    CASE(choose,32,unsigned,((int)x))
    CASE(volatile_sc,32,unsigned,())
    CASE(shift_left,32,unsigned,((unsigned)x,y))
    CASE(shift_right,32,unsigned,((int)x,y))
    CASE(shift_unsigned,32,unsigned,((unsigned)x,y))
    CASE(straight_line,32,unsigned,((unsigned)x))
    CASE(merge,32,unsigned,((int)x))
    CASE(count_loop,32,unsigned,((unsigned)x))
    CASE(compound_pointer,32,unsigned,())
    CASE(recursive_sum,32,unsigned,((unsigned)x))
    CASE(two_calls,32,unsigned,((unsigned)x))
    CASE(parameter_diamond,32,unsigned,((unsigned)x,(unsigned)y))
    CASE(parameter_loop,32,unsigned,((unsigned)x))
    CASE(parameter_call,32,unsigned,((unsigned)x))
    CASE(parameter_shadow,32,unsigned,((unsigned)x))
    CASE(parameter_recursive,32,unsigned,((unsigned)x))
    CASE(parameter_capture,32,unsigned,((unsigned)x))
    CASE(parameter_pointer_entry,32,unsigned,())
#undef CASE
    return 2;
  }
  return 0;
}
