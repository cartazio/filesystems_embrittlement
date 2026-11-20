/* Author: Carter Schonwald. The producers are opaque calls with observable order. */
extern int a(void), b(void), c(void), sink(int, int);
int pair(void) { return sink(a(), b()); }
int nested(void) { return sink(a(), b() + c()); }
extern int stamp(int), pack(int, int);
int value_order(void) { return pack(stamp(1), stamp(2)); }
int repeat(void) { pair(); return pair(); }

/* Fixed initial state x=y=0 supplied by the runner. Only final memory and
   the ordered result packet are observed (not the order of call events). */
int group_x, group_y;
int mark_x(void) { group_x = 1; return 1; }
int mark_y(void) { group_y = 1; return 2; }
int sample_xy(void) { int x = group_x; return x & group_y; }
int observe3(int a0, int b0, int c0) { return (a0 << 4) | (b0 << 2) | c0; }
int group_ab(void) { return observe3(mark_x(), mark_y(), 0); }
int group_ac(void) { return observe3(mark_x(), 0, sample_xy()); }
int group_bc(void) { return observe3(0, mark_y(), sample_xy()); }
int group_abc(void) { return observe3(mark_x(), mark_y(), sample_xy()); }

/* Middle argument samples the two writes. The outer function exposes only
   its positional argument, never the order of the three calls. */
int sample_bits(void) { int x = group_x; return x | (group_y << 1); }
int middle(int left, int sample, int right) { return sample; }
int group_middle(void) { return middle(mark_x(), sample_bits(), mark_y()); }

/* Computing the destination is an operand too. Both calls touch group_x
   only in their non-interleaved bodies. The final store is to group_y. */
int *destination(void) { group_x = (group_x << 2) + 1; return &group_y; }
int source(void) { group_x = (group_x << 2) + 2; return 7; }
int assignment_order(void) { return (*destination() = source()); }
int compound_order(void) { return (*destination() += source()); }

volatile unsigned volatile_x, volatile_y;
unsigned volatile_compound(void) { return volatile_x += volatile_y; }
