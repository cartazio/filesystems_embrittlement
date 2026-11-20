/* Author: Carter Schonwald. Native/lowered scalar regression functions. */
int negative(int x) { return x < 0; }
long long widen(int x) { return (long long)x; }
int boolcast(int x) { return (int)(_Bool)x; }
int shortc(void) { int x; return 0 && x; }
unsigned char narrow(unsigned x) { return x; }
int promote(unsigned char x) { return x + 1; }
unsigned unary_promote(unsigned char x) { return ~x; }
unsigned char cell;
int store_result(unsigned x) { return (cell = x); }
int sum_chars(unsigned char x, unsigned char y) { return x + y; }
long long widen_not(unsigned char x) { return ~x; }
long long widen_neg(unsigned char x) { return -x; }
long long callee(long long x) { return x; }
long long call_not(unsigned char x) { return callee(~x); }
long long nested_not(unsigned char x) { return -(~x); }
long long add_not(unsigned char x) { return ~x + 1LL; }
int compare_not(unsigned char x) { return ~x < -1LL; }
long long assign_not(unsigned char x) { long long y; y = ~x; return y; }
long long init_not(unsigned char x) { long long y = ~x; return y; }
long long compound_not(unsigned char x) { long long y = 5; y += ~x; return y; }
int choose(int p) { int x=5; if (p && x) return x; return 7; }
extern volatile int vg;
int volatile_sc(void) { return 0 && vg; }
unsigned shift_left(unsigned x, unsigned long long n) { return x << n; }
int shift_right(int x, unsigned long long n) { return x >> n; }
unsigned shift_unsigned(unsigned x, unsigned long long n) { return x >> n; }
unsigned straight_line(unsigned x) { unsigned y=x+1; unsigned z=y+2; return z; }
int merge(int p) { int y; if(p) y=11; else y=13; return y+1; }
unsigned count_loop(unsigned n) { unsigned i=0; while(i<n) i+=1; return i; }
int picks, picked_cell;
int *pick(void) { picks += 1; return &picked_cell; }
int compound_pointer(void) { picks=0; picked_cell=0; *pick() += 1; return picks; }
unsigned recursive_sum(unsigned n) {
  if(n==0) return 0;
  unsigned previous=recursive_sum(n-1);
  return previous+n;
}
unsigned two_calls(unsigned x) {
  unsigned a=callee(x);
  unsigned b=callee(a+1);
  return a+b;
}

unsigned parameter_diamond(unsigned x, unsigned p) {
  if(p) x+=3; else x=5;
  return x;
}
unsigned parameter_loop(unsigned n) {
  unsigned total=0;
  while(n!=0) { total+=n; n-=1; }
  return total;
}
unsigned parameter_call(unsigned x) { x=callee(x+1); return x+x; }
unsigned parameter_shadow(unsigned x) {
  { unsigned x=7; x+=1; cell=x; }
  return x;
}
unsigned parameter_recursive(unsigned n) {
  if(n==0) return 0;
  n-=1;
  unsigned result=parameter_recursive(n);
  return result+n+1;
}
unsigned parameter_capture(unsigned x) {
  x+=1;
  if(x && 1) x+=3;
  return x;
}
int parameter_pointer(int *p) { p=&picked_cell; *p=19; return *p; }
int parameter_pointer_entry(void) {
  picked_cell=0;
  return parameter_pointer(&picks);
}
