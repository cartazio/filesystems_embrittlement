/* Author: Carter Schonwald. C binding regressions. */
int shared = 7;
static int helper(void) { return 11; }
int from_a(void) { int a = helper(); return a + shared; }
int after_block(void) {
    { int shared = 9; (void)shared; }
    return shared;
}
int shadow_parameter(int x) {
    { int x = 9; (void)x; }
    return x;
}
