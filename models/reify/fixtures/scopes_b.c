/* Author: Carter Schonwald. A second file with a different private helper. */
extern int shared;
static int helper(void) { return 13; }
int from_b(void) { int a = helper(); return a + shared; }
