/* Author: Carter Schonwald. Sequential observer projection, not kernel ABI.
 * ilog2(MAX_ERRNO)=11 is the constant specialization of the kernel macro.
 * This extra preprocessing removes a compiler builtin, not a C name use.
 */
#include "errseq_boundary.h"
#undef ilog2
#define ilog2(x) 11
