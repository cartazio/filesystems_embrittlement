/* Author: Carter Schonwald. Marking belongs to the accessed object, not to
   an arbitrary pointer followed on the way to it. No concurrent execution. */
typedef _Atomic(unsigned) atomic_word;
_Atomic unsigned counter;
unsigned indivisible(void) { return counter += 1u; }
unsigned split(void) { unsigned x = counter; return counter = x + 1u; }
unsigned plain_access(unsigned *p) { *p = 7; return *p; }
unsigned volatile_access(volatile unsigned *p) { *p = 7; return *p; }
unsigned atomic_qual(_Atomic unsigned *p) { *p = 7; return *p; }
unsigned atomic_type(_Atomic(unsigned) *p) { *p = 7; return *p; }
unsigned both(volatile atomic_word *p) { *p = 7; return *p; }
unsigned read_atomic_pointer(unsigned * _Atomic *pp) { return **pp; }
