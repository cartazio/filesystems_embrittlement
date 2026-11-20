/* Author: Carter Schonwald. Must reject until overlapping storage is modeled. */
union Cell { unsigned a; unsigned b; };
unsigned union_read(union Cell *p) { p->a = 7; return p->b; }
