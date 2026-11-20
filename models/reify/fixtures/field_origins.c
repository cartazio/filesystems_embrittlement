/* Author: Carter Schonwald. Same spelling, distinct member declarations. */
struct Outer {
    unsigned char prefix;
    struct { unsigned a : 3; };
};
unsigned promoted(struct Outer *p) { return p->a; }
unsigned same_outer(struct Outer *p) {
    struct Outer { unsigned a; };
    return p->a;
}
struct __attribute__((packed)) Tight { char c; unsigned n; };
unsigned unaligned_member(struct Tight *p) { return p->n; }
struct Scale { char c; long n; };
long scaled(struct Scale *p) { return p->n; }
unsigned shadowed(void *object) {
    struct Outer { unsigned a; };
    struct Outer *p = object;
    return p->a;
}
