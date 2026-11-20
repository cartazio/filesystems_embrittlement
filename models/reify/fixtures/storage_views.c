/* Author: Carter Schonwald. Distinct access paths to shared C storage. */
struct First { int a; };
int first_alias(struct First *p, int x)
{
    p->a = x;
    return *(int *)p;
}

struct Packed { unsigned a : 3; };
unsigned bitfield(struct Packed *p, unsigned x)
{
    p->a = x;
    return p->a;
}

struct Crossing { unsigned low : 5, middle : 9, high : 2; };
unsigned crossing(struct Crossing *p, unsigned x)
{
    p->low = 17;
    p->high = 3;
    unsigned stored = (p->middle = x);
    return (stored << 16) | (p->high << 12) | *(unsigned char *)p;
}
struct SignedSlice { signed int field : 4; };
int signed_slice(struct SignedSlice *p, int x)
{
    p->field = x;
    return p->field;
}
struct __attribute__((packed)) Tight { unsigned char prefix; unsigned n; };
unsigned packed_direct(struct Tight *p, unsigned x)
{
    p->n = x;
    return p->n;
}
/* Returning the address as void* does not perform an unaligned word load. */
void *packed_address(struct Tight *p) { return (void *)&p->n; }
unsigned word_at(void *p) { return *(unsigned *)p; }
