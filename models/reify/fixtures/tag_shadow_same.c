/* Author: Carter Schonwald. Same field spelling must not hide a type error. */
struct Slot { int a; };
int tag_shadow_same(struct Slot *p, int x)
{
    struct Slot { unsigned char a; };
    p->a = x;
    return p->a;
}
