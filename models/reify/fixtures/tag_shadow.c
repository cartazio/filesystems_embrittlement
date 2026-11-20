/* Author: Carter Schonwald. An inner tag cannot retarget an outer pointer. */
struct Node { int outer; };
int tag_shadow(struct Node *p)
{
    struct Node { unsigned char inner; };
    return p->outer;
}
