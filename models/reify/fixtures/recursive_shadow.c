/* Author: Carter Schonwald. Valid: recursive tag bound before its member list. */
struct Node { int outer; };
int recursive_shadow(void) {
  struct Node { struct Node *next; int inner; };
  struct Node *p;
  return p->next->inner;
}
