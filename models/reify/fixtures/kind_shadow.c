/* Author: Carter Schonwald. Valid: different tag kind in an inner scope. */
struct Node { int outer; };
int kind_shadow(struct Node *p) {
  union Node { int inner; };
  return p->outer;
}
