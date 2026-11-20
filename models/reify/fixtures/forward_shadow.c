/* Author: Carter Schonwald. Invalid: inner forward declaration hides outer definition. */
struct Node { int outer; };
int forward_shadow(void) {
  struct Node;
  struct Node *p;
  return p->outer;
}
