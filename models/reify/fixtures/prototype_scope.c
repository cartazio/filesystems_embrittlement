/* Author: Carter Schonwald. Invalid: prototype-scope tag differs from later file tag. */
void f(struct Proto *);
struct Proto { int x; };
void f(struct Proto *);
