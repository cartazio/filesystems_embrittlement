/* Author: Carter Schonwald. Type preservation; not a layout assertion. */
struct node { int x; struct node *next; };
union payload { unsigned bits; struct node *node; };
enum status { OK = 0, BAD = -5 };
struct reply {
    enum status tag;
    union payload value;
    volatile unsigned flags;
    unsigned mode : 3;
    unsigned char bytes[8];
};
typedef unsigned int error_word;
error_word word;
