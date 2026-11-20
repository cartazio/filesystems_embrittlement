/* Author: Carter Schonwald. Host C observations, not kernel execution. */
#include <stdio.h>
#include <string.h>
#include "fixtures/storage_views.c"
#include "fixtures/tag_shadow.c"
#include "fixtures/tag_shadow_same.c"

int main(void)
{
    char name[32];
    unsigned x;
    while (scanf("%31s %u", name, &x) == 2) {
        if (strcmp(name, "first_alias") == 0) {
            struct First p = {0};
            printf("%u\n", (unsigned)first_alias(&p, (int)x));
        } else if (strcmp(name, "bitfield") == 0) {
            struct Packed p = {0};
            printf("%u\n", bitfield(&p, x));
        } else if (strcmp(name, "crossing") == 0) {
            struct Crossing p = {0};
            printf("%u\n", crossing(&p, x));
        } else if (strcmp(name, "signed_slice") == 0) {
            struct SignedSlice p = {0};
            printf("%u\n", (unsigned)signed_slice(&p, (int)x));
        } else if (strcmp(name, "packed_direct") == 0) {
            struct Tight p = {0};
            printf("%u\n", packed_direct(&p, x));
        } else if (strcmp(name, "tag_shadow") == 0) {
            struct Node p = {(int)x};
            printf("%u\n", (unsigned)tag_shadow(&p));
        } else if (strcmp(name, "tag_shadow_same") == 0) {
            struct Slot p = {0};
            printf("%u\n", (unsigned)tag_shadow_same(&p, (int)x));
        } else {
            return 2;
        }
    }
    return 0;
}
