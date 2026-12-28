/* uper-wire/020: see 020.asn1. A decoded message without the component gives the DEFAULT */
#include <stdio.h>
#include "020.h"
#include "020b.h"
static int failed = 0;
#define DEFAULT_IS(T, item) do { T v; BitStream s; int e = 0; static unsigned char b[8]; b[0] = 0; T##_Initialize(&v); \
    if (v.c != (item)) { failed++; printf("%s FAILED: initial value %d\n", #T, (int)v.c); } \
    BitStream_AttachBuffer(&s, b, 1); \
    if (!T##_Decode(&v, &s, &e) || v.c != (item)) { failed++; printf("%s FAILED: decoded %d, err %d\n", #T, (int)v.c, e); } } while (0)
int main(void) {
    Xr r; int e = 0;
    DEFAULT_IS(Xm, Color_blue);
    DEFAULT_IS(Xk, green);
    DEFAULT_IS(Xi, Color_blue);
    DEFAULT_IS(Xp, green);
    if (w != green) { failed++; printf("w FAILED\n"); }
    r.c = green;
    if (!Xr_IsConstraintValid(&r, &e)) { failed++; printf("Xr FAILED: green\n"); }
    r.c = Color_blue;
    if (!Xr_IsConstraintValid(&r, &e)) { failed++; printf("Xr FAILED: blue\n"); }
    r.c = red;
    if (Xr_IsConstraintValid(&r, &e)) { failed++; printf("Xr FAILED: red accepted\n"); }
    printf("uper-wire/020: %s\n", failed ? "FAILED" : "passed");
    return failed != 0;
}
