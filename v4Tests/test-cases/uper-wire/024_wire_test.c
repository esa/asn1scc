/* uper-wire/024: see 024.asn1. The size of the field shows the upper limit of the range, the validator accepts the last value and rejects the next one */
#include <stdio.h>
#include "024.h"
#include "024b.h"
static int failed = 0;
#define IS(what, value, expected) do { if ((value) != (expected)) { failed++; printf("%s FAILED: %d for %d\n", what, (int)(value), (int)(expected)); } } while (0)
#define LIMIT(T, bits, last) do { T v; int e = 0; IS(#T " bits", T##_REQUIRED_BITS_FOR_ENCODING, bits); \
    v.a = last; IS(#T " last", T##_IsConstraintValid(&v, &e), 1); v.a = last + 1; IS(#T " last + 1", T##_IsConstraintValid(&v, &e), 0); } while (0)
#define DEFLT(T, field, expected) do { T v; int e = 0; static unsigned char z[T##_REQUIRED_BYTES_FOR_ENCODING + 1]; BitStream zs; \
    BitStream_AttachBuffer(&zs, z, sizeof z); IS(#T " decoded", T##_Decode(&v, &zs, &e), 1); IS(#T "." #field, v.field, expected); } while (0)
int main(void) {
    static unsigned char b[8]; BitStream s; int e = 0; Xd d;
    LIMIT(Xr, 4, 10);
    LIMIT(Xo, 1, 1);
    LIMIT(Xi, 3, 7);
    LIMIT(Xc, 4, 10);
    LIMIT(Xs, 4, 14);
    LIMIT(Xb, 4, 10);
    LIMIT(Xl, 4, 10);
    LIMIT(Xz, 4, 10);
    LIMIT(Yp, 3, 7);
    LIMIT(Yn, 4, 10);
    LIMIT(Yi, 4, 10);
    LIMIT(Ys, 4, 14);
    LIMIT(Yw, 4, 10);
    LIMIT(Yg, 3, 7);
    LIMIT(Yo, 3, 7);
    LIMIT(Yt, 4, 10);
    LIMIT(Yu, 3, 7);
    LIMIT(Xy, 4, 12);
    LIMIT(Xn, 4, 13);
    DEFLT(Zr, a.x, 10);
    DEFLT(Zn, a.x, 7);
    DEFLT(Ze, a.r.x, 10);
    DEFLT(Ze, a.l.arr[0].u.i, 10);
    DEFLT(Zo, a.arr[1], 10);
    DEFLT(Zi, a.arr[1], 7);
    DEFLT(Xk, a.arr[1], 0x20);
    IS("v", v, 10);
    IS("xx", xx, 12);
    BitStream_AttachBuffer(&s, b, 1);
    IS("Xd decoded", Xd_Decode(&d, &s, &e), 1);
    IS("Xd.a", d.a, 10);
    printf("uper-wire/024: %s\n", failed ? "FAILED" : "passed");
    return failed != 0;
}
