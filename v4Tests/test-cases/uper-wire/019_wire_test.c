/* uper-wire/019: see 019.asn1 */
#include <stdio.h>
#include <string.h>
#include "019.h"
#include "019b.h"
static int failed = 0;
#define FAIL(...) do { failed++; printf(__VA_ARGS__); } while (0)
#define ROW(T, expBits, expByte, INIT) do { T v; BitStream s; int e = 0; static unsigned char b[64]; T##_Initialize(&v); INIT; \
    BitStream_Init(&s, b, 32); \
    if (!T##_Encode(&v, &s, &e, TRUE) || s.currentByte * 8 + s.currentBit != (expBits) || b[0] != (expByte)) \
        FAIL("%s FAILED: err %d, bits %ld, byte %02X\n", #T, e, (long)(s.currentByte * 8 + s.currentBit), b[0]); } while (0)
#define REJECT(T, INIT) do { T v; int e = 0; T##_Initialize(&v); INIT; if (T##_IsConstraintValid(&v, &e)) FAIL("%s FAILED: accepted\n", #T); } while (0)
#define CHECK(c) do { if (!(c)) FAIL("FAILED: %s\n", #c); } while (0)
/* the DEFAULT: the initial value and the value of a message without the component */
#define ABSENT(T, c) do { T v; BitStream s; int e = 0; static unsigned char b[4]; T##_Initialize(&v); CHECK(c); memset(&v, 0xA5, sizeof v); \
    BitStream_AttachBuffer(&s, b, 1); if (!T##_Decode(&v, &s, &e)) FAIL("%s FAILED: decode %d\n", #T, e); CHECK(c); } while (0)
int main(void) {
    ROW(Xb, 5, 0xE8, (v.a = 3, v.b = 5));
    REJECT(Xb, (v.a = 4, v.b = 5));
    ROW(Xc, 9, 0xC3, (v.i.a = 6, v.i.b.nCount = 0, v.c = 6));
    ROW(Xc, 57, 0xD8, (v.i.a = 6, v.i.b.nCount = 6, v.c = 6));
    REJECT(Xc, (v.i.a = 7, v.c = 6));
    ROW(Xe, 1, 0x80, v.e = six);
    ROW(Xe, 1, 0x00, v.e = five);
    ROW(Xf, 10, 0x9E, (v.l.nCount = 4, v.l.arr[0] = v.l.arr[1] = v.l.arr[2] = v.l.arr[3] = 1, v.c = 1));
    REJECT(Xf, (v.l.nCount = 5, v.c = 1));
    ABSENT(Xg, v.b.arr[0] == 0x02);
    ABSENT(Xo, v.o.nCount == 2 && v.o.values[0] == 1 && v.o.values[1] == 7);
    ROW(Xi, 3, 0xE0, v.p.a = 7);
    ROW(Xk, 2, 0xC0, v.i.p = 3);
    REJECT(Xk, v.i.p = 4);
    ROW(Xt, 5, 0xD8, (v.a = 6, v.b.t = TRUE, v.b.i.p = TRUE));

    ROW(Ya, 9, 0xDB, (v.i.a = 6, v.j.p = 6, v.l.p.p = 6));
    REJECT(Ya, (v.i.a = 6, v.j.p = 7, v.l.p.p = 6));
    REJECT(Ya, (v.i.a = 6, v.j.p = 6, v.l.p.p = 7));
    ROW(Yb, 4, 0xD0, (v.i.p.x = 6, v.e = i6));
    ROW(Yc, 4, 0xE0, (v.e = q, v.z = 6));
    ROW(Yd, 3, 0xA0, v.p.x.a = 5);
    { Ye v; Ye_Initialize(&v); CHECK(v.i.a == 6); }
    ROW(Yf, 3, 0xA0, v.a = 5);
    REJECT(Yf, v.a = 6);
    ROW(Yg, 2, 0xC0, v.p = 3);

    ROW(Ga, 2, 0xC0, v.a = 3);
    REJECT(Ga, v.a = 4);
    ABSENT(Gb, v.x == 3);
    ROW(Gc, 2, 0xC0, v.a = 3);
    ABSENT(Gd, v.r == 2);
    ROW(Ge, 3, 0xE0, (v.i.w = 3, v.u = TRUE));
    ROW(Rec, 2, 0xC0, v = 3);
    REJECT(Rec, v = 4);
    printf("uper-wire/019: %s\n", failed ? "FAILED" : "passed");
    return failed != 0;
}
