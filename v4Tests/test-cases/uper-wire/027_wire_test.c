/* uper-wire/027: see 027.asn1. The bytes show the ranges, a message without the DEFAULT component shows its value */
#include <stdio.h>
#include <string.h>
#include "027.h"
#include "027b.h"
static int failed = 0;
#define IS(what, value, expected) do { if ((value) != (expected)) { failed++; printf("%s FAILED: %d for %d\n", what, (int)(value), (int)(expected)); } } while (0)
#define ENC(T, v, ...) do { static const unsigned char want[] = { __VA_ARGS__ }; static unsigned char buf[T##_REQUIRED_BYTES_FOR_ENCODING + 1]; \
    BitStream s; int e = 0; T back; BitStream_Init(&s, buf, sizeof buf); IS(#T " encoded", T##_Encode(&(v), &s, &e, TRUE), 1); \
    IS(#T " length", BitStream_GetLength(&s), (int)sizeof want); IS(#T " bytes", memcmp(buf, want, sizeof want), 0); \
    BitStream_AttachBuffer(&s, buf, sizeof want); IS(#T " decoded", T##_Decode(&back, &s, &e), 1); IS(#T " equal", T##_Equal(&(v), &back), 1); } while (0)
#define ABSENT(T, v) do { static unsigned char buf[T##_REQUIRED_BYTES_FOR_ENCODING] = { 0x40 }; BitStream s; int e = 0; \
    BitStream_AttachBuffer(&s, buf, sizeof buf); IS(#T " decoded", T##_Decode(&(v), &s, &e), 1); IS(#T ".x", (v).x, 1); } while (0)
int main(void) {
    static Ra a; static Rb b; static Rc c; De de; Df df; Dg dg; Dk dk; Dn dn; Di di; Dp dq; Dc dc; Ds ds; int e = 0;
    a.a = 9; a.b.nCount = 2; a.b.arr[0] = 1; a.b.arr[1] = 2;
    ENC(Ra, a, 0x92, 0x01, 0x02);                       /* 1001 0010 */
    b.r.a = 9; b.r.b.nCount = 2; b.r.b.arr[0] = 1; b.r.b.arr[1] = 2;
    ENC(Rb, b, 0x92, 0x01, 0x02);
    c.r.a = 5; c.r.b.nCount = 1; c.r.b.arr[0] = 0xFF;
    ENC(Rc, c, 0xA7, 0xFC);                             /* 101 001 11111111 */
    a.a = 10; IS("Ra 10", Ra_IsConstraintValid(&a, &e), 1); a.a = 11; IS("Ra 11", Ra_IsConstraintValid(&a, &e), 0);
    c.r.a = 7; IS("Rc 7", Rc_IsConstraintValid(&c, &e), 1); c.r.a = 8; IS("Rc 8", Rc_IsConstraintValid(&c, &e), 0);
    ABSENT(De, de); IS("De.d", de.d, aa);
    ABSENT(Df, df); IS("Df.d", df.d.arr[0], 0x40);
    ABSENT(Dg, dg); IS("Dg.d", dg.d.arr[0], 0x20);
    ABSENT(Dk, dk); IS("Dk.d", dk.d.arr[0], 0x40);
    ABSENT(Dn, dn); IS("Dn.d.f", dn.d.f.arr[0], 0x20); IS("Dn.d.c", dn.d.c.u.k.arr[0], 0x20); IS("Dn.d.l", dn.d.l.arr[0].arr[0], 0x20);
    ABSENT(Di, di); IS("Di.d.f", di.d.f.arr[0], 0x01); IS("Di.d.f 2", di.d.f.arr[1], 0);
    ABSENT(Dp, dq); IS("Dp.d", dq.d.arr[0], 0x0A);
    ABSENT(Dc, dc); IS("Dc.d.x", dc.d.x, 10); IS("Dc.d.y", dc.d.y, 7);
    ABSENT(Ds, ds); IS("Ds.d", strcmp(ds.d, "abcd"), 0);
    IS("Rd bits", Rd_REQUIRED_BITS_FOR_ENCODING, 3 + 3 + 48);
    IS("Rp bits", Rp_REQUIRED_BITS_FOR_ENCODING, 3 + 2);
    printf("uper-wire/027: %s\n", failed ? "FAILED" : "passed");
    return failed != 0;
}
