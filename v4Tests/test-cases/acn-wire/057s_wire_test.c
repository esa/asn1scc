/* acn-wire/057s: see 057s.asn1. ROW: encode the value, compare the number of bits and the first 16, decode them back. */
#include <stdio.h>
#include "057s.h"

static int failed = 0;

#define ROW(T, name, expBits, expHead, INIT) do { \
    static T v, d; static unsigned char b[T##_REQUIRED_BYTES_FOR_ACN_ENCODING + 2]; BitStream s; int e = 0; long bits; unsigned head; \
    T##_Initialize(&v); INIT; BitStream_Init(&s, b, sizeof b); \
    if (!T##_ACN_Encode(&v, &s, &e, TRUE)) { failed++; printf("%s FAILED: encode %d\n", name, e); break; } \
    bits = s.currentByte * 8L + s.currentBit; head = (unsigned)b[0] << 8 | b[1]; \
    if (bits != (expBits) || head != (expHead)) { failed++; printf("%s FAILED: %ld bits, %04X\n", name, bits, head); } \
    BitStream_AttachBuffer(&s, b, sizeof b); \
    if (!T##_ACN_Decode(&d, &s, &e) || !T##_Equal(&v, &d)) { failed++; printf("%s FAILED: decode %d\n", name, e); } \
    if (s.currentByte * 8L + s.currentBit != (expBits)) { failed++; printf("%s FAILED: decoded bits\n", name); } } while (0)

int main(void)
{
    ROW(C, "C -1", 16, 0xFF07, (v.a = -1, v.y = 7));
    ROW(C, "C 5", 16, 0x0507, (v.a = 5, v.y = 7));
    ROW(C, "C 32", 16, 0x0007, (v.a = 32, v.y = 7));
    ROW(V, "V 1", 16, 0x0100, v.o.nCount = 1);
    ROW(V, "V 32", 264, 0x0000, v.o.nCount = 32);
    ROW(PV, "PV 31", 256, 0x1F00, v.p.o.nCount = 31);
    ROW(PV, "PV 32", 264, 0x0000, v.p.o.nCount = 32);
    printf("acn-wire/057s: %s\n", failed ? "FAILED" : "all rows passed");
    return failed != 0;
}
