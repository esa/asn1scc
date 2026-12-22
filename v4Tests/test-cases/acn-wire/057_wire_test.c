/* acn-wire/057: see 057.asn1. ROW: encode the value, compare the number of bits and the first 16, decode them back. */
#include <stdio.h>
#include "057.h"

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
    /* a (5 bits) y (3 bits) */
    ROW(C, "C 1", 8, 0x0D00, (v.a = 1, v.y = 5));
    ROW(C, "C 5", 8, 0x2D00, (v.a = 5, v.y = 5));
    ROW(C, "C 31", 8, 0xFD00, (v.a = 31, v.y = 5));
    ROW(C, "C 32", 8, 0x0500, (v.a = 32, v.y = 5));
    /* a: the digits, then F; y */
    ROW(B, "B 5", 11, 0x5FA0, (v.a = 5, v.y = 5));
    ROW(B, "B 31", 15, 0x31FA, (v.a = 31, v.y = 5));
    ROW(B, "B 32", 11, 0x0FA0, (v.a = 32, v.y = 5));
    {   /* the wire value 0 without a digit, as earlier versions wrote it */
        static B d; unsigned char b[2] = {0xFA, 0x00}; BitStream s; int e = 0;
        BitStream_AttachBuffer(&s, b, sizeof b);
        if (!B_ACN_Decode(&d, &s, &e) || d.a != 32 || d.y != 5 || s.currentByte * 8L + s.currentBit != 7) {
            failed++; printf("B without a digit FAILED: decode %d\n", e); }
    }
    ROW(M, "M 31", 8, 0xFD00, (v.a = 31, v.y = 5));
    ROW(M, "M 32", 8, 0x0500, (v.a = 32, v.y = 5));
    /* n (5 bits), n octets of zeros */
    ROW(V, "V 1", 13, 0x0800, v.o.nCount = 1);
    ROW(V, "V 5", 45, 0x2800, v.o.nCount = 5);
    ROW(V, "V 31", 253, 0xF800, v.o.nCount = 31);
    ROW(V, "V 32", 261, 0x0000, v.o.nCount = 32);
    ROW(PV, "PV 1", 13, 0x0800, v.p.o.nCount = 1);
    ROW(PV, "PV 31", 253, 0xF800, v.p.o.nCount = 31);
    ROW(PV, "PV 32", 261, 0x0000, v.p.o.nCount = 32);
    ROW(PF, "PF", 261, 0x0000, (void)0);
    /* b, n, p, y; without p: n = 1, the smallest value of its type */
    ROW(PO, "PO 1", 17, 0x8402, (v.exist.p = 1, v.p.o.nCount = 1, v.y = 5));
    ROW(PO, "PO 32", 265, 0x8000, (v.exist.p = 1, v.p.o.nCount = 32, v.y = 0));
    ROW(PO, "PO absent", 9, 0x0680, (v.exist.p = 0, v.y = 5));
    /* n, the alternative */
    ROW(PC, "PC 32", 8, 0x0700, (v.ch.kind = c32_PRESENT, v.ch.u.c32 = 7));
    ROW(PC, "PC 1", 8, 0x0D00, (v.ch.kind = c1_PRESENT, v.ch.u.c1 = 5));
    printf("acn-wire/057: %s\n", failed ? "FAILED" : "all rows passed");
    return failed != 0;
}
