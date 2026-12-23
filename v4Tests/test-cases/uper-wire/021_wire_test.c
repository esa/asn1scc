/* uper-wire/021: see 021.asn1. The length (octets or bits), then the contents, as in Ref */
#include <stdio.h>
#include <string.h>
#include "021.h"
static int failed = 0;
#define ROW(T, expBits, b0, b1, INIT) do { \
    static T v, d; static unsigned char b[T##_REQUIRED_BYTES_FOR_ENCODING]; BitStream s; int e = 0; long bits; \
    T##_Initialize(&v); INIT; BitStream_Init(&s, b, sizeof b); \
    if (!T##_Encode(&v, &s, &e, TRUE)) { failed++; printf("%s FAILED: encode %d\n", #T, e); break; } \
    bits = s.currentByte * 8L + s.currentBit; \
    if (bits != (expBits) || T##_REQUIRED_BITS_FOR_ENCODING != (expBits) || b[0] != (b0) || b[1] != (b1)) { \
        failed++; printf("%s FAILED: %ld bits, %02X%02X\n", #T, bits, b[0], b[1]); } \
    BitStream_AttachBuffer(&s, b, sizeof b); \
    if (!T##_Decode(&d, &s, &e) || !T##_Equal(&v, &d)) { failed++; printf("%s FAILED: decode %d\n", #T, e); } } while (0)
int main(void) {
    ROW(Ref, 16, 0x01, 0xA0, v.c = 5);
    ROW(X1, 16, 0x01, 0xA0, v.c = 5);
    ROW(X2, 16, 0x08, 0xA0, v.c = 5);
    ROW(X3, 16, 0x01, 0xA0, v = 5);
    ROW(X4, 16, 0x01, 0x60, v.c = 3);
    ROW(X5, 16, 0x01, 0xA0, v.d.c = 5);
    ROW(X6, 16, 0x01, 0xA0, v.v.c = 5);
    printf("uper-wire/021: %s\n", failed ? "FAILED" : "passed");
    return failed != 0;
}
