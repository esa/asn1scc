/* Checks of 023.asn1 (run by v4Tests/scripts/runWireTests.sh; Issues 539, 540): the bytes are worked out by hand from X.691. */
#include <stdio.h>
#include <string.h>
#include "023.h"

static int failed = 0;
#define ROW(T, val, nBits, ...)                                                                               \
    do {                                                                                                      \
        static const unsigned char exp[] = {__VA_ARGS__};                                                     \
        static unsigned char b[T##_REQUIRED_BYTES_FOR_ENCODING];                                              \
        static T d;                                                                                           \
        BitStream s;                                                                                          \
        int e = 0;                                                                                            \
        memset(b, 0, sizeof b);                                                                               \
        BitStream_Init(&s, b, (long)sizeof b);                                                                \
        flag ok = T##_Encode(&val, &s, &e, TRUE) && s.currentByte * 8L + s.currentBit == (nBits)              \
            && memcmp(b, exp, sizeof exp) == 0;                                                               \
        if (!ok) { failed++; printf(#val " FAILED: encoding, error %d\n", e); }                               \
        BitStream_AttachBuffer(&s, b, (long)sizeof b);                                                        \
        ok = T##_Decode(&d, &s, &e) && T##_Equal(&val, &d);                                                   \
        if (!ok) { failed++; printf(#val " FAILED: decoding, error %d\n", e); }                               \
    } while (0)
#define VALID(T, n, result)                                                                                   \
    do {                                                                                                      \
        static const T v = {.nCount = (n), .arr = {0xA5, 0xF0}};                                              \
        int e = 0;                                                                                            \
        if (T##_IsConstraintValid(&v, &e) != (result)) { failed++; printf(#T " FAILED: size " #n "\n"); }     \
    } while (0)

int main(void)
{
    ROW(Bits, odd, 17, 0x5D, 0x2F, 0x80);       /* 12 - 1 in 5 bits, A5F */
    ROW(Bits, split, 17, 0x5D, 0x2F, 0x80);
    ROW(Bits, one, 9, 0x1C, 0x00);              /* 4 - 1, 8 */
    ROW(Bits, even, 13, 0x3D, 0x28);            /* 8 - 1, A5 */
    ROW(Fix, fixed, 12, 0xA5, 0xF0);
    ROW(Octs, octets, 21, 0x0D, 0x2F, 0x80);    /* 2 - 1 in 5 bits, A5 F0 */
    ROW(Octs, octBin, 21, 0x0D, 0x2F, 0x80);    /* 13 bits, 3 zero bits */
    ROW(Named, nBits, 8, 0x81);
    VALID(Set, 12, TRUE);
    VALID(Set, 16, FALSE);
    VALID(OSet, 2, TRUE);
    Dflt d;
    Dflt_Initialize(&d);
    if (d.b.nCount != 12 || d.b.arr[0] != 0xA5 || d.b.arr[1] != 0xF0) { failed++; printf("Dflt FAILED: %d bits\n", d.b.nCount); }
    ROW(Nested, deep, 4, 0x10);                 /* 0 0 0, TRUE */
    printf("uper-wire/023: %s\n", failed ? "FAILED" : "passed");
    return failed != 0;
}
