/* Checks of 022_values.asn1 (run by v4Tests/scripts/runWireTests.sh with warnings as errors and with plain `gcc -w`: a constant with
   the wrong layout is only a warning there; Issues 524, 528): the constants encode to the bytes worked out by hand from X.691, and
   decode to themselves. */
#include <stdio.h>
#include <string.h>
#include "022_values.h"

static int failed = 0;
#define ROW(T, val, ref, nBits, ...)                                                                          \
    do {                                                                                                      \
        static const unsigned char exp[] = {__VA_ARGS__};                                                     \
        static unsigned char b[T##_REQUIRED_BYTES_FOR_ENCODING];                                              \
        static T d;                                                                                           \
        BitStream s;                                                                                          \
        int e = 0;                                                                                            \
        BitStream_Init(&s, b, (long)sizeof b);                                                                \
        flag ok = T##_Encode(ref val, &s, &e, TRUE) && s.currentByte * 8L + s.currentBit == (nBits)           \
            && memcmp(b, exp, sizeof exp) == 0;                                                               \
        if (!ok) { failed++; printf(#val " FAILED: encoding, error %d\n", e); }                               \
        BitStream_AttachBuffer(&s, b, (long)sizeof b);                                                        \
        ok = T##_Decode(ref d, &s, &e) && T##_Equal(ref val, ref d);                                          \
        if (!ok) { failed++; printf(#val " FAILED: decoding, error %d\n", e); }                               \
    } while (0)

int main(void)
{
    /* 010 (d2) | a1 001010, a2 00 011, a3 100101, a4 110111, a5 001011 | o1 0203, o2 01 0A0B, o3 C1C2, o4 010203 |
       b1 101010101, b2 0011 0110, b3 A5F0, b4 11 A5F | s1 01 "AB", s2 "XYZ", s3 0 "Q", n1 01 0010 0011 |
       m1 01 001010 011100, m2 101110, c1 0 001010, c2 1 0A0B0C, d2 0304, k 1 */
    ROW(Every, all_v, &, 277, 0x45, 0x0E, 0x5D, 0xCB, 0x02, 0x03, 0x42, 0x82, 0xF0, 0x70, 0x80, 0x40, 0x80, 0xEA, 0xA6, 0xD4, 0xBE, 0x1D,
        0x2F, 0xB0, 0x61, 0x58, 0xB3, 0x69, 0x45, 0x23, 0x4A, 0x72, 0xE1, 0x50, 0xA0, 0xB0, 0xC0, 0x30, 0x48);
    /* 4 in 3 bits, "ABCDE" */
    ROW(Sta, str_v, , 38, 0x90, 0x61, 0x43, 0x89, 0x14);
    ROW(Osb, oct_v, &, 16, 0x07, 0x08);
    printf("uper-wire/022_values: %s\n", failed ? "FAILED" : "passed");
    return failed != 0;
}
