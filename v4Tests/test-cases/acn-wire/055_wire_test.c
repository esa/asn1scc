/* acn-wire/055: see 055.asn1 */
#include <stdio.h>
#include "055.h"

static int failed = 0;

#define ROW(T, name, expBits, expByte, INIT) do { \
    static T v, d; static unsigned char b[T##_REQUIRED_BYTES_FOR_ACN_ENCODING + 1]; BitStream s; int e = 0; long bits; \
    T##_Initialize(&v); INIT; BitStream_Init(&s, b, sizeof b); \
    if (!T##_ACN_Encode(&v, &s, &e, TRUE)) { failed++; printf("%s FAILED: encode %d\n", name, e); break; } \
    bits = s.currentByte * 8 + s.currentBit; \
    if (bits != (expBits) || b[0] != (expByte)) { failed++; printf("%s FAILED: %ld bits, %02X\n", name, bits, b[0]); } \
    BitStream_AttachBuffer(&s, b, sizeof b); \
    if (!T##_ACN_Decode(&d, &s, &e) || !T##_Equal(&v, &d)) { failed++; printf("%s FAILED: decode %d\n", name, e); } } while (0)

/* a code that is no item number */
#define REJECT(T, name, byte) do { \
    static T d; static unsigned char b[2]; BitStream s; int e = 0; b[0] = (byte); BitStream_AttachBuffer(&s, b, sizeof b); \
    if (T##_ACN_Decode(&d, &s, &e) || e != ERR_ACN_DECODE_##name) { failed++; printf("%s %02X FAILED: accepted or code %d\n", #T, b[0], e); } } while (0)

int main(void)
{
    ROW(Ee, "e1", 3, 0x00, v = e1);
    ROW(Ee, "e2", 3, 0xC0, v = e2);
    ROW(Ee, "e3", 3, 0x60, v = e3);
    REJECT(Ee, EE, 0x20);
    REJECT(Ee, EE, 0xA0);
    REJECT(Ee, EE, 0xE0);
    ROW(Dd, "d1", 2, 0x00, v = d1);
    ROW(Dd, "d2", 2, 0x40, v = d2);
    ROW(Dd, "d3", 2, 0x80, v = d3);
    ROW(Dd, "d4", 2, 0xC0, v = d4);
    ROW(Nn, "n1", 3, 0x00, v = n1);
    ROW(Nn, "n2", 3, 0x80, v = n2);
    ROW(Nn, "n3", 3, 0xE0, v = n3);
    ROW(Oo, "o1", 0, 0x00, v = o1);
    ROW(T, "T", 8, 0xCC, (v.e = e2, v.d = d2, v.n = n2, v.o = o1));
    /* 000 10; 110 101 10; 011 1 10 */
    ROW(S, "S e1", 5, 0x10, (v.c.kind = e1_PRESENT, v.z = 2));
    ROW(S, "S e2", 8, 0xD6, (v.c.kind = e2_PRESENT, v.c.u.e2 = 5, v.z = 2));
    ROW(S, "S e3", 6, 0x78, (v.c.kind = e3_PRESENT, v.c.u.e3 = TRUE, v.z = 2));
    printf("acn-wire/055: %s\n", failed ? "FAILED" : "all rows passed");
    return failed != 0;
}
