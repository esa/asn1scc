/* acn-wire/058: see 058.asn1 */
#include <stdio.h>
#include <string.h>
#include "058.h"

static int failed = 0;

/* encode the value: exact bits; the same bytes decode to the value */
#define ROW(T, expBits, expHex, INIT) do { \
    static T v; static unsigned char b[T##_REQUIRED_BYTES_FOR_ACN_ENCODING]; BitStream s; int e = 0; long bits, i; char hex[80] = ""; \
    T##_Initialize(&v); INIT; BitStream_Init(&s, b, sizeof b); \
    if (!T##_ACN_Encode(&v, &s, &e, TRUE)) { failed++; printf("%s %s FAILED: encode %d\n", #T, expHex, e); break; } \
    bits = s.currentByte * 8L + s.currentBit; \
    for (i = 0; i < (bits + 7) / 8; i++) sprintf(hex + 2 * i, "%02X", b[i]); \
    if (bits != (expBits) || strcmp(hex, expHex) != 0) { failed++; printf("%s %s FAILED: %ld bits, %s\n", #T, expHex, bits, hex); } \
    DEC(T, expBits, expHex, INIT); } while (0)

/* decode the bytes: the value and the final position */
#define DEC(T, expBits, hexBytes, INIT) do { \
    static T v, d; static unsigned char b[T##_REQUIRED_BYTES_FOR_ACN_ENCODING]; BitStream s; int e = 0; size_t i; unsigned x; \
    T##_Initialize(&v); INIT; memset(b, 0, sizeof b); \
    for (i = 0; hexBytes[2 * i] != 0; i++) { sscanf(&hexBytes[2 * i], "%2x", &x); b[i] = (unsigned char)x; } \
    BitStream_AttachBuffer(&s, b, sizeof b); \
    if (!T##_ACN_Decode(&d, &s, &e) || !T##_Equal(&v, &d) || s.currentByte * 8L + s.currentBit != (expBits)) { \
        failed++; printf("%s %s FAILED: decode %d\n", #T, hexBytes, e); } } while (0)

int main(void)
{
    ROW(TN, 16, "0FAB", (v.a = 0, v.z = 0xAB));
    ROW(TN, 16, "1FAB", (v.a = 1, v.z = 0xAB));
    ROW(TN, 16, "9FAB", (v.a = 9, v.z = 0xAB));
    ROW(TN, 20, "10FAB0", (v.a = 10, v.z = 0xAB));
    ROW(TZ, 16, "0FAB", (v.a = 0, v.z = 0xAB));
    ROW(TE, 16, "0FAB", (v.a = zero, v.z = 0xAB));
    ROW(TE, 16, "1FAB", (v.a = one, v.z = 0xAB));
    ROW(TE, 20, "10FAB0", (v.a = ten, v.z = 0xAB));
    ROW(TO, 16, "0FAB", (v.o.nCount = 0, v.z = 0xAB));
    ROW(TO, 24, "1F00AB", (v.o.nCount = 1, v.z = 0xAB));
    ROW(TU, 24, "3000AB", (v.a = 0, v.z = 0xAB));
    ROW(TS, 32, "2B3000AB", (v.a = 0, v.z = 0xAB));
    /* the value 0 without a digit, as earlier versions wrote it */
    DEC(TN, 12, "FAB0", (v.a = 0, v.z = 0xAB));
    DEC(TZ, 12, "FAB0", (v.a = 0, v.z = 0xAB));
    DEC(TE, 12, "FAB0", (v.a = zero, v.z = 0xAB));
    DEC(TO, 12, "FAB0", (v.o.nCount = 0, v.z = 0xAB));
    printf("acn-wire/058: %s\n", failed ? "FAILED" : "all rows passed");
    return failed != 0;
}
