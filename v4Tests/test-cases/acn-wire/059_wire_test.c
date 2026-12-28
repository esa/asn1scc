/* acn-wire/059: see 059.asn1 */
#include <stdio.h>
#include <string.h>
#include "059.h"

static int failed = 0;

/* the constant of the largest encoding; the value in a buffer of that size: exact bits; the same bytes decode to the value */
#define ROW(T, expMax, expBits, expHex, INIT) do { \
    static T v, d; static unsigned char b[T##_REQUIRED_BYTES_FOR_ACN_ENCODING]; BitStream s; int e = 0; long bits, i; char hex[80] = ""; \
    T##_Initialize(&v); INIT; BitStream_Init(&s, b, sizeof b); \
    if (T##_REQUIRED_BITS_FOR_ACN_ENCODING != (expMax)) { failed++; printf("%s FAILED: largest %d\n", #T, (int)T##_REQUIRED_BITS_FOR_ACN_ENCODING); } \
    if (!T##_ACN_Encode(&v, &s, &e, TRUE)) { failed++; printf("%s FAILED: encode %d\n", #T, e); break; } \
    bits = s.currentByte * 8L + s.currentBit; \
    for (i = 0; i < (bits + 7) / 8; i++) sprintf(hex + 2 * i, "%02X", b[i]); \
    if (bits != (expBits) || strcmp(hex, expHex) != 0) { failed++; printf("%s FAILED: %ld bits, %s\n", #T, bits, hex); } \
    BitStream_AttachBuffer(&s, b, sizeof b); \
    if (!T##_ACN_Decode(&d, &s, &e) || !T##_Equal(&v, &d) || s.currentByte * 8L + s.currentBit != (expBits)) { \
        failed++; printf("%s FAILED: decode %d\n", #T, e); } } while (0)

int main(void)
{
    ROW(A1, 16, 16, "0500", (v.v = 5));
    ROW(A2, 16, 16, "0500", (v.v = 5));
    ROW(A3, 32, 32, "05000600", (v.arr[0] = 5, v.arr[1] = 6));
    ROW(A4, 17, 17, "028000", (v.kind = A4_v_PRESENT, v.u.v = 5));
    ROW(A5, 10, 10, "82C0", (v.v.a = 5, v.v.exist.b = 1, v.v.b = 1));
    ROW(A6, 17, 17, "050080", (v.x = 5, v.t = 1));
    ROW(A7, 16, 16, "0500", (v.v = 5));
    ROW(A8, 16, 16, "0500", (v.t = 5));
    ROW(A9, 16, 16, "0005", (v.v.t = 5));
    ROW(B1, 32, 32, "05000000", (v.v = 5));
    ROW(B2, 5, 4, "30", (v.v.a = 3, v.v.exist.b = 0));
    ROW(B3, 8, 8, "07", (v.v = high));
    ROW(B4, 8, 8, "05", (v.v = 5));
    ROW(B5, 23, 19, "030080", (v.w.nCount = 3, v.w.arr[0] = 1, v.w.arr[1] = 0, v.w.arr[2] = 0));
    ROW(B6, 32, 32, "05000000", (v.v = 5));
    ROW(B7, 39, 35, "0300000080", (v.w.nCount = 3, v.w.arr[0] = 1, v.w.arr[1] = 0, v.w.arr[2] = 0));
    ROW(C1, 16, 16, "0300", (v.v = 3));
    ROW(C2, 16, 16, "0300", (v = 3));
    ROW(C3, 16, 16, "0300", (v.v = 3));
    ROW(C4, 16, 16, "0300", (v.v = 3));
    ROW(C5, 8, 8, "03", (v.v = 3));
    ROW(C6, 15, 11, "0380", (v.w.nCount = 3, v.w.arr[0] = 1, v.w.arr[1] = 0, v.w.arr[2] = 0));
    ROW(C7, 5, 4, "30", (v.v.a = 3, v.v.exist.b = 0));
    ROW(C8, 16, 16, "0003", (v.v = 3));
    ROW(C9, 16, 16, "0003", (v.v = 3));
    ROW(D1, 32, 32, "05000000", (v = 5));
    ROW(D2, 32, 32, "05000000", (v.v = 5));
    ROW(D3, 33, 33, "0500000080", (v.x = 5, v.t = 1));
    ROW(D4, 17, 17, "050080", (v.v.x = 5, v.v.t = 1));
    ROW(D5, 18, 18, "828040", (v.v = 5, v.exist.v = 1, v.b = 1));
    ROW(D6, 5, 4, "30", (v.r.a = 3, v.r.exist.b = 0));
    ROW(D7, 64, 64, "0500000006000000", (v.arr[0] = 5, v.arr[1] = 6));
    ROW(D8, 33, 33, "0280000000", (v.kind = D8_v_PRESENT, v.u.v = 5));
    ROW(D9, 16, 16, "0300", (v.v.v = 3));
    ROW(D10, 32, 32, "03000200", (v.v.arr[0] = 3, v.v.arr[1] = 2));
    ROW(D11, 32, 32, "03000200", (v.v.arr[0] = 3, v.v.arr[1] = 2));
    ROW(F1, 16, 16, "0500", (v.c = 5));
    ROW(F2, 16, 16, "0500", (v.c.v = 5));
    ROW(F4, 2417, 33, "0100817F80", (v.c.v.nCount = 2, v.c.v.arr[0] = 1, v.c.v.arr[1] = 2));
    ROW(F5, 4, 4, "B0", (v.b = 1));
    ROW(F6, 64, 24, "02AABB", (v.q.nCount = 2, v.q.arr[0] = 0xAA, v.q.arr[1] = 0xBB));
    ROW(F7, 64, 64, "3F8000003F800000", (v.r1 = 1.0, v.r2 = 1.0));
    ROW(F8, 72, 32, "0280AABB", (v.b = 1, v.q.nCount = 2, v.q.arr[0] = 0xAA, v.q.arr[1] = 0xBB));
    ROW(F9, 8, 8, "06", (v = on));
    ROW(G1, 11, 11, "00A0", (v.p.v.kind = p_v_a_PRESENT, v.p.v.u.a = 5));
    ROW(G2, 19, 17, "000180", (v.s.v.kind = s_v_b_PRESENT, v.s.v.u.b = 1));
    printf("acn-wire/059: %s\n", failed ? "FAILED" : "all rows passed");
    return failed != 0;
}
