/* acn-wire/054: see 054.asn1 */
#include <stdio.h>
#include <string.h>
#include "054.h"

int main(void)
{
    static const unsigned char expected[] = { 0x05, 0x00, 0x06, 0x00, 0x07, 0x08, 0x04, 0xAA, 0xBB };
    static unsigned char buf[S_REQUIRED_BYTES_FOR_ACN_ENCODING];
    static unsigned char bufLen[Len_REQUIRED_BYTES_FOR_ACN_ENCODING];
    static S v, d;
    Len len = 5, dLen = 0;
    BitStream bs;
    int err = 0, failed = 0;

    S_Initialize(&v);
    v.a = 3;
    v.l.arr[0] = 4;
    v.l.arr[1] = 5;
    v.b = 6;
    v.o.nCount = 2;
    v.o.arr[0] = 0xAA;
    v.o.arr[1] = 0xBB;
    BitStream_Init(&bs, buf, sizeof buf);
    if (!S_ACN_Encode(&v, &bs, &err, TRUE) || BitStream_GetLength(&bs) != (int)sizeof expected || memcmp(buf, expected, sizeof expected) != 0) {
        failed++;
        printf("S FAILED: encode %d\n", err);
    }
    BitStream_AttachBuffer(&bs, buf, sizeof expected);
    if (!S_ACN_Decode(&d, &bs, &err) || !S_Equal(&v, &d)) {
        failed++;
        printf("S FAILED: decode %d\n", err);
    }
    /* the type on its own: 4 bits, not mapped */
    BitStream_Init(&bs, bufLen, sizeof bufLen);
    if (!Len_ACN_Encode(&len, &bs, &err, TRUE) || bs.currentBit != 4 || bufLen[0] != 0x50) {
        failed++;
        printf("Len FAILED: encode %d %02X\n", err, bufLen[0]);
    }
    BitStream_AttachBuffer(&bs, bufLen, sizeof bufLen);
    if (!Len_ACN_Decode(&dLen, &bs, &err) || dLen != 5) {
        failed++;
        printf("Len FAILED: decode %d\n", err);
    }
    printf("acn-wire/054: %s\n", failed ? "FAILED" : "all rows passed");
    return failed != 0;
}
