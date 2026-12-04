#include <stdio.h>
#include <string.h>
#include "asn1crt_encoding.h"
#define CHECK(c) do { if (!(c)) { fprintf(stderr, "FAIL streaming line %d\n", __LINE__); return 1; } } while (0)

typedef struct { byte data[8]; int offset; } Transfer;
void fetchData(BitStream* bs, void* param) {
    Transfer* t = param;
    if (t->offset >= 8) { bs->count = 0; return; }
    memcpy(bs->buf, t->data + t->offset, 2);
    t->offset += 2;
    bs->count = 2;
}
void pushData(BitStream* bs, void* param) {
    Transfer* t = param;
    if (t->offset <= 6) {
        memcpy(t->data + t->offset, bs->buf, 2);
        t->offset += 2;
    }
}
int main(void) {
    const byte expected[8] = {1,2,3,4,5,6,7,8};
    byte chunk[2], decoded[9] = {0};
    Transfer transfer = {{0},0};
    BitStream bs;
    BitStream_Init2(&bs, chunk, 2, &transfer, NULL);
    CHECK(BitStream_EncodeOctetString_no_length(&bs, expected, 8));
    CHECK(transfer.offset == 8 && !memcmp(transfer.data, expected, 8));
    transfer.offset = 2;
    memcpy(chunk, expected, 2);
    BitStream_AttachBuffer2(&bs, chunk, 2, NULL, &transfer);
    CHECK(BitStream_DecodeOctetString_no_length(&bs, decoded, 8));
    CHECK(!memcmp(decoded, expected, 8));
    CHECK(!BitStream_DecodeOctetString_no_length(&bs, decoded, 1));
    transfer.offset = 2;
    memcpy(chunk, expected, 2);
    BitStream_AttachBuffer2(&bs, chunk, 2, NULL, &transfer);
    bs.currentBit = 3;
    CHECK(BitStream_ReadByteArray(&bs, decoded, 7));
    for (int i = 0; i < 7; i++) CHECK(decoded[i] == (byte)((expected[i] << 3) | (expected[i+1] >> 5)));
    CHECK(!BitStream_ReadByte(&bs, decoded));
    BitStream_AttachBuffer(&bs, chunk, 2);
    CHECK(!BitStream_DecodeOctetString_no_length(&bs, decoded, 3));

    /* Push clears chunk buffer so subsequent AppendNBitZero / partial writes never leak stale bytes */
    {
        byte chunk4[4];
        const byte ff[4] = {0xFF, 0xFF, 0xFF, 0xFF};
        transfer.offset = 0;
        memset(transfer.data, 0xAA, sizeof(transfer.data));
        memset(chunk4, 0xFF, sizeof(chunk4));
        BitStream_Init2(&bs, chunk4, 2, &transfer, NULL);
        CHECK(BitStream_EncodeOctetString_no_length(&bs, ff, 2));
        CHECK(chunk4[0] == 0 && chunk4[1] == 0);
        BitStream_AppendNBitZero(&bs, 16);
        CHECK(!bs.overflow && transfer.offset == 4 && transfer.data[2] == 0 && transfer.data[3] == 0);
    }

    /* Streaming mode with pushDataPrm != NULL and count == 0 or currentByte < 0 must enforce bounds */
    {
        byte one = 0xAA;
        BitStream_Init2(&bs, NULL, 0, &transfer, NULL);
        BitStream_AppendBitOne(&bs);
        CHECK(bs.overflow && bs.currentByte == 0);

        BitStream_Init2(&bs, &one, 0, &transfer, NULL);
        BitStream_AppendBitZero(&bs);
        CHECK(bs.overflow && bs.currentByte == 0);

        BitStream_Init2(&bs, &one, 0, &transfer, NULL);
        BitStream_AppendBit(&bs, 1);
        CHECK(bs.overflow && bs.currentByte == 0);

        BitStream_Init2(&bs, &one, 0, &transfer, NULL);
        BitStream_AppendByte(&bs, 0x55, FALSE);
        CHECK(bs.overflow && bs.currentByte == 0);

        BitStream_Init2(&bs, &one, 0, &transfer, NULL);
        BitStream_AppendPartialByte(&bs, 1, 1, FALSE);
        CHECK(bs.overflow && bs.currentByte == 0);

        BitStream_Init2(&bs, &one, 0, &transfer, NULL);
        BitStream_AppendNBitZero(&bs, 8);
        CHECK(bs.overflow && bs.currentByte == 0);

        BitStream_Init2(&bs, &one, 0, &transfer, NULL);
        BitStream_AppendNBitOne(&bs, 8);
        CHECK(bs.overflow && bs.currentByte == 0);

        BitStream_Init2(&bs, &one, 0, &transfer, NULL);
        CHECK(!BitStream_EncodeOctetString_no_length(&bs, expected, 2) && bs.overflow);

        BitStream_AttachBuffer2(&bs, &one, 0, NULL, &transfer);
        CHECK(!BitStream_DecodeOctetString_no_length(&bs, decoded, 2));

        BitStream_AttachBuffer2(&bs, &one, 1, &transfer, NULL);
        bs.currentByte = -1;
        BitStream_AppendBitOne(&bs);
        CHECK(bs.overflow && bs.currentByte == -1 && one == 0xAA);
    }

    /* No long -> int truncation when count > INT_MAX in BitStream_{En,De}codeOctetString_no_length */
    if (sizeof(long) > sizeof(int)) {
        byte smallBuf[4] = {0};
        const byte src4[4] = {0x11, 0x22, 0x33, 0x44};
        BitStream_AttachBuffer2(&bs, smallBuf, (long)0x7FFFFFFFL + 10L, &transfer, NULL);
        CHECK(BitStream_EncodeOctetString_no_length(&bs, src4, 4));
        CHECK(memcmp(smallBuf, src4, 4) == 0);
        BitStream_AttachBuffer2(&bs, smallBuf, (long)0x7FFFFFFFL + 10L, NULL, &transfer);
        CHECK(BitStream_DecodeOctetString_no_length(&bs, decoded, 4));
        CHECK(memcmp(decoded, src4, 4) == 0);
    }

    puts("PASS streaming");
    return 0;
}
