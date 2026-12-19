/* Checks of 042.asn1 / 042.acn (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2, with ASan / UBSan;
   Issue 435). The field k holds the position of the selected item: e1 = 0, e2 = 1. Rows: every value of e1 / e2,
   encoded from start bits 0 and 3 into a buffer of exactly (start + REQUIRED_BITS + 7) / 8 octets: TRUE, error code 0,
   end bit and bytes pinned, nothing after the end; decoded from the written octets (TRUE, Equal, end bit). Rejection
   rows: every k = 2 .. 255 followed by valid bits must fail with ERR_INVALID_ENUM_VALUE, the stream after k. The Ada
   twin 042_wire_test.adb checks the same rows. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "042.h"

static const char* cur_name = "";
static int cur_off = -1;

#define CHECK(c)                                                                          \
    do {                                                                                  \
        if (!(c)) {                                                                       \
            fprintf(stderr, "%s:%d: %s from bit %d: check failed: %s\n", __FILE__,        \
                    __LINE__, cur_name, cur_off, #c);                                     \
            abort();                                                                      \
        }                                                                                 \
    } while (0)

/* nBits bits of in, moved to start at bit off of out */
static void shifted(const byte* in, int nBits, int off, byte* out, int nOut)
{
    memset(out, 0, (size_t)nOut);
    for (int i = 0; i < nBits; i++) {
        if (in[i / 8] & (0x80 >> (i % 8))) {
            const int j = i + off;
            out[j / 8] |= (byte)(0x80 >> (j % 8));
        }
    }
}

static int bit_pos(const BitStream* s) { return (int)(s->currentByte * 8 + s->currentBit); }

static void row(const char* name, const T* v, const byte* bytes, int nBits)
{
    static const int offs[2] = {0, 3};
    cur_name = name;
    for (int r = 0; r < 2; r++) {
        const int off = offs[r];
        const int size = (off + T_REQUIRED_BITS_FOR_ACN_ENCODING + 7) / 8;
        const int end = off + nBits;
        const int used = (end + 7) / 8;
        byte exp[8];
        byte* buf = calloc((size_t)size, 1);
        BitStream s;
        int e = 77;
        T dec;
        cur_off = off;
        CHECK(buf != NULL);
        shifted(bytes, nBits, off, exp, (int)sizeof exp);
        BitStream_Init(&s, buf, size);
        s.currentByte = 0;
        s.currentBit = off;
        CHECK(T_ACN_Encode(v, &s, &e, TRUE));
        CHECK(e == 0);
        CHECK(bit_pos(&s) == end);
        CHECK(memcmp(buf, exp, (size_t)used) == 0);
        for (int i = used; i < size; i++) CHECK(buf[i] == 0);
        T_Initialize(&dec);
        BitStream_AttachBuffer(&s, buf, used);
        s.currentBit = off;
        e = 77;
        CHECK(T_ACN_Decode(&dec, &s, &e));
        CHECK(e == 0);
        CHECK(T_Equal(&dec, v));
        CHECK(bit_pos(&s) == end);
        free(buf);
    }
}

/* k followed by 3 bits b (a valid value of either alternative) */
static void reject(int k, int b)
{
    static const int offs[2] = {0, 3};
    static char name[32];
    snprintf(name, sizeof name, "k=%d b=%d", k, b);
    cur_name = name;
    for (int r = 0; r < 2; r++) {
        const int off = offs[r];
        const int size = (off + T_REQUIRED_BITS_FOR_ACN_ENCODING + 7) / 8;
        const byte in[2] = {(byte)k, (byte)(b << 5)};
        byte* buf = calloc((size_t)size, 1);
        BitStream s;
        int e = 77;
        T dec;
        cur_off = off;
        CHECK(buf != NULL);
        shifted(in, 11, off, buf, size);
        T_Initialize(&dec);
        BitStream_AttachBuffer(&s, buf, size);
        s.currentBit = off;
        CHECK(!T_ACN_Decode(&dec, &s, &e));
        CHECK(e == ERR_INVALID_ENUM_VALUE);
        CHECK(bit_pos(&s) == off + 8);
        free(buf);
    }
}

int main(void)
{
    T v;
    for (int x = 0; x <= 3; x++) {
        const byte b[2] = {0x00, (byte)(x << 6)};
        T_Initialize(&v);
        v.item.kind = e1_PRESENT;
        v.item.u.e1 = x;
        row("e1", &v, b, 10);
    }
    for (int x = 0; x <= 7; x++) {
        const byte b[2] = {0x01, (byte)(x << 5)};
        T_Initialize(&v);
        v.item.kind = e2_PRESENT;
        v.item.u.e2 = x;
        row("e2", &v, b, 11);
    }
    for (int k = 2; k <= 255; k++) {
        reject(k, 0);
        reject(k, 7);
    }
    printf("042 wire rows OK\n");
    return 0;
}
