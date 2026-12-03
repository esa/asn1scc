/* Issue 249 (cycle i268b): the decoders of an absent BIT STRING DEFAULT set the DEFAULT value. Each row encodes a value
   whose DEFAULT components are absent (byte-exact: the presence bits are 0), decodes it into an object filled with
   0x5A, and checks the decoded DEFAULT: its count in bits (master printed the number of bytes: '101'B decoded as 1 bit,
   '1011001110'B as 2) and its bits, for uPER, ACN and XER (generated with -uPER -ACN -XER, legacy and --acn-v2). */
#include <stdio.h>
#include <string.h>
#include "014.h"

static int failed = 0;

static void fail(const char* row, const char* what, long got, long expected)
{
    printf("FAILED %s: %s (got %ld, expected %ld)\n", row, what, got, expected);
    failed = 1;
}

/* the first n bits of a and b are equal */
static int same_bits(const byte* a, const byte* b, int n)
{
    int i;
    for (i = 0; i < n; i++) {
        if (((a[i / 8] >> (7 - i % 8)) & 1) != ((b[i / 8] >> (7 - i % 8)) & 1))
            return 0;
    }
    return 1;
}

/* encode v (codec 0 uPER, 1 ACN), compare with the expected bytes and bit count, decode into d */
#define ROUND(T, codec, v, d, exp0, expBits) do { \
        static byte buf[T##_REQUIRED_BYTES_FOR_ENCODING + T##_REQUIRED_BYTES_FOR_ACN_ENCODING + 8]; \
        BitStream bs; int err = 0; flag ok; long bits; \
        memset(buf, 0, sizeof buf); \
        BitStream_Init(&bs, buf, (long)sizeof buf); \
        ok = (codec) == 0 ? T##_Encode(&(v), &bs, &err, TRUE) : T##_ACN_Encode(&(v), &bs, &err, TRUE); \
        bits = bs.currentByte * 8 + bs.currentBit; \
        if (!ok || err != 0) fail(#T, (codec) == 0 ? "uPER encode" : "ACN encode", err, 0); \
        if (bits != (expBits)) fail(#T, "encoded bits", bits, (expBits)); \
        if (buf[0] != (exp0)) fail(#T, "encoded byte 0", buf[0], (exp0)); \
        memset(&(d), 0x5A, sizeof(d)); \
        BitStream_AttachBuffer(&bs, buf, (long)sizeof buf); \
        err = 0; \
        ok = (codec) == 0 ? T##_Decode(&(d), &bs, &err) : T##_ACN_Decode(&(d), &bs, &err); \
        bits = bs.currentByte * 8 + bs.currentBit; \
        if (!ok || err != 0) fail(#T, (codec) == 0 ? "uPER decode" : "ACN decode", err, 0); \
        if (bits != (expBits)) fail(#T, "decoded bits", bits, (expBits)); \
    } while (0)

#define XROUND(T, v, d) do { \
        static byte xbuf[T##_REQUIRED_BYTES_FOR_XER_ENCODING + 1]; \
        ByteStream bs; int err = 0; flag ok; \
        memset(xbuf, 0, sizeof xbuf); \
        ByteStream_Init(&bs, xbuf, (long)sizeof xbuf); \
        ok = T##_XER_Encode(&(v), &bs, &err, TRUE); \
        if (!ok || err != 0) fail(#T, "XER encode", err, 0); \
        memset(&(d), 0x5A, sizeof(d)); \
        ByteStream_AttachBuffer(&bs, xbuf, (long)sizeof xbuf); \
        err = 0; \
        ok = T##_XER_Decode(&(d), &bs, &err); \
        if (!ok || err != 0) fail(#T, "XER decode", err, 0); \
    } while (0)

static const byte bits101[] = {0xA0};
static const byte bits1011001110[] = {0xB3, 0x80};
static const byte bits101100111[] = {0xB3, 0x80};
static const byte bitsA5[] = {0xA5};
static const byte octA1B2[] = {0xA1, 0xB2};

static void check_sb(const char* codec, const SB* d)
{
    if (d->k != 5) fail(codec, "SB.k", (long)d->k, 5);
    if (d->b.nCount != 3) fail(codec, "SB.b count", d->b.nCount, 3);
    else if (!same_bits(d->b.arr, bits101, 3)) fail(codec, "SB.b bits (101)", d->b.arr[0], 0xA0);
}

static void check_sb2(const char* codec, const SB2* d)
{
    if (d->b.nCount != 10) fail(codec, "SB2.b count", d->b.nCount, 10);
    else if (!same_bits(d->b.arr, bits1011001110, 10)) fail(codec, "SB2.b bits (1011001110)", d->b.arr[0], 0xB3);
    if (d->o.nCount != 2 || memcmp(d->o.arr, octA1B2, 2) != 0) fail(codec, "SB2.o (A1B2)", d->o.nCount, 2);
}

static void check_sb3(const char* codec, const SB3* d)
{
    if (!same_bits(d->b.arr, bits101100111, 9)) fail(codec, "SB3.b bits (101100111)", d->b.arr[0], 0xB3);
}

static void check_sbh(const char* codec, const SBH* d)
{
    if (d->b.nCount != 8) fail(codec, "SBH.b count ('A5'H)", d->b.nCount, 8);
    else if (!same_bits(d->b.arr, bitsA5, 8)) fail(codec, "SBH.b bits (A5)", d->b.arr[0], 0xA5);
}

int main(void)
{
    int codec;
    for (codec = 0; codec <= 1; codec++) {
        const char* name = codec == 0 ? "uPER" : "ACN";
        {
            SB v, d;
            memset(&v, 0, sizeof v);
            v.k = 5;
            v.exist.b = 0;
            ROUND(SB, codec, v, d, 0x28, 5);   /* presence 0, k = 0101 */
            check_sb(name, &d);
        }
        {
            SB2 v, d;
            memset(&v, 0, sizeof v);
            ROUND(SB2, codec, v, d, 0x00, 2);
            check_sb2(name, &d);
        }
        {
            SB3 v, d;
            memset(&v, 0, sizeof v);
            ROUND(SB3, codec, v, d, 0x00, 1);
            check_sb3(name, &d);
        }
        {
            SBH v, d;
            memset(&v, 0, sizeof v);
            ROUND(SBH, codec, v, d, 0x00, 1);
            check_sbh(name, &d);
        }
    }
    {
        SB v, d;
        memset(&v, 0, sizeof v);
        v.k = 5;
        XROUND(SB, v, d);
        check_sb("XER", &d);
    }
    {
        SB2 v, d;
        memset(&v, 0, sizeof v);
        XROUND(SB2, v, d);
        check_sb2("XER", &d);
    }
    {
        SB3 v, d;
        memset(&v, 0, sizeof v);
        XROUND(SB3, v, d);
        check_sb3("XER", &d);
    }
    {
        SBH v, d;
        memset(&v, 0, sizeof v);
        XROUND(SBH, v, d);
        check_sbh("XER", &d);
    }
    if (failed) return 1;
    printf("uper-wire 014: absent BIT STRING DEFAULTs decode to the DEFAULT (uPER, ACN, XER) OK\n");
    return 0;
}
