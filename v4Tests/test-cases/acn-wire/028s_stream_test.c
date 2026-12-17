/* Checks of 028s.asn1 / 028s.acn (run by v4Tests/scripts/runWireTests.sh, --acn-v2, built with ASN1SCC_STREAMING and
   ASan / UBSan, with and without NDEBUG): --acn-v2 encoding into a streaming chunk buffer with a push callback, for
   every chunk size from 1 to 20 octets and two push callbacks (the same buffer zeroed in place; a new zeroed buffer of
   the same capacity). The chunk buffer is malloc'ed with exactly the chunk size, so ASan sees one byte past it.

   The --acn-v2 encoders write some values a second time, after the data that follows them (a determinant, the length
   of a CONTAINING region). A chunk that was pushed cannot be written again, so such an encode is refused when a chunk
   is pushed in between. The expected result of every row comes from that model, not from a table: each type lists
   the values written again ("spans": first bit d, width w, position p in bits when the encoder writes the value
   again). A chunk of c octets is pushed as soon as the position reaches a multiple of c octets, so span (d, w, p) is
   refused iff some multiple k * c lies in (d / 8, p / 8] (octets): a chunk end exactly before the first bit of the
   value does not refuse (the value starts the next chunk), a chunk that the last octet of the data fills does.
   - not refused: the encoder returns what the plain encoder returns (TRUE, or FALSE with the same error code), and on
     TRUE the octets pushed plus the last chunk are the plain encoding, whatever the chunk size (alignment counts from
     the start of the message);
   - refused: FALSE with ERR_BITSTREAM_OVERFLOW, overflow set, the stream frozen at the position of the refused
     rewrite (the first in time), and the octets pushed plus the chunk hold the plain encoding up to there, except the
     values not written again yet, which are still the zero placeholder.
   Types: T (dword alignment inside a region: padding across chunk ends), T2 (byte padding ending at a chunk end), E4 /
   E8 / D16 (a 4-, 8-, 16-bit determinant), E9 (the rewrite is the last action: a chunk of exactly the encoding size is
   pushed before it), EM (embedded region length), TT (two regions in a row: a chunk end between them is fine), SH (a
   determinant shared by two regions: the second compares its value, with the distance counted across pushed chunks;
   one consistent and one inconsistent value), N1 (nested regions), A9 / AE (a region with word / dword alignment
   inside it, with a size field / an embedded length, that starts in a later chunk, at an octet that is not a multiple
   of 4), F1 (fixed-size region with zero padding: no
   rewrite), I5 (IA5String determinant of a CHOICE). */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "028s.h"

#define MAX_CHUNK 20
#define CHECK(c)                                                                                          \
    do {                                                                                                  \
        if (!(c)) {                                                                                       \
            fprintf(stderr, "%s:%d: %s, %s callback, chunk %ld: check failed: %s\n", __FILE__, __LINE__, \
                    cur_name, cur_mode == 'i' ? "in-place" : "new-buffer", cur_chunk, #c);               \
            abort();                                                                                      \
        }                                                                                                 \
    } while (0)

static const char* cur_name = "";
static char cur_mode = 'i';
static long cur_chunk = 0;
static byte pushed[256];
static long nPushed = 0;
static int nPushes = 0;

void pushData(BitStream* pBitStrm, void* param)
{
    (void)param;
    nPushes++;
    if (nPushed + pBitStrm->count <= (long)sizeof(pushed))
        memcpy(pushed + nPushed, pBitStrm->buf, (size_t)pBitStrm->count);
    nPushed += pBitStrm->count;
    if (cur_mode == 'i') {
        memset(pBitStrm->buf, 0, (size_t)pBitStrm->count);
    } else {
        /* a new zeroed buffer of the same capacity (the push contract allows it) */
        byte* nb = calloc(1, (size_t)pBitStrm->count);
        CHECK(nb != NULL);
        free(pBitStrm->buf);
        pBitStrm->buf = nb;
    }
}
void fetchData(BitStream* pBitStrm, void* param)
{
    (void)pBitStrm;
    (void)param;
}

typedef flag (*enc_t)(const void* v, BitStream* s, int* e);
typedef struct { long d; long w; long p; } Span;
typedef struct { const char* name; enc_t f; const void* v; int nSpans; Span spans[2]; } Case;

#define ENC(T) static flag enc_##T(const void* v, BitStream* s, int* e) { return T##_ACN_Encode((const T*)v, s, e, TRUE); }
ENC(T) ENC(T2) ENC(E4) ENC(E8) ENC(D16) ENC(E9) ENC(EM) ENC(TT) ENC(SH) ENC(N1) ENC(A9) ENC(AE) ENC(F1) ENC(I5)

static int bitAt(const byte* b, long i) { return (b[i / 8] >> (7 - i % 8)) & 1; }

/* p of the first span refused with chunks of c octets (the rewrites run in the order of p), -1 if none */
static long refusedAt(const Case* k, long c)
{
    long best = -1;
    for (int i = 0; i < k->nSpans; i++) {
        long lo = k->spans[i].d / 8, hi = k->spans[i].p / 8;
        if ((hi / c) * c > lo && (best < 0 || k->spans[i].p < best))
            best = k->spans[i].p;
    }
    return best;
}

static void check(const Case* k)
{
    static byte whole[256];
    BitStream s;
    int e = 0, ep = 0;
    flag rp;
    long nBits, nBytes;
    cur_name = k->name;
    /* the plain encoding */
    BitStream_Init(&s, whole, sizeof whole);
    rp = k->f(k->v, &s, &ep);
    nBits = s.currentByte * 8 + s.currentBit;
    nBytes = (nBits + 7) / 8;
    for (int m = 0; m < 2; m++) {
        cur_mode = m == 0 ? 'i' : 's';
        for (long c = 1; c <= MAX_CHUNK; c++) {
            byte* chunk = calloc(1, (size_t)c);
            long stop = refusedAt(k, c), endBits, nOut;
            flag r;
            cur_chunk = c;
            CHECK(chunk != NULL);
            nPushed = 0;
            nPushes = 0;
            e = 0;
            BitStream_AttachBuffer2(&s, chunk, c, &nPushed, NULL);
            r = k->f(k->v, &s, &e);
            CHECK(s.currentByte < s.count);
            CHECK(s.alignOrigin == 0);
            endBits = nPushed * 8 + s.currentByte * 8 + s.currentBit;
            nOut = nPushed + s.currentByte + (s.currentBit != 0);
            CHECK(nOut <= (long)sizeof(pushed));
            memcpy(pushed + nPushed, s.buf, (size_t)(nOut - nPushed));
            if (stop < 0) {
                CHECK(r == rp);
                CHECK(e == ep);
                CHECK(!s.overflow);
                if (rp) {
                    CHECK(endBits == nBits);
                    CHECK(memcmp(pushed, whole, (size_t)nBytes) == 0);
                }
            } else {
                CHECK(!r);
                CHECK(e == ERR_BITSTREAM_OVERFLOW);
                CHECK(s.overflow);
                CHECK(endBits == stop);
                for (long i = 0; i < endBits; i++) {
                    int placeholder = 0;
                    for (int j = 0; j < k->nSpans; j++)
                        if (k->spans[j].p >= stop && i >= k->spans[j].d && i < k->spans[j].d + k->spans[j].w)
                            placeholder = 1;
                    CHECK(bitAt(pushed, i) == (placeholder ? 0 : bitAt(whole, i)));
                }
            }
            /* a chunk that holds the whole encoding is never pushed before the end */
            if (c > nBytes)
                CHECK(nPushes == 0);
            free(s.buf);
        }
    }
    printf("028s %s: chunks 1..%d, both callbacks OK\n", k->name, MAX_CHUNK);
}

int main(void)
{
    static T t; static T2 t2; static E4 e4; static E8 e8; static D16 d16; static E9 e9; static EM em; static TT tt;
    static SH sh, shBad; static N1 n1; static A9 a9; static AE ae; static F1 f1; static I5 i5;
    t.b = 5; t.payload.c = 3; t.payload.x = TRUE; t.payload.y = 0xA5; t.z = 2;
    t2.payload.c = 3; t2.payload.x = TRUE; t2.payload.y = 0xA5; t2.z = 2;
    memcpy(e4.h.arr, "\xA1\xA2\xA3\xA4", 4); e4.payload.c = 0x11; e4.payload.d = 0x22; memcpy(e4.tail.arr, "\x31\x32\x33\x34\x35\x36", 6);
    memcpy(e8.h.arr, "\xA1\xA2\xA3\xA4", 4); e8.payload.c = 0x11; e8.payload.d = 0x22; memcpy(e8.tail.arr, "\x31\x32\x33\x34\x35\x36", 6);
    d16.h = 0x77; d16.payload.c = 0x11; d16.payload.d = 0x22; memcpy(d16.tail.arr, "\x31\x32\x33", 3);
    memcpy(e9.h.arr, "\xA1\xA2", 2); e9.payload.c = 0x11; e9.payload.d = 0x22;
    memcpy(em.h.arr, "\xA1\xA2\xA3\xA4", 4); em.payload.s.nCount = 2; em.payload.s.arr[0] = 0x11; em.payload.s.arr[1] = 0x22;
    memcpy(em.tail.arr, "\x31\x32\x33\x34\x35\x36", 6);
    tt.h = 0x77; tt.pa.c = 0x11; tt.pa.d = 0x22; tt.m = 0x66; tt.pb.c = 0x33; tt.pb.d = 0x44; memcpy(tt.tail.arr, "\x31\x32\x33", 3);
    sh.h = 0x77; sh.pa.s.nCount = 2; sh.pa.s.arr[0] = 0x11; sh.pa.s.arr[1] = 0x22; memcpy(sh.m.arr, "\x41\x42\x43", 3);
    sh.pb.s.nCount = 2; sh.pb.s.arr[0] = 0xA1; sh.pb.s.arr[1] = 0xA2; sh.tail = 0x99;
    shBad = sh; shBad.pa.s.nCount = 0; shBad.pb.s.nCount = 4; shBad.pb.s.arr[2] = 0xA3; shBad.pb.s.arr[3] = 0xA4;
    n1.h = 0x77; n1.outer.a = 0xA1; n1.outer.inner.c = 0x11; n1.outer.inner.d = 0x22; n1.outer.b = 0xB1; memcpy(n1.tail.arr, "\x31\x32\x33", 3);
    memcpy(a9.h.arr, "\xA1\xA2\xA3\xA4\xA5\xA6\xA7\xA8\xA9", 9); a9.payload.c = 0x11; a9.payload.x = 0x22; a9.payload.y = 0x33;
    a9.z = 0x7E; a9.w = 0x7F;
    memcpy(ae.h.arr, a9.h.arr, 9); ae.payload = a9.payload; ae.z = 0x7E;
    f1.h = 0x77; f1.payload.a = 0x11; f1.payload.b = TRUE; memcpy(f1.tail.arr, "\x31\x32\x33\x34\x35\x36", 6);
    i5.h = 0x77; i5.hb.pre.arr[0] = 0x41; i5.hb.pre.arr[1] = 0x42; i5.hb.pre.arr[2] = 0x43; i5.hb.ch.kind = a_PRESENT;
    i5.hb.ch.u.a = 0x55; i5.tail = 0x99;
    {
        /* spans (first bit, width, position at the rewrite), from the layout of the plain encoding */
        const Case cases[] = {
            /* b 29 bits, len 29..36, contents 37.. (c, x at 69 after dword padding from 37, y), region 6 octets: 37..84 */
            { "T", enc_T, &t, 1, { { 29, 8, 85 } } },
            /* len 0..7, region 8..31 (c, byte padding, y) */
            { "T2", enc_T2, &t2, 1, { { 0, 8, 32 } } },
            { "E4", enc_E4, &e4, 1, { { 32, 4, 52 } } },
            { "E8", enc_E8, &e8, 1, { { 32, 8, 56 } } },
            { "D16", enc_D16, &d16, 1, { { 8, 16, 40 } } },
            /* the encoding is 5 octets and ends with the region: a 5-octet chunk is pushed before the rewrite */
            { "E9", enc_E9, &e9, 1, { { 16, 8, 40 } } },
            /* 2-bit embedded length (1..3 octets) at 32, region 34..57 */
            { "EM", enc_EM, &em, 1, { { 32, 2, 58 } } },
            { "TT", enc_TT, &tt, 2, { { 8, 8, 32 }, { 40, 4, 60 } } },
            /* the second region only compares the determinant (no rewrite) */
            { "SH", enc_SH, &sh, 1, { { 8, 8, 40 } } },
            { "SH inconsistent", enc_SH, &shBad, 1, { { 8, 8, 24 } } },
            { "N1", enc_N1, &n1, 2, { { 24, 8, 48 }, { 8, 8, 56 } } },
            /* region 80..119: x / y aligned from its start (80) */
            { "A9", enc_A9, &a9, 1, { { 72, 8, 120 } } },
            /* the same with an embedded length (3 bits at 72, region 75..114): with chunks of 9 the region is encoded in
               the second chunk, which starts at octet 9 */
            { "AE", enc_AE, &ae, 1, { { 72, 3, 115 } } },
            { "F1", enc_F1, &f1, 0, { { 0, 0, 0 } } },
            /* h 0..7, key 7 bits at 8, pre 15..38, ch.a 39..46: the CHOICE writes the key after it */
            { "I5", enc_I5, &i5, 1, { { 8, 7, 47 } } },
        };
        for (size_t i = 0; i < sizeof cases / sizeof cases[0]; i++)
            check(&cases[i]);
    }
    printf("028s: all chunk sizes OK\n");
    return 0;
}
