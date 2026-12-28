/* Checks of 036.asn1 / 036.acn (run by v4Tests/scripts/runWireTests.sh): decoding through a real fetch callback
   (C, built with -DASN1SCC_STREAMING, ASan / UBSan, legacy and --acn-v2, with and without NDEBUG). uPER and the ACN
   default encoding of every primitive class, CHOICE, ENUMERATED, OPTIONAL, SEQUENCE OF, REAL, CONTAINING (uPER), uPER
   fragmentation, a long OCTET STRING at a byte boundary, the ACN fixed size / twos-complement / external size field /
   null-terminated ASCII encodings, align-to-next byte / word / dword (counted from the start of the message, also
   inside an --acn-v2 region decoded in a later chunk and after a region crossed by a fetch), ACN OCTET / BIT STRING
   CONTAINING (legacy: a stream of their own; --acn-v2: decoded in place, the region must lie in
   one chunk), and 'size deduced' (refused with a fetch callback, ERR_ACN_DEDUCED_SIZE_FETCH, except inside an
   --acn-v2 region).

   The application side of the stream, as Docs/c-streaming.md describes it: the first chunk is in the buffer before
   the decode; fetchData hands out the next chunk and sets count; count = 0 means "no more data" and stays 0 on any
   later call. Two callbacks: one refills the same buffer in place (malloc'ed with its exact size, ASan sees a read
   past it; the bytes past count are 0xA5, a read of stale bytes changes the value), one replaces the buffer by a new
   one of exactly count octets and frees the old one (at the end of the data: buf = NULL), so a runtime that keeps a
   position or a count of the old buffer reads freed memory (Issue 413).

   For each type:
   1. the plain encoding (no callback) is pinned byte by byte, and its length in bits (decode-only cases: a stream
      written by hand);
   2. the full encoding, every chunk schedule (fixed chunks of 1..16 octets, a chunk of all the data, irregular
      schedules whose chunks are shorter than the buffer), with both callbacks, once as the whole stream and once followed by sentinel octets: the fetch decode returns TRUE with
      error code 0, the value equals the source value (REAL exactly) and the plain decode, it stops at the pinned end
      bit, and the callback is called exactly once per chunk end the decode reaches (when the message ends exactly at
      a chunk end this includes one call after its last octet, which returns count = 0 or the sentinel octets), never
      after count = 0;
   3. every truncation (cut < length; F1: a list of cuts), every schedule: the plain decode of the cut is FALSE with
      an error code != 0, and the fetch decode is FALSE with the same error code at the same position, after it
      consumed every octet of the cut (one call per chunk end, the last one returns count = 0), also when the data
      ends inside the padding of a word / dword alignment (Wd);
   4. --acn-v2 CONTAINING regions (model MODEL_REGION; legacy builds check these types with 2. and 3.): the fetch
      callback is suspended while the region is decoded. Let E be the end of the chunk that holds the first octet of
      the region. If the region does not end inside that chunk (it crosses a chunk end, or the data ends inside it),
      the fetch decode gives what the plain decode of the first E octets gives (the region check fails, or for a
      fixed-size CONTAINING with padding the contents or the padding check fail), and the callback was called only
      for the chunk ends up to the octet where the region starts. Otherwise 2. and 3. hold; a region that ends
      exactly at a chunk end fetches the next chunk after it (as a read would). Decode-only rows: a region longer
      than its contents that ends at a chunk end (accepted), and contents that fail inside a region that lies in its
      chunk (no call after the failure);
   5. 'size deduced' (model MODEL_DEDUCED, legacy and --acn-v2): with a fetch callback, every row that reaches the
      field is FALSE with ERR_ACN_DEDUCED_SIZE_FETCH at the first bit of the field, after the calls for the chunk ends
      before it; without a callback (BitStream_AttachBuffer, and BitStream_AttachBuffer2 with NULL callbacks) the
      full message decodes as usual.
   6. two messages, each encoded alone, one after the other in one stream (M1, 17 octets, then Wd): decoded one after
      the other on the same stream with BitStream_StartMessage before the second (its alignment counts from its own
      first bit), from one buffer and through the fetch callback with every schedule (the message boundary inside a
      chunk, or at a chunk end with the eager fetch): both values, both end positions, the calls.
   After every fetch decode the stream's fetch parameter is the application's again. Every BitStream is filled with
   0xFF octets before it is attached (the attach functions must set every member). */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "036.h"

static int nFailures = 0;
static int nRowFailures = 0;
static const char* curName = "";
static long curCut = 0;
static const char* curSched = "";
static const char* curMode = "";

#define CHECK(c)                                                                                         \
    do {                                                                                                 \
        if (!(c)) {                                                                                      \
            if (nFailures < 80)                                                                          \
                printf("%s:%d: %s, cut %ld, chunks %s%s: check failed: %s\n", __FILE__, __LINE__, curName, \
                       curCut, curSched, curMode, #c);                                                   \
            nFailures++;                                                                                 \
            rowOk = 0;                                                                                   \
        }                                                                                                \
    } while (0)

/* the application side of a fetch stream */
typedef struct {
    const byte* data; /* the stream */
    long len;
    long pos;         /* octets handed out so far */
    byte* chunk;      /* the attached chunk buffer and its size */
    long cap;
    int swap;         /* a new buffer per chunk */
    const long* lens; /* the chunk lengths, used in a cycle */
    int nLens;
    int next;
    int fetches;      /* calls of fetchData */
    int ended;        /* fetchData returned count = 0 */
    int afterEnd;     /* calls after that */
    int badCall;      /* a call with an unexpected stream state */
} Src;

static long next_len(Src* s)
{
    long n = s->lens[s->next % s->nLens];
    s->next++;
    return n < s->len - s->pos ? n : s->len - s->pos;
}

void fetchData(BitStream* pBitStrm, void* param)
{
    Src* s = (Src*)param;
    long n;
    s->fetches++;
    /* currentBit need not be 0: an unaligned octet read fetches between the two parts of the octet */
    if (pBitStrm->buf != s->chunk || pBitStrm->currentByte != pBitStrm->count)
        s->badCall++;
    if (s->ended) {
        s->afterEnd++;
        pBitStrm->count = 0;
        return;
    }
    n = next_len(s);
    if (n == 0) {
        s->ended = 1;
        if (s->swap) {
            /* no buffer at all after the end of the data */
            free(s->chunk);
            s->chunk = NULL;
            pBitStrm->buf = NULL;
        }
        pBitStrm->count = 0;
        return;
    }
    if (s->swap) {
        /* the next chunk in a new buffer of exactly n octets; the old buffer is freed */
        byte* nb = (byte*)malloc((size_t)n);
        memcpy(nb, s->data + s->pos, (size_t)n);
        free(s->chunk);
        s->chunk = nb;
        pBitStrm->buf = nb;
    } else {
        memset(s->chunk, 0xA5, (size_t)s->cap);
        memcpy(s->chunk, s->data + s->pos, (size_t)n);
    }
    pBitStrm->count = n;
    s->pos += n;
}

void pushData(BitStream* pBitStrm, void* param)
{
    (void)pBitStrm;
    (void)param;
    printf("pushData called in a decode\n");
    abort();
}

/* calls of fetchData when a decode of a len-octet stream reaches octet endByte (the chunk ends at or before it) */
static int expected_fetches(const long* lens, int nLens, long len, long endByte)
{
    long b;
    int k = 1, f = 0;
    if (len == 0)
        return 0; /* the first read fails on the empty first chunk */
    b = lens[0] < len ? lens[0] : len;
    while (b <= endByte) {
        long n;
        f++;
        if (b == len)
            break; /* this call returned count = 0 */
        n = lens[k % nLens];
        k++;
        b += n < len - b ? n : len - b;
    }
    return f;
}

#ifndef FETCH_LEGACY
/* the end of the chunk that holds octet x of a len-octet stream (len when x >= len) */
static long chunk_end(const long* lens, int nLens, long len, long x)
{
    long b = 0;
    int k = 0;
    while (b <= x && b < len) {
        long n = lens[k % nLens];
        k++;
        b += n < len - b ? n : len - b;
    }
    return b < len ? b : len;
}
#endif

typedef flag (*enc_t)(const void* v, BitStream* s, int* e);
typedef flag (*dec_t)(void* v, BitStream* s, int* e);
typedef flag (*eq_t)(const void* a, const void* b);

typedef struct {
    const char* name;
    const long* lens;
    int nLens;
    long cap; /* 0: the length of the message */
} Sched;

static const long c1[] = {1}, c2[] = {2}, c3[] = {3}, c4[] = {4}, c5[] = {5}, c6[] = {6}, c7[] = {7}, c8[] = {8},
                  c9[] = {9}, c10[] = {10}, c11[] = {11}, c12[] = {12}, c13[] = {13}, c14[] = {14}, c15[] = {15},
                  c16[] = {16}, cIrr1[] = {3, 1, 5, 2, 8, 4, 7, 6}, cIrr2[] = {5, 16, 1, 9, 2, 13, 11},
                  c12x[] = {1, 2}, c13x[] = {1, 3}, c14x[] = {1, 4};
static long cWhole[1];

/* "1,2", "1,3", "1,4": a region that starts at octet 1 is exactly one chunk (2, 3 or 4 octets) */
static const Sched allScheds[] = {
    {"1", c1, 1, 1},       {"2", c2, 1, 2},       {"3", c3, 1, 3},       {"4", c4, 1, 4},
    {"5", c5, 1, 5},       {"6", c6, 1, 6},       {"7", c7, 1, 7},       {"8", c8, 1, 8},
    {"9", c9, 1, 9},       {"10", c10, 1, 10},    {"11", c11, 1, 11},    {"12", c12, 1, 12},
    {"13", c13, 1, 13},    {"14", c14, 1, 14},    {"15", c15, 1, 15},    {"16", c16, 1, 16},
    {"whole", cWhole, 1, 0}, {"3,1,5,2,8,4,7,6 (buffer 8)", cIrr1, 8, 8},
    {"5,16,1,9,2,13,11 (buffer 16)", cIrr2, 7, 16}, {"1,2", c12x, 2, 2}, {"1,3", c13x, 2, 3},
    {"1,4", c14x, 2, 4}};

enum { SCHED_ALL };
enum { MODEL_PLAIN, MODEL_REGION, MODEL_DEDUCED };
#define PLAIN MODEL_PLAIN, {{0, 0}}, 0, 0, 0

/* an --acn-v2 region: bits [startBit, endBit) of the stream */
typedef struct {
    long startBit;
    long endBit;
} Region;

typedef struct {
    const char* name;
    enc_t enc;
    dec_t dec;
    eq_t eq;
    const void* val; /* NULL (decode-only cases): the plain decode of the stream fails */
    size_t size;
    const byte* expect; /* the encoding (decode-only cases: the stream) */
    long nExpect;
    long nBits; /* its length in bits: where encoder and decoder stop */
    int scheds;
    const long* cuts; /* NULL: every cut */
    int nCuts;
    eq_t exact; /* NULL, or an exact comparison of what Equal compares with a tolerance (REAL) */
    int model;  /* MODEL_PLAIN: 2. and 3. only */
    Region regions[2]; /* MODEL_REGION: the outermost regions, in stream order */
    int nRegions;
    long dedBit;        /* MODEL_DEDUCED: the first bit of the 'size deduced' field */
    int decodeOnly;     /* no encoder: expect is a stream written by hand */
} Case;

/* the expected result of a fetch decode when a model decides it */
typedef struct {
    flag r;
    int err;
    long bit;
    int fetches;
    int ended;
} Exp;

#define N_SENTINEL 8
static byte whole[16600 + N_SENTINEL];

/* the plain decode (no callback) of the first len octets of data; returns the end bit */
static long plain_decode(const Case* tc, const byte* data, long len, void* v, flag* ret, int* err, int attach2)
{
    BitStream bs;
    byte* copy = (byte*)malloc((size_t)(len ? len : 1));
    memcpy(copy, data, (size_t)len);
    memset(&bs, 0xFF, sizeof bs);
    if (attach2)
        BitStream_AttachBuffer2(&bs, copy, len, NULL, NULL);
    else
        BitStream_AttachBuffer(&bs, copy, len);
    memset(v, 0, tc->size);
    *err = 0;
    *ret = tc->dec(v, &bs, err);
    free(copy);
    return bs.currentByte * 8L + bs.currentBit;
}

/* one decode through the fetch callback; returns the absolute end bit */
static long fetch_decode(const Case* tc, const Sched* sc, int swap, const byte* data, long len, void* v, flag* ret,
                         int* err, Src* s, int* prmBack)
{
    BitStream bs;
    long cap = sc->cap ? sc->cap : (len ? len : 1);
    long n0;
    memset(s, 0, sizeof *s);
    s->data = data;
    s->len = len;
    s->cap = cap;
    s->swap = swap;
    s->lens = sc->lens;
    s->nLens = sc->nLens;
    n0 = next_len(s);
    s->chunk = (byte*)malloc((size_t)(swap ? (n0 ? n0 : 1) : cap));
    if (!swap)
        memset(s->chunk, 0xA5, (size_t)cap);
    memcpy(s->chunk, data, (size_t)n0);
    s->pos = n0;
    memset(&bs, 0xFF, sizeof bs);
    BitStream_AttachBuffer2(&bs, s->chunk, n0, NULL, s);
    memset(v, 0, tc->size);
    *err = 0;
    *ret = tc->dec(v, &bs, err);
    *prmBack = bs.fetchDataPrm == s;
    free(s->chunk);
    s->chunk = NULL;
    return (s->pos - bs.count) * 8L + bs.currentByte * 8L + bs.currentBit;
}

/* models 4. and 5.: fills x and returns 1 when the model decides the row (data = the len octets of the row) */
static int model_row(const Case* tc, const Sched* sc, const byte* data, long len, flag r0, int e0, long p0, void* vT,
                     Exp* x)
{
#ifndef FETCH_LEGACY
    if (tc->model == MODEL_REGION) {
        for (int i = 0; i < tc->nRegions; i++) {
            const Region* g = &tc->regions[i];
            long sB = g->startBit / 8, need = (g->endBit + 7) / 8, e;
            int rowOk = 1;
            if (len * 8 < g->startBit)
                return 0; /* the data ends before the region: as without regions */
            e = chunk_end(sc->lens, sc->nLens, len, sB);
            if (e < need) {
                /* the region does not end in the chunk where it starts: what the plain decode of the chunks up to
                   there gives, no call inside the region and none after the failure */
                x->bit = plain_decode(tc, data, e, vT, &x->r, &x->err, 0);
                CHECK(!x->r && x->err != 0);
                nRowFailures += !rowOk;
                x->fetches = expected_fetches(sc->lens, sc->nLens, len, sB);
                x->ended = len <= sB;
                return 1;
            }
            if (tc->decodeOnly && tc->val == NULL && p0 >= g->startBit && p0 <= g->endBit) {
                /* the contents fail inside a region that lies in its chunk: no call after the failure */
                x->r = FALSE;
                x->err = e0;
                x->bit = p0;
                x->fetches = expected_fetches(sc->lens, sc->nLens, len, sB);
                x->ended = len <= sB;
                return 1;
            }
        }
        (void)r0;
        return 0;
    }
#else
    (void)vT;
    (void)r0;
    (void)e0;
    (void)p0;
#endif
    if (tc->model == MODEL_DEDUCED && len * 8 >= tc->dedBit) {
        x->r = FALSE;
        x->err = ERR_ACN_DEDUCED_SIZE_FETCH;
        x->bit = tc->dedBit;
        x->fetches = expected_fetches(sc->lens, sc->nLens, len, tc->dedBit / 8);
        x->ended = len <= tc->dedBit / 8;
        return 1;
    }
    (void)data;
    return 0;
}

static void run(const Case* tc)
{
    BitStream bs;
    int err = 0, rowOk = 1;
    long n, cut;
    const Sched* scheds = allScheds;
    int nScheds = (int)(sizeof allScheds / sizeof allScheds[0]);
    void* v0 = malloc(tc->size);
    void* v1 = malloc(tc->size);
    void* vT = malloc(tc->size);
    int rowsBefore = nRowFailures;
    long nRows = 0;
    curName = tc->name;
    curCut = -1;
    curSched = "none";
    curMode = "";

    if (tc->decodeOnly) {
        n = tc->nExpect;
        memcpy(whole, tc->expect, (size_t)n);
    } else {
        /* 1. the plain encoding, byte by byte, and its length in bits */
        BitStream_Init(&bs, whole, sizeof whole);
        CHECK(tc->enc(tc->val, &bs, &err));
        CHECK(bs.currentByte * 8L + bs.currentBit == tc->nBits);
        n = bs.currentByte + (bs.currentBit != 0);
        CHECK(n == tc->nExpect);
        CHECK(n == tc->nExpect && memcmp(whole, tc->expect, (size_t)n) == 0);
        if (!rowOk) {
            printf("%s: encoding (%ld octets, %ld bits):", tc->name, n, bs.currentByte * 8L + bs.currentBit);
            for (long i = 0; i < n; i++)
                printf(" 0x%02X,", whole[i]);
            printf("\n");
            nRowFailures++;
        }
    }
    /* sentinel octets after the message, for the rows where more data follows it in the stream */
    memset(whole + n, 0x5A, N_SENTINEL);

    /* ci = -2: the full message followed by sentinel octets; -1: the full message; then the cuts */
    for (int ci = -2; ci < (tc->cuts ? tc->nCuts : (int)n + 1); ci++) {
        flag r0, r2;
        int e0 = 0, e2 = 0;
        long p0, p2;
        long len = ci == -2 ? n + N_SENTINEL : (ci == -1 ? n : (tc->cuts ? tc->cuts[ci] : ci));
        cut = ci == -2 ? n : len;
        if (ci >= 0 && cut >= n)
            continue;
        curCut = ci == -2 ? -2 : cut;
        curSched = "none";
        curMode = "";

        /* the plain decode of the same octets, also with BitStream_AttachBuffer2 and NULL callbacks */
        rowOk = 1;
        p0 = plain_decode(tc, whole, len, v0, &r0, &e0, 0);
        p2 = plain_decode(tc, whole, len, v1, &r2, &e2, 1);
        CHECK(r2 == r0 && e2 == e0 && p2 == p0);
        if (ci == -2 && tc->model == MODEL_DEDUCED) {
            /* 'size deduced' takes the sentinel octets as elements: no plain expectation */
        } else if (cut == n && tc->val != NULL) {
            CHECK(r0 && e0 == 0);
            CHECK(p0 == tc->nBits);
            CHECK(r0 && tc->eq(v0, tc->val));
            CHECK(tc->exact == NULL || tc->exact(v0, tc->val));
        } else if (cut == n) {
            CHECK(!r0 && e0 != 0); /* a stream that fails */
        } else if (tc->model != MODEL_DEDUCED || len * 8 < tc->dedBit) {
            CHECK(!r0 && e0 != 0); /* (a truncated 'size deduced' field may decode to fewer elements) */
        }
        if (!rowOk)
            nRowFailures++;

        for (int si = 0; si < nScheds; si++) {
            for (int swap = 0; swap < 2; swap++) {
                Src s;
                flag r1;
                int e1, prmBack;
                long p1;
                Exp x;
                const Sched* sc = &scheds[si];
                if (sc->lens == cWhole)
                    cWhole[0] = len; /* a chunk of all the data */
                curSched = sc->name;
                curMode = swap ? ", new buffer per chunk" : "";
                rowOk = 1;
                nRows++;
                p1 = fetch_decode(tc, sc, swap, whole, len, v1, &r1, &e1, &s, &prmBack);
                CHECK(s.badCall == 0);
                CHECK(prmBack);
                if (model_row(tc, sc, whole, len, r0, e0, p0, vT, &x)) {
                    CHECK(r1 == x.r);
                    CHECK(e1 == x.err);
                    CHECK(p1 == x.bit);
                    CHECK(s.afterEnd == 0);
                    CHECK(s.fetches == x.fetches);
                    CHECK(s.ended == x.ended);
                } else if (cut == n && tc->val != NULL) {
                    /* the decode stops at the end of the message; when the message ends exactly at the end of a
                       chunk the next chunk is fetched (count = 0 when no data follows, the sentinel octets
                       otherwise) */
                    CHECK(s.afterEnd == 0);
                    CHECK(r1 && e1 == 0);
                    CHECK(r1 && tc->eq(v1, tc->val));
                    CHECK(r1 && tc->eq(v1, v0));
                    CHECK(tc->exact == NULL || tc->exact(v1, tc->val));
                    CHECK(p1 == tc->nBits);
                    CHECK(s.fetches == expected_fetches(sc->lens, sc->nLens, len, p0 / 8));
                    CHECK(s.ended == (p0 / 8 == len));
                } else if (cut == n) {
                    CHECK(!"a failing stream that no model decides");
                } else {
                    CHECK(!r1 && e1 != 0);
                    CHECK(e1 == e0);
                    CHECK(p1 == p0);
                    CHECK(s.afterEnd == 0);
                    CHECK(s.fetches == expected_fetches(sc->lens, sc->nLens, cut, cut));
                    CHECK(s.ended == (cut > 0));
                }
                if (!rowOk) {
                    if (getenv("FETCH_TEST_VERBOSE"))
                        printf("  got ret %d err %d bit %ld fetches %d ended %d afterEnd %d; plain ret %d err %d bit %ld\n",
                               r1, e1, p1, s.fetches, s.ended, s.afterEnd, r0, e0, p0);
                    nRowFailures++;
                }
            }
        }
    }
    printf("%-28s %5ld octets, %6ld fetch decodes, %d rows failed\n", tc->name, n, nRows, nRowFailures - rowsBefore);
    free(v0);
    free(v1);
    free(vT);
}

#define ENC(T, F)                                                 \
    static flag e_##F(const void* v, BitStream* b, int* e)        \
    {                                                             \
        return F##_Encode((const T*)v, b, e, TRUE);               \
    }
#define DEC(T, F)                                                 \
    static flag d_##F(void* v, BitStream* b, int* e)              \
    {                                                             \
        return F##_Decode((T*)v, b, e);                           \
    }
#define EQ(T)                                                     \
    static flag q_##T(const void* a, const void* b)               \
    {                                                             \
        return T##_Equal((const T*)a, (const T*)b);               \
    }
#define CODEC(T) ENC(T, T##_ACN) DEC(T, T##_ACN) EQ(T)
ENC(U1, U1) DEC(U1, U1) ENC(U1, U1_ACN) DEC(U1, U1_ACN) EQ(U1)
/* U1_Equal compares REAL with a tolerance; the test value is exact in binary, so the decoded value must be too */
static flag x_U1(const void* a, const void* b)
{
    return memcmp(&((const U1*)a)->r, &((const U1*)b)->r, sizeof(asn1Real)) == 0;
}
ENC(U2, U2) DEC(U2, U2) EQ(U2)
ENC(B1, B1) DEC(B1, B1) ENC(B1, B1_ACN) DEC(B1, B1_ACN) EQ(B1)
ENC(F1, F1) DEC(F1, F1) EQ(F1)
ENC(A2, A2_ACN) DEC(A2, A2_ACN) EQ(A2)
ENC(AB, AB_ACN) DEC(AB, AB_ACN) EQ(AB)
ENC(Wd, Wd_ACN) DEC(Wd, Wd_ACN) EQ(Wd)
ENC(U2, U2_ACN) DEC(U2, U2_ACN)
CODEC(A1)
CODEC(Rg1) CODEC(Rg2) CODEC(Rg3) CODEC(Rg4) CODEC(Rg5) CODEC(Rg6) CODEC(Rg7) CODEC(Rg8) CODEC(Rg9) CODEC(Rg10)
CODEC(Rg11)
CODEC(Dd1) CODEC(Dd2) CODEC(Dd3) CODEC(Dd4) CODEC(Dd5) CODEC(Dd6)
CODEC(G1) CODEC(G0) CODEC(GE) CODEC(FX)

/* 6.: M1 then Wd in one stream, BitStream_StartMessage between the two decodes */
static void run_two_messages(const M1* m1, const Wd* wd)
{
    static byte two[64];
    static M1 a;
    static Wd b;
    BitStream bs;
    int err = 0, rowOk = 1, rowsBefore = nRowFailures;
    long n1, len, nRows = 0;
    curName = "M1 + Wd, two messages";
    curCut = -1;
    curSched = "none";
    curMode = "";
    BitStream_Init(&bs, two, sizeof two);
    CHECK(M1_ACN_Encode(m1, &bs, &err, TRUE));
    n1 = bs.currentByte;
    CHECK(n1 == 17 && bs.currentBit == 0);
    BitStream_Init(&bs, two + n1, (long)sizeof two - n1);
    CHECK(Wd_ACN_Encode(wd, &bs, &err, TRUE));
    CHECK(bs.currentBit == 0 && bs.currentByte == 18);
    len = bs.currentByte + n1;
    /* one buffer */
    memset(&bs, 0xFF, sizeof bs);
    BitStream_AttachBuffer(&bs, two, len);
    memset(&a, 0, sizeof a);
    memset(&b, 0, sizeof b);
    CHECK(M1_ACN_Decode(&a, &bs, &err) && M1_Equal(&a, m1));
    CHECK(bs.currentByte == n1 && bs.currentBit == 0);
    BitStream_StartMessage(&bs);
    CHECK(Wd_ACN_Decode(&b, &bs, &err) && Wd_Equal(&b, wd));
    CHECK(bs.currentByte == len && bs.currentBit == 0);
    if (!rowOk)
        nRowFailures++;
    /* through the fetch callback */
    for (int si = 0; si < (int)(sizeof allScheds / sizeof allScheds[0]); si++) {
        for (int swap = 0; swap < 2; swap++) {
            const Sched* sc = &allScheds[si];
            Src s;
            long n0;
            if (sc->lens == cWhole)
                cWhole[0] = len;
            curSched = sc->name;
            curMode = swap ? ", new buffer per chunk" : "";
            rowOk = 1;
            nRows++;
            memset(&s, 0, sizeof s);
            s.data = two;
            s.len = len;
            s.cap = sc->cap ? sc->cap : len;
            s.swap = swap;
            s.lens = sc->lens;
            s.nLens = sc->nLens;
            n0 = next_len(&s);
            s.chunk = (byte*)malloc((size_t)(swap ? n0 : s.cap));
            if (!swap)
                memset(s.chunk, 0xA5, (size_t)s.cap);
            memcpy(s.chunk, two, (size_t)n0);
            s.pos = n0;
            memset(&bs, 0xFF, sizeof bs);
            BitStream_AttachBuffer2(&bs, s.chunk, n0, NULL, &s);
            memset(&a, 0, sizeof a);
            memset(&b, 0, sizeof b);
            err = 0;
            CHECK(M1_ACN_Decode(&a, &bs, &err) && M1_Equal(&a, m1));
            CHECK((s.pos - bs.count) * 8L + bs.currentByte * 8L + bs.currentBit == n1 * 8);
            BitStream_StartMessage(&bs);
            CHECK(Wd_ACN_Decode(&b, &bs, &err) && Wd_Equal(&b, wd));
            CHECK(err == 0);
            CHECK((s.pos - bs.count) * 8L + bs.currentByte * 8L + bs.currentBit == len * 8);
            CHECK(s.badCall == 0);
            CHECK(s.afterEnd == 0);
            CHECK(s.fetches == expected_fetches(sc->lens, sc->nLens, len, len));
            CHECK(bs.fetchDataPrm == &s);
            free(s.chunk);
            if (!rowOk)
                nRowFailures++;
        }
    }
    printf("%-28s %5ld octets, %6ld fetch decodes, %d rows failed\n", "M1 + Wd, two messages", len, nRows,
           nRowFailures - rowsBefore);
}

/* the expected encodings */
static const byte xU1[] = {
    0xDE, 0x5A, 0x06, 0x28, 0x4A, 0x6C, 0x8E, 0xB0, 0xD2, 0xF5, 0x17, 0x39, 0x5B, 0x7D, 0x9F, 0x79, 0x19, 0x76,
    0x6C, 0xDE, 0x86, 0xBE, 0xF8, 0x00, 0x03, 0xFF, 0xFE, 0x02, 0x58, 0x00, 0x0E, 0x13, 0x81, 0x9A, 0x32, 0x40,
    0x00, 0x00, 0x00, 0x00, 0x00, 0x09, 0xF1, 0x48, 0x65, 0xD7, 0x7B, 0xDE, 0xAD, 0xBE, 0xF3, 0x3F, 0xC0, 0x40,
    0x80};
static const byte xU2[] = {
    0xA0, 0xF9, 0x15, 0x01, 0x02, 0x03, 0x04, 0x05, 0x05, 0x00, 0x63, 0xAA, 0xBB, 0xCC, 0x00};
static const byte xB1[] = {
    0xF0, 0xE9, 0xE2, 0xDB, 0xD4, 0xCD, 0xC6, 0xBF, 0xB8, 0xB1, 0xAA, 0xA3, 0x9C, 0x95, 0x8E, 0x87, 0x80, 0x79,
    0x72, 0x6B, 0x48, 0x14, 0x48, 0x7C, 0xB0, 0xE5, 0x19, 0x4D, 0x81, 0xB5, 0xEA, 0x1E, 0x52, 0x86, 0xBA, 0xEF,
    0x23, 0x57, 0x8B, 0x00};
static const byte xA2[] = {
    0x10, 0x20, 0x30, 0x40, 0x50, 0x60, 0xFC, 0x19, 0x3C, 0x18, 0x50, 0xE2, 0x45, 0x8D, 0x1D, 0xE1, 0xE5, 0xE8,
    0xC4, 0xC8, 0x01, 0x68};
static const byte xAB[] = {
    0xA0, 0xC3, 0xA8, 0x88, 0x31, 0x32, 0x33, 0x34, 0x35, 0x36, 0x37, 0x38, 0x39, 0x3A, 0x3B, 0x3C, 0x3D, 0x3E,
    0x3F, 0x40, 0x41, 0x80, 0x9E};
static const byte xWd[] = {
    0xA0, 0x00, 0x00, 0x00, 0xC3, 0x11, 0x22, 0xD8, 0x3C, 0x44, 0x55, 0x00, 0x66, 0x00, 0x00, 0x00, 0x77, 0x88};
static const byte xU2acn[] = {
    0xAB, 0x91, 0x50, 0x10, 0x20, 0x30, 0x40, 0x50, 0x60, 0x0C, 0x75, 0x57, 0x79, 0x80};
static const byte xA1[] = {
    0x00, 0x00, 0x00, 0x28, 0x33, 0x00, 0x00, 0x00, 0x06, 0x94, 0x04};

/* Cycle s1: --acn-v2 regions and 'size deduced' (encodings pinned in both modes: the wire is the same) */
static const byte xRg1[] = {0x03, 0x02, 0xAA, 0xBB, 0x31, 0x32, 0x33, 0x34, 0x35, 0x36};
static const byte xRg2[] = {0x26, 0x02, 0xAA, 0xBB, 0x31, 0x32, 0x33, 0x34, 0x35, 0x36};
static const byte xRg3[] = {0x10, 0x11, 0x22, 0x31, 0x32, 0x33, 0x34, 0x35, 0x36};
static const byte xRg4[] = {0xA0, 0x45, 0xAA, 0x31, 0x32, 0x33, 0x34, 0x35, 0x36};
static const byte xRg5[] = {0x5A, 0x11, 0x80, 0x31, 0x32, 0x33, 0x34, 0x35, 0x36};
static const byte xRg6[] = {0x26, 0x03, 0x02, 0xAA, 0xBB, 0x31, 0x32, 0x33, 0x34, 0x35, 0x36};
static const byte xRg7[] = {0x04, 0x01, 0x07, 0x08, 0x09, 0x31, 0x32, 0x33, 0x34, 0x35, 0x36};
static const byte xRg8[] = {0x03, 0x02, 0xAA, 0xBB};
static const byte xRg9[] = {0x00, 0x31, 0x32, 0x33, 0x34, 0x35, 0x36};
static const byte xRg10[] = {0x5A, 0x11, 0x22, 0x31, 0x32, 0x33, 0x34, 0x35, 0x36};
static const byte xRg11[] = {0xA2, 0x30, 0x06, 0x26, 0x46, 0x66, 0x86, 0xA6, 0xC0};
static const byte xDd1[] = {0xA0, 0x20, 0x40, 0x60, 0x80, 0xA0, 0xC0};
static const byte xDd2[] = {0x07, 0x41, 0x42, 0x43, 0x44, 0x45};
static const byte xDd3[] = {0x07, 0x48, 0x45, 0x4C, 0x4C, 0x4F};
static const byte xDd4[] = {0x07, 0x01, 0xBB, 0xBF, 0xC0, 0x80};
static const byte xDd5[] = {0x07, 0x01, 0x02, 0x03, 0x04, 0x05, 0x06, 0x7A, 0x7A, 0x7A};
static const byte xDd6[] = {0x42, 0x07, 0x41, 0x42};
/* cycle s2: x of the region contents at bit 88 (G1: 32 bits after the region start 56) / 96 (G0: from 64); FX: w at
   bit 32 after the 3-bit h and the 16-bit region */
static const byte xG1[] = {0xA1, 0xA2, 0xA3, 0xA4, 0xA5, 0xA6, 0x05, 0x11, 0xA0, 0x00, 0x00, 0xA5, 0x7E};
static const byte xG0[] = {0xA1, 0xA2, 0xA3, 0xA4, 0xA5, 0xA6, 0xA7, 0x05, 0x11, 0xA0, 0x00, 0x00, 0xA5, 0x7E};
static const byte xFX[] = {0xA2, 0x24, 0x40, 0x00, 0x7E};
/* GE: G1 with an embedded length (3 bits at 48): the region is bits 51..90 */
static const byte xGE[] = {0xA1, 0xA2, 0xA3, 0xA4, 0xA5, 0xA6, 0x42, 0x34, 0x00, 0x00, 0x14, 0xAF, 0xC0};
#define NB_G1 104L
#define NB_G0 112L
#define NB_FX 40L
#define NB_GE 99L
#define RG_GE 51, 91
#define RG_G1 56, 96
#define RG_G0 64, 104
#define NB_RG1 80L
#define NB_RG2 80L
#define NB_RG3 72L
#define NB_RG4 72L
#define NB_RG5 72L
#define NB_RG6 88L
#define NB_RG7 88L
#define NB_RG8 32L
#define NB_RG9 56L
#define NB_RG10 72L
#define NB_RG11 67L
#define NB_DD1 51L
#define NB_DD2 48L
#define NB_DD3 48L
#define NB_DD4 44L
#define NB_DD5 80L
#define NB_DD6 32L
/* streams written by hand (decode-only cases):
   Rg1 with a region of 3 octets around contents of 2 (n = 1): accepted, the region's last octet is skipped */
static const byte sRg1Long[] = {0x03, 0x01, 0xAA, 0xEE, 0x31, 0x32, 0x33, 0x34, 0x35, 0x36};
#ifndef FETCH_LEGACY
/* Rg1 whose contents fail inside the region (n = 5 > 2) */
static const byte sRg1Bad[] = {0x03, 0x05, 0xAA, 0xBB, 0x31, 0x32, 0x33, 0x34, 0x35, 0x36};
/* Rg3 whose region (8 bits) ends before the contents (16 bits) */
static const byte sRg3Bad[] = {0x08, 0x11, 0x31, 0x32, 0x33, 0x34, 0x35, 0x36};
/* Rg2 / Rg4 / Rg6 with their contents made to fail (s1_values) */
static byte sRg2Bad[sizeof xRg2], sRg4Bad[sizeof xRg4], sRg6Bad[sizeof xRg6];
#endif
/* the regions: [first bit, end bit) */
#define RG_U2_P 7, 63
#define RG_U2_Q 70, 107
#define RG_A1 37, 85
#define RG_RG1 8, 32
#define RG_RG2 8, 32
#define RG_RG3 8, 24
#define RG_RG4 6, 24
#define RG_RG5 8, 24
#define RG_RG6 8, 40
#define RG_RG7 8, 40
#define RG_RG8 8, 32
#define RG_RG9 8, 8
#define RG_RG11 3, 19
static Rg1 rg1, rg1Long;
static Rg2 rg2;
static Rg3 rg3;
static Rg4 rg4;
static Rg5 rg5;
static Rg6 rg6;
static Rg7 rg7;
static Rg8 rg8;
static Rg9 rg9;
static Rg10 rg10;
static Rg11 rg11;
static Dd1 dd1;
static Dd2 dd2;
static Dd3 dd3;
static Dd4 dd4;
static Dd5 dd5;
static Dd6 dd6;
static G1 g1;
static G0 g0;
static FX fx;
static GE ge;

static void s1_values(void)
{
    static const byte tl[6] = {0x31, 0x32, 0x33, 0x34, 0x35, 0x36};
    rg1.payload.s.nCount = 2;
    rg1.payload.s.arr[0] = 0xAA;
    rg1.payload.s.arr[1] = 0xBB;
    memcpy(rg1.tail.arr, tl, 6);
    rg1Long = rg1;
    rg1Long.payload.s.nCount = 1;
    rg1Long.payload.s.arr[1] = 0;
    rg2.h = 9;
    rg2.payload = rg1.payload;
    memcpy(rg2.tail.arr, tl, 6);
    rg3.q.c = 0x11;
    rg3.q.d = 0x22;
    memcpy(rg3.tail.arr, tl, 6);
    rg4.f = TRUE;
    rg4.q.c = 0x11;
    rg4.q.s.nCount = 1;
    rg4.q.s.arr[0] = 0xAA;
    memcpy(rg4.tail.arr, tl, 6);
    rg5.h = 0x5A;
    rg5.payload.a = 0x11;
    rg5.payload.b = TRUE;
    memcpy(rg5.tail.arr, tl, 6);
    rg6.h = 9;
    rg6.payload.nest = rg1.payload;
    memcpy(rg6.tail.arr, tl, 6);
    rg7.payload.a = 1;
    rg7.payload.items.nCount = 3;
    rg7.payload.items.arr[0] = 7;
    rg7.payload.items.arr[1] = 8;
    rg7.payload.items.arr[2] = 9;
    memcpy(rg7.tail.arr, tl, 6);
    rg8.payload = rg1.payload;
    rg9.payload.s.nCount = 0;
    memcpy(rg9.tail.arr, tl, 6);
    rg10.h = 0x5A;
    rg10.payload.c = 0x11;
    rg10.payload.d = 0x22;
    memcpy(rg10.tail.arr, tl, 6);
    rg11.h = 5;
    rg11.payload.a = 0x11;
    rg11.payload.b = TRUE;
    memcpy(rg11.tail.arr, tl, 6);
    dd1.a = 5;
    dd1.items.nCount = 6;
    for (int i = 0; i < 6; i++)
        dd1.items.arr[i] = (asn1SccUint)(i + 1);
    dd2.a = 7;
    dd2.o.nCount = 5;
    memcpy(dd2.o.arr, "ABCDE", 5);
    dd3.a = 7;
    strcpy(dd3.t, "HELLO");
    dd4.a = 7;
    dd4.v.nCount = 2;
    dd4.v.arr[0].c = 1;
    dd4.v.arr[0].s.nCount = 2;
    dd4.v.arr[0].s.arr[0] = 0xEE;
    dd4.v.arr[0].s.arr[1] = 0xFF;
    dd4.v.arr[1].c = 2;
    dd4.v.arr[1].s.nCount = 0;
    dd5.a = 7;
    dd5.items.nCount = 2;
    dd5.items.arr[0] = 0x010203;
    dd5.items.arr[1] = 0x040506;
    memcpy(dd5.z.arr, "zzz", 3);
    dd6.x = 0x42;
    dd6.c.a = 7;
    dd6.c.o.nCount = 2;
    memcpy(dd6.c.o.arr, "AB", 2);
    memcpy(g1.h.arr, "\xA1\xA2\xA3\xA4\xA5\xA6", 6);
    g1.payload.c = 0x11;
    g1.payload.d = 5;
    g1.payload.x = 0xA5;
    g1.z = 0x7E;
    memcpy(g0.h.arr, "\xA1\xA2\xA3\xA4\xA5\xA6\xA7", 7);
    g0.payload = g1.payload;
    g0.z = 0x7E;
    memcpy(ge.h.arr, g1.h.arr, 6);
    ge.payload = g1.payload;
    ge.z = 0x7E;
    fx.h = 5;
    fx.payload.c = 0x11;
    fx.payload.d = 0x22;
    fx.w = 0x7E;
#ifndef FETCH_LEGACY
    /* Rg2 / Rg6: the length octet of Kv set to 5 (> 2); Rg4: the embedded length set to 10 bits, the minimum of Ki,
       so the contents (18 bits) end past the region */
    memcpy(sRg2Bad, xRg2, sizeof sRg2Bad);
    sRg2Bad[1] = 0x05;
    memcpy(sRg6Bad, xRg6, sizeof sRg6Bad);
    sRg6Bad[2] = 0x05;
    memcpy(sRg4Bad, xRg4, sizeof sRg4Bad);
    sRg4Bad[0] = (byte)(sRg4Bad[0] & 0x83);
#endif
}

#ifdef FETCH_LEGACY
#define V2_ONLY(...)
#else
#define V2_ONLY(...) __VA_ARGS__,
#endif
#define RG(T, v, x, nb, ...) {#T " ACN", e_##T##_ACN, d_##T##_ACN, q_##T, &v, sizeof v, X(x), nb, SCHED_ALL, NULL, 0, NULL, \
                              MODEL_REGION, {__VA_ARGS__}, 1, 0, 0}
#define S1_CASES                                                                                                      \
    RG(Rg1, rg1, xRg1, NB_RG1, {RG_RG1}),                                                                             \
    RG(Rg2, rg2, xRg2, NB_RG2, {RG_RG2}),                                                                             \
    RG(Rg3, rg3, xRg3, NB_RG3, {RG_RG3}),                                                                             \
    RG(Rg4, rg4, xRg4, NB_RG4, {RG_RG4}),                                                                             \
    RG(Rg5, rg5, xRg5, NB_RG5, {RG_RG5}),                                                                             \
    RG(Rg6, rg6, xRg6, NB_RG6, {RG_RG6}),                                                                             \
    RG(Rg7, rg7, xRg7, NB_RG7, {RG_RG7}),                                                                             \
    RG(Rg8, rg8, xRg8, NB_RG8, {RG_RG8}),                                                                             \
    RG(Rg9, rg9, xRg9, NB_RG9, {RG_RG9}),                                                                             \
    {"Rg10 ACN", e_Rg10_ACN, d_Rg10_ACN, q_Rg10, &rg10, sizeof rg10, X(xRg10), NB_RG10, SCHED_ALL, NULL, 0, NULL,     \
     PLAIN},                                                                                                          \
    RG(Rg11, rg11, xRg11, NB_RG11, {RG_RG11}),                                                                        \
    {"Rg1 ACN, region longer than its contents", NULL, d_Rg1_ACN, q_Rg1, &rg1Long, sizeof rg1Long, X(sRg1Long), 80L, \
     SCHED_ALL, NULL, 0, NULL, MODEL_REGION, {{RG_RG1}}, 1, 0, 1},                                                     \
    V2_ONLY({"Rg1 ACN, contents fail", NULL, d_Rg1_ACN, q_Rg1, NULL, sizeof(Rg1), X(sRg1Bad), 0L, SCHED_ALL, NULL, 0,  \
             NULL, MODEL_REGION, {{RG_RG1}}, 1, 0, 1})                                                                  \
    V2_ONLY({"Rg2 ACN, contents fail", NULL, d_Rg2_ACN, q_Rg2, NULL, sizeof(Rg2), X(sRg2Bad), 0L, SCHED_ALL, NULL, 0,  \
             NULL, MODEL_REGION, {{RG_RG2}}, 1, 0, 1})                                                                  \
    V2_ONLY({"Rg3 ACN, contents fail", NULL, d_Rg3_ACN, q_Rg3, NULL, sizeof(Rg3), X(sRg3Bad), 0L, SCHED_ALL, NULL, 0,  \
             NULL, MODEL_REGION, {{8, 16}}, 1, 0, 1})                                                                   \
    V2_ONLY({"Rg4 ACN, contents fail", NULL, d_Rg4_ACN, q_Rg4, NULL, sizeof(Rg4), X(sRg4Bad), 0L, SCHED_ALL, NULL, 0,  \
             NULL, MODEL_REGION, {{6, 16}}, 1, 0, 1})                                                                   \
    V2_ONLY({"Rg6 ACN, inner contents fail", NULL, d_Rg6_ACN, q_Rg6, NULL, sizeof(Rg6), X(sRg6Bad), 0L, SCHED_ALL,    \
             NULL, 0, NULL, MODEL_REGION, {{RG_RG6}}, 1, 0, 1})                                                         \
    {"Dd1 ACN", e_Dd1_ACN, d_Dd1_ACN, q_Dd1, &dd1, sizeof dd1, X(xDd1), NB_DD1, SCHED_ALL, NULL, 0, NULL,             \
     MODEL_DEDUCED, {{0, 0}}, 0, 3, 0},                                                                               \
    {"Dd2 ACN", e_Dd2_ACN, d_Dd2_ACN, q_Dd2, &dd2, sizeof dd2, X(xDd2), NB_DD2, SCHED_ALL, NULL, 0, NULL,             \
     MODEL_DEDUCED, {{0, 0}}, 0, 8, 0},                                                                               \
    {"Dd3 ACN", e_Dd3_ACN, d_Dd3_ACN, q_Dd3, &dd3, sizeof dd3, X(xDd3), NB_DD3, SCHED_ALL, NULL, 0, NULL,             \
     MODEL_DEDUCED, {{0, 0}}, 0, 8, 0},                                                                               \
    {"Dd4 ACN", e_Dd4_ACN, d_Dd4_ACN, q_Dd4, &dd4, sizeof dd4, X(xDd4), NB_DD4, SCHED_ALL, NULL, 0, NULL,             \
     MODEL_DEDUCED, {{0, 0}}, 0, 8, 0},                                                                               \
    {"Dd5 ACN", e_Dd5_ACN, d_Dd5_ACN, q_Dd5, &dd5, sizeof dd5, X(xDd5), NB_DD5, SCHED_ALL, NULL, 0, NULL,             \
     MODEL_DEDUCED, {{0, 0}}, 0, 8, 0},                                                                               \
    {"Dd6 ACN", e_Dd6_ACN, d_Dd6_ACN, q_Dd6, &dd6, sizeof dd6, X(xDd6), NB_DD6, SCHED_ALL, NULL, 0, NULL,             \
     MODEL_DEDUCED, {{0, 0}}, 0, 16, 0},                                                                              \
    RG(G1, g1, xG1, NB_G1, {RG_G1}),                                                                                  \
    RG(G0, g0, xG0, NB_G0, {RG_G0}),                                                                                  \
    RG(GE, ge, xGE, NB_GE, {RG_GE}),                                                                                  \
    {"FX ACN", e_FX_ACN, d_FX_ACN, q_FX, &fx, sizeof fx, X(xFX), NB_FX, SCHED_ALL, NULL, 0, NULL, PLAIN}

#define F1_LEN 16500
static byte xF1[F1_LEN + 2];
static const long f1Cuts[] = {0, 1, 2, 3, 15, 16, 17, 1000, 16383, 16384, 16385, 16386, 16387, 16388, 16400,
                              F1_LEN, F1_LEN + 1};

#define X(a) a, (long)sizeof(a)
/* the lengths of the encodings in bits */
#define NB_U1 433L
#define NB_U2 115L
#define NB_B1 313L
#define NB_A2 174L
#define NB_AB 184L
#define NB_WD 144L
#define NB_U2ACN 107L
#define NB_A1 87L

int main(void)
{
    static U1 u1;
    static U2 u2;
    static B1 b1;
    static F1 f1;
    static A2 a2;
    static AB ab;
    static Wd wd;
    static A1 a1;
    static M1 m1;
    static const byte bytes9[] = {0x01, 0x02, 0x03, 0x04, 0x05};

    u1.a = 377;
    u1.b.nCount = 13;
    for (int i = 0; i < 13; i++)
        u1.b.arr[i] = (byte)(0x11 * i + 3);
    u1.c = TRUE;
    strcpy(u1.d, "Hello!Wo");
    u1.e.nCount = 4;
    u1.e.arr[0] = 1;
    u1.e.arr[1] = 65535;
    u1.e.arr[2] = 300;
    u1.e.arr[3] = 7;
    u1.r = -3.140625;
    u1.u = -123456789;
    u1.exist.o = 1;
    u1.o = 11;
    u1.bs.nCount = 27;
    u1.bs.arr[0] = 0xDE;
    u1.bs.arr[1] = 0xAD;
    u1.bs.arr[2] = 0xBE;
    u1.bs.arr[3] = 0xE0;
    u1.k = blue;
    u1.p.kind = s_PRESENT;
    u1.p.u.s.nCount = 3;
    memcpy(u1.p.u.s.arr, "\x7F\x80\x81", 3);

    u2.h = 5;
    u2.p.x = 200;
    u2.p.y = TRUE;
    u2.p.s.nCount = 5;
    memcpy(u2.p.s.arr, bytes9, 5);
    u2.q.x = 3;
    u2.q.y = FALSE;
    u2.q.s.nCount = 3;
    memcpy(u2.q.s.arr, "\xAA\xBB\xCC", 3);

    for (int i = 0; i < 20; i++)
        b1.big.arr[i] = (byte)(0xF0 - 7 * i);
    b1.v.nCount = 18;
    for (int i = 0; i < 18; i++)
        b1.v.arr[i] = (byte)(13 * i + 5);
    b1.t = 6;

    f1.nCount = F1_LEN;
    /* the two fragments have different patterns (a decoder that fills the second with octets of the first fails) */
    for (int i = 0; i < F1_LEN; i++)
        f1.arr[i] = i < 16384 ? (byte)(i * 7 + 1) : (byte)(0xC3 ^ (i * 11));
    /* uPER fragmentation: one fragment of 16K octets (C1), then the length of the rest (116 = 0x74) */
    xF1[0] = 0xC1;
    for (int i = 0; i < 16384; i++)
        xF1[1 + i] = (byte)(i * 7 + 1);
    xF1[16385] = 0x74;
    for (int i = 16384; i < F1_LEN; i++)
        xF1[2 + i] = (byte)(0xC3 ^ (i * 11));

    memcpy(a2.f.arr, "\x10\x20\x30\x40\x50\x60", 6);
    a2.g = -999;
    strcpy(a2.s, "ABCDEFG");
    strcpy(a2.t, "xyz12");
    a2.w = 0x5A;

    ab.a = 5;
    ab.x = 0xC3;
    ab.b = 0x15;
    ab.y.nCount = 17;
    for (int i = 0; i < 17; i++)
        ab.y.arr[i] = (byte)(0x31 + i);
    ab.c = 2;
    ab.z = 0x9E;

    wd.a = 5;
    wd.x = 0xC3;
    wd.y = 0x11;
    wd.z = 0x22;
    wd.k = 0x1B;
    wd.m = 0x3C;
    wd.n = 0x44;
    wd.o = 0x55;
    wd.p = 0x66;
    wd.q = 0x77;
    wd.r = 0x88;

    m1.a = 5;
    m1.x = 0xC3;
    m1.y = 0x3C;
    memcpy(m1.s.arr, "\x01\x02\x03\x04\x05\x06\x07\x08\x09\x0A", 10);

    a1.b = 5;
    a1.payload.c = 3;
    a1.payload.x = TRUE;
    a1.payload.y = 0xA5;
    a1.z = 2;

    s1_values();

    {
        const Case cases[] = {
            {"U1 uPER", e_U1, d_U1, q_U1, &u1, sizeof u1, X(xU1), NB_U1, SCHED_ALL, NULL, 0, x_U1, PLAIN},
            {"U1 ACN", e_U1_ACN, d_U1_ACN, q_U1, &u1, sizeof u1, X(xU1) /* the ACN default encoding is the uPER one */, NB_U1, SCHED_ALL, NULL, 0, x_U1, PLAIN},
            {"U2 uPER", e_U2, d_U2, q_U2, &u2, sizeof u2, X(xU2), NB_U2, SCHED_ALL, NULL, 0, NULL, PLAIN},
            {"B1 uPER", e_B1, d_B1, q_B1, &b1, sizeof b1, X(xB1), NB_B1, SCHED_ALL, NULL, 0, NULL, PLAIN},
            {"B1 ACN", e_B1_ACN, d_B1_ACN, q_B1, &b1, sizeof b1, X(xB1), NB_B1, SCHED_ALL, NULL, 0, NULL, PLAIN},
            {"F1 uPER", e_F1, d_F1, q_F1, &f1, sizeof f1, X(xF1), (F1_LEN + 2) * 8L, SCHED_ALL, f1Cuts,
             (int)(sizeof f1Cuts / sizeof f1Cuts[0]), NULL, PLAIN},
            {"A2 ACN", e_A2_ACN, d_A2_ACN, q_A2, &a2, sizeof a2, X(xA2), NB_A2, SCHED_ALL, NULL, 0, NULL, PLAIN},
            {"AB ACN", e_AB_ACN, d_AB_ACN, q_AB, &ab, sizeof ab, X(xAB), NB_AB, SCHED_ALL, NULL, 0, NULL, PLAIN},
            {"Wd ACN", e_Wd_ACN, d_Wd_ACN, q_Wd, &wd, sizeof wd, X(xWd), NB_WD, SCHED_ALL, NULL, 0, NULL, PLAIN},
            /* --acn-v2: two embedded regions (OCTET bits 3..58, BIT bits 63..95), a region with a size field */
            {"U2 ACN", e_U2_ACN, d_U2_ACN, q_U2, &u2, sizeof u2, X(xU2acn), NB_U2ACN, SCHED_ALL, NULL, 0, NULL,
             MODEL_REGION, {{RG_U2_P}, {RG_U2_Q}}, 2, 0, 0},
            {"A1 ACN", e_A1_ACN, d_A1_ACN, q_A1, &a1, sizeof a1, X(xA1), NB_A1, SCHED_ALL, NULL, 0, NULL,
             MODEL_REGION, {{RG_A1}}, 1, 0, 0},
            S1_CASES};
        for (size_t i = 0; i < sizeof cases / sizeof cases[0]; i++)
            run(&cases[i]);
    }
    run_two_messages(&m1, &wd);
    if (nFailures) {
        printf("036 fetch decode: %d checks failed in %d rows\n", nFailures, nRowFailures);
        return 1;
    }
    printf("036 fetch decode OK\n");
    return 0;
}
