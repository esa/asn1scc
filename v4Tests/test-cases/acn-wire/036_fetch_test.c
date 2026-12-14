/* Checks of 036.asn1 / 036.acn (run by v4Tests/scripts/runWireTests.sh): decoding through a real fetch callback
   (C, built with -DASN1SCC_STREAMING, ASan / UBSan, legacy and --acn-v2, with and without NDEBUG). The shapes that
   decode under fetch today: uPER and the ACN default encoding of every primitive class, CHOICE, ENUMERATED, OPTIONAL,
   SEQUENCE OF, REAL, CONTAINING (uPER), uPER fragmentation, a long OCTET STRING at a byte boundary, the ACN fixed
   size / twos-complement / external size field / null-terminated ASCII encodings, align-to-next byte, and
   align-to-next word / dword with chunks of 4, 8 and 16 octets. The ACN CONTAINING types (U2, A1) are checked in
   legacy builds only (-DFETCH_LEGACY).

   The application side of the stream, as the RTL expects it: the first chunk is copied into the chunk buffer before
   the decode; fetchData refills the same buffer in place with the next chunk and sets count; count = 0 means "no more
   data" and stays 0 on any later call. The chunk buffer is malloc'ed with its exact size (ASan sees a read past it)
   and the bytes past count are 0xA5 (a read of stale bytes changes the value).

   For each type:
   1. the plain encoding (no callback) is pinned byte by byte, and its length in bits;
   2. the full encoding, every chunk schedule (fixed chunks of 1..16 octets, a chunk of all the data, two irregular
      schedules whose chunks are shorter than the buffer; word / dword alignment: chunks of 4, 8, 16), once as the
      whole stream and once followed by sentinel octets: the fetch decode returns TRUE with error code 0, the value
      equals the source value (REAL exactly) and the plain decode, it stops at the pinned end bit, and the callback is
      called exactly once per chunk end the decode reaches (when the message ends exactly at a chunk end this
      includes one call after its last octet, which returns count = 0 or the sentinel octets), never after
      count = 0;
   3. every truncation (cut < length; F1: a list of cuts), every schedule: the plain decode of the cut is FALSE with
      an error code != 0, and the fetch decode is FALSE with the same error code at the same position, after it
      consumed every octet of the cut (one call per chunk end, the last one returns count = 0). Word / dword
      alignment (Wd): result, error code, position and calls per cut as in the table wdRows. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "036.h"

static int nFailures = 0;
static int nRowFailures = 0;
static const char* curName = "";
static long curCut = 0;
static const char* curSched = "";

#define CHECK(c)                                                                                       \
    do {                                                                                               \
        if (!(c)) {                                                                                    \
            if (nFailures < 80)                                                                        \
                printf("%s:%d: %s, cut %ld, chunks %s: check failed: %s\n", __FILE__, __LINE__, curName, \
                       curCut, curSched, #c);                                                          \
            nFailures++;                                                                               \
            rowOk = 0;                                                                                 \
        }                                                                                              \
    } while (0)

/* the application side of a fetch stream */
typedef struct {
    const byte* data; /* the stream */
    long len;
    long pos;         /* octets handed out so far */
    byte* chunk;      /* the attached chunk buffer and its size */
    long cap;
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
        pBitStrm->count = 0;
        return;
    }
    memset(s->chunk, 0xA5, (size_t)s->cap);
    memcpy(s->chunk, s->data + s->pos, (size_t)n);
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
                  c16[] = {16}, cIrr1[] = {3, 1, 5, 2, 8, 4, 7, 6}, cIrr2[] = {5, 16, 1, 9, 2, 13, 11};
static long cWhole[1];

static const Sched allScheds[] = {
    {"1", c1, 1, 1},       {"2", c2, 1, 2},       {"3", c3, 1, 3},       {"4", c4, 1, 4},
    {"5", c5, 1, 5},       {"6", c6, 1, 6},       {"7", c7, 1, 7},       {"8", c8, 1, 8},
    {"9", c9, 1, 9},       {"10", c10, 1, 10},    {"11", c11, 1, 11},    {"12", c12, 1, 12},
    {"13", c13, 1, 13},    {"14", c14, 1, 14},    {"15", c15, 1, 15},    {"16", c16, 1, 16},
    {"whole", cWhole, 1, 0}, {"3,1,5,2,8,4,7,6 (buffer 8)", cIrr1, 8, 8},
    {"5,16,1,9,2,13,11 (buffer 16)", cIrr2, 7, 16}};
static const Sched wordScheds[] = {{"4", c4, 1, 4}, {"8", c8, 1, 8}, {"16", c16, 1, 16}};

enum { SCHED_ALL, SCHED_WORD };

typedef struct {
    const char* name;
    enc_t enc;
    dec_t dec;
    eq_t eq;
    const void* val;
    size_t size;
    const byte* expect; /* the encoding */
    long nExpect;
    long nBits; /* its length in bits: where encoder and decoder stop */
    int scheds;
    const long* cuts; /* NULL: every cut */
    int nCuts;
    eq_t exact; /* NULL, or an exact comparison of what Equal compares with a tolerance (REAL) */
} Case;

/* Wd (word / dword alignment, chunks of 4, 8, 16), every cut, as the RTL behaves: the alignment moves in one step, so
   a boundary past the data is not reached and makes no call (cuts 2, 3, 14, 15); an alignment that starts exactly at
   the end of the data asks once more after count = 0 (cuts 1, 8, 11, 13), and where it then stays at the end of the
   data (cuts 1, 11, 13) the next read fails with its own code, at the end of the data, instead of the alignment's. */
typedef struct {
    int fetches[3]; /* chunks of 4, 8, 16 */
    int afterEnd;
    int ended;
    int err;    /* 0: the plain decode's code */
    long endBit; /* -1: the plain decode's end bit */
} WdRow;
static const WdRow wdRows[18] = {
    /*  0 */ {{0, 0, 0}, 0, 0, 0, -1},
    /*  1 */ {{2, 2, 2}, 1, 1, ERR_ACN_DECODE_WD_X, 8},
    /*  2 */ {{0, 0, 0}, 0, 0, 0, -1},
    /*  3 */ {{0, 0, 0}, 0, 0, 0, -1},
    /*  4 */ {{1, 1, 1}, 0, 1, 0, -1},
    /*  5 */ {{2, 1, 1}, 0, 1, 0, -1},
    /*  6 */ {{2, 1, 1}, 0, 1, 0, -1},
    /*  7 */ {{2, 1, 1}, 0, 1, 0, -1},
    /*  8 */ {{3, 2, 2}, 1, 1, 0, -1},
    /*  9 */ {{3, 2, 1}, 0, 1, 0, -1},
    /* 10 */ {{3, 2, 1}, 0, 1, 0, -1},
    /* 11 */ {{4, 3, 2}, 1, 1, ERR_ACN_DECODE_WD_P, 88},
    /* 12 */ {{3, 2, 1}, 0, 1, 0, -1},
    /* 13 */ {{5, 3, 2}, 1, 1, ERR_ACN_DECODE_WD_Q, 104},
    /* 14 */ {{3, 1, 0}, 0, 0, 0, -1},
    /* 15 */ {{3, 1, 0}, 0, 0, 0, -1},
    /* 16 */ {{4, 2, 1}, 0, 1, 0, -1},
    /* 17 */ {{5, 3, 2}, 0, 1, 0, -1}};

#define N_SENTINEL 8
static byte whole[16600 + N_SENTINEL];

/* one decode through the fetch callback; returns the absolute end bit */
static long fetch_decode(const Case* tc, const Sched* sc, const byte* data, long len, void* v, flag* ret, int* err,
                         Src* s)
{
    BitStream bs;
    long cap = sc->cap ? sc->cap : (len ? len : 1);
    long n0;
    memset(s, 0, sizeof *s);
    s->data = data;
    s->len = len;
    s->cap = cap;
    s->lens = sc->lens;
    s->nLens = sc->nLens;
    s->chunk = (byte*)malloc((size_t)cap);
    memset(s->chunk, 0xA5, (size_t)cap);
    n0 = next_len(s);
    memcpy(s->chunk, data, (size_t)n0);
    s->pos = n0;
    BitStream_AttachBuffer2(&bs, s->chunk, n0, NULL, s);
    memset(v, 0, tc->size);
    *err = 0;
    *ret = tc->dec(v, &bs, err);
    free(s->chunk);
    s->chunk = NULL;
    return (s->pos - bs.count) * 8L + bs.currentByte * 8L + bs.currentBit;
}

static void run(const Case* tc)
{
    BitStream bs;
    int err = 0, rowOk = 1;
    long n, cut;
    const Sched* scheds = tc->scheds == SCHED_WORD ? wordScheds : allScheds;
    int nScheds = tc->scheds == SCHED_WORD ? (int)(sizeof wordScheds / sizeof wordScheds[0])
                                           : (int)(sizeof allScheds / sizeof allScheds[0]);
    void* v0 = malloc(tc->size);
    void* v1 = malloc(tc->size);
    int rowsBefore = nRowFailures;
    long nRows = 0;
    curName = tc->name;
    curCut = -1;
    curSched = "none";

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
    /* sentinel octets after the message, for the rows where more data follows it in the stream */
    memset(whole + n, 0x5A, N_SENTINEL);

    /* ci = -2: the full message followed by sentinel octets; -1: the full message; then the cuts */
    for (int ci = -2; ci < (tc->cuts ? tc->nCuts : (int)n + 1); ci++) {
        byte* copy;
        flag r0;
        int e0 = 0;
        long p0;
        long len = ci == -2 ? n + N_SENTINEL : (ci == -1 ? n : (tc->cuts ? tc->cuts[ci] : ci));
        cut = ci == -2 ? n : len;
        if (ci >= 0 && cut >= n)
            continue;
        curCut = ci == -2 ? -2 : cut;
        curSched = "none";
        copy = (byte*)malloc((size_t)(len ? len : 1));
        memcpy(copy, whole, (size_t)len);

        /* the plain decode of the same octets */
        rowOk = 1;
        BitStream_AttachBuffer(&bs, copy, len);
        memset(v0, 0, tc->size);
        r0 = tc->dec(v0, &bs, &e0);
        p0 = bs.currentByte * 8L + bs.currentBit;
        if (cut == n) {
            CHECK(r0 && e0 == 0);
            CHECK(p0 == tc->nBits);
            CHECK(r0 && tc->eq(v0, tc->val));
            CHECK(tc->exact == NULL || tc->exact(v0, tc->val));
        } else {
            CHECK(!r0 && e0 != 0);
        }
        if (!rowOk)
            nRowFailures++;

        for (int si = 0; si < nScheds; si++) {
            Src s;
            flag r1;
            int e1;
            long p1;
            const Sched* sc = &scheds[si];
            if (sc->lens == cWhole)
                cWhole[0] = len; /* a chunk of all the data */
            curSched = sc->name;
            rowOk = 1;
            nRows++;
            p1 = fetch_decode(tc, sc, copy, len, v1, &r1, &e1, &s);
            CHECK(s.badCall == 0);
            if (cut == n) {
                /* the decode stops at the end of the message; when the message ends exactly at the end of a chunk
                   the next chunk is fetched (count = 0 when no data follows, the sentinel octets otherwise) */
                CHECK(s.afterEnd == 0);
                CHECK(r1 && e1 == 0);
                CHECK(r1 && tc->eq(v1, tc->val));
                CHECK(r1 && tc->eq(v1, v0));
                CHECK(tc->exact == NULL || tc->exact(v1, tc->val));
                CHECK(p1 == tc->nBits);
                CHECK(s.fetches == expected_fetches(sc->lens, sc->nLens, len, p0 / 8));
                CHECK(s.ended == (p0 / 8 == len));
            } else if (tc->scheds == SCHED_ALL) {
                CHECK(!r1 && e1 != 0);
                CHECK(e1 == e0);
                CHECK(p1 == p0);
                CHECK(s.afterEnd == 0);
                CHECK(s.fetches == expected_fetches(sc->lens, sc->nLens, cut, cut));
                CHECK(s.ended == (cut > 0));
            } else {
                const WdRow* w = &wdRows[cut];
                CHECK(cut < (long)(sizeof wdRows / sizeof wdRows[0]));
                CHECK(!r1 && e1 != 0);
                CHECK(e1 == (w->err ? w->err : e0));
                CHECK(p1 == (w->endBit >= 0 ? w->endBit : p0));
                CHECK(s.afterEnd == w->afterEnd);
                CHECK(s.fetches == w->fetches[si]);
                CHECK(s.ended == w->ended);
            }
            if (!rowOk)
                nRowFailures++;
        }
        free(copy);
    }
    printf("%-24s %5ld octets, %6ld fetch decodes, %d rows failed\n", tc->name, n, nRows, nRowFailures - rowsBefore);
    free(v0);
    free(v1);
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
#ifdef FETCH_LEGACY
ENC(U2, U2_ACN) DEC(U2, U2_ACN)
ENC(A1, A1_ACN) DEC(A1, A1_ACN) EQ(A1)
#endif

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
#ifdef FETCH_LEGACY
static const byte xU2acn[] = {
    0xAB, 0x91, 0x50, 0x10, 0x20, 0x30, 0x40, 0x50, 0x60, 0x0C, 0x75, 0x57, 0x79, 0x80};
static const byte xA1[] = {
    0x00, 0x00, 0x00, 0x28, 0x33, 0x00, 0x00, 0x00, 0x06, 0x94, 0x04};
#endif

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

    {
        const Case cases[] = {
            {"U1 uPER", e_U1, d_U1, q_U1, &u1, sizeof u1, X(xU1), NB_U1, SCHED_ALL, NULL, 0, x_U1},
            {"U1 ACN", e_U1_ACN, d_U1_ACN, q_U1, &u1, sizeof u1, X(xU1) /* the ACN default encoding is the uPER one */, NB_U1, SCHED_ALL, NULL, 0, x_U1},
            {"U2 uPER", e_U2, d_U2, q_U2, &u2, sizeof u2, X(xU2), NB_U2, SCHED_ALL, NULL, 0, NULL},
            {"B1 uPER", e_B1, d_B1, q_B1, &b1, sizeof b1, X(xB1), NB_B1, SCHED_ALL, NULL, 0, NULL},
            {"B1 ACN", e_B1_ACN, d_B1_ACN, q_B1, &b1, sizeof b1, X(xB1), NB_B1, SCHED_ALL, NULL, 0, NULL},
            {"F1 uPER", e_F1, d_F1, q_F1, &f1, sizeof f1, X(xF1), (F1_LEN + 2) * 8L, SCHED_ALL, f1Cuts,
             (int)(sizeof f1Cuts / sizeof f1Cuts[0]), NULL},
            {"A2 ACN", e_A2_ACN, d_A2_ACN, q_A2, &a2, sizeof a2, X(xA2), NB_A2, SCHED_ALL, NULL, 0, NULL},
            {"AB ACN", e_AB_ACN, d_AB_ACN, q_AB, &ab, sizeof ab, X(xAB), NB_AB, SCHED_ALL, NULL, 0, NULL},
            {"Wd ACN", e_Wd_ACN, d_Wd_ACN, q_Wd, &wd, sizeof wd, X(xWd), NB_WD, SCHED_WORD, NULL, 0, NULL},
#ifdef FETCH_LEGACY
            {"U2 ACN (legacy)", e_U2_ACN, d_U2_ACN, q_U2, &u2, sizeof u2, X(xU2acn), NB_U2ACN, SCHED_ALL, NULL, 0, NULL},
#endif
        };
        for (size_t i = 0; i < sizeof cases / sizeof cases[0]; i++)
            run(&cases[i]);
#ifdef FETCH_LEGACY
        {
            static A1 a1;
            const Case c = {"A1 ACN (legacy)", e_A1_ACN, d_A1_ACN, q_A1, &a1, sizeof a1, X(xA1), NB_A1, SCHED_ALL, NULL, 0, NULL};
            a1.b = 5;
            a1.payload.c = 3;
            a1.payload.x = TRUE;
            a1.payload.y = 0xA5;
            a1.z = 2;
            run(&c);
        }
#endif
    }
    if (nFailures) {
        printf("036 fetch decode: %d checks failed in %d rows\n", nFailures, nRowFailures);
        return 1;
    }
    printf("036 fetch decode OK\n");
    return 0;
}
