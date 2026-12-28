/* Issue 414 (cycle s3; run by v4Tests/scripts/runWireTests.sh, -DASN1SCC_STREAMING, ASan / UBSan, with and without
   NDEBUG, legacy and --acn-v2 (-DFETCH_V2)): termination patterns decoded through a fetch callback.

   Streams: for each type of 039s.asn1, streams built bit by bit (random field before the list, random items biased to
   the octets of the pattern, then the whole pattern, a damaged prefix of it or nothing, the field after the list,
   random octets; some cut short) or, for Two / SqAl / SqR, encodings of random values (some damaged or cut short).
   Each stream is decoded once from one buffer without callback (the plain decode, the reference) and then through
   the fetch callback with every chunk size 1..CHUNKS and random chunk sizes, by a callback that refills its buffer in
   place and by one that replaces it with a new buffer of the chunk's size (old one freed).
   Oracle for every row: same result as the plain decode; TRUE: same value, same end bit, the callback called once
   per chunk end up to the end bit (fixed chunk sizes), and the stream back on the callback's buffer (a TRUE decode
   never ends in the look-ahead copy); FALSE: same error code. The callback checks that it always gets the stream on
   its own buffer, at its end. Exceptions: patterns longer than the look-ahead window from where they are checked
   (U3Max16: 16 octets after 3 bits, Over17: 17 octets) are refused with a callback: FALSE with the type's code. --acn-v2
   regions (SqR, SqR4, fetch suspended inside): a region crossing a chunk end gives FALSE, every other decode is the plain
   one (the copies of the look-ahead keep the chunk ends).
   Also: two messages on one stream with BitStream_StartMessage (alignment counted from the second message's start
   after a pattern), and pinned encodings. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "039s.h"

#ifndef CHUNKS
#define CHUNKS 20
#endif
#ifndef STREAMS
#define STREAMS 400
#endif

static long failures = 0;
static long rowsTrue = 0;
static long rowsFalse = 0;
#define FAIL(...)                                                                                                      \
    do {                                                                                                               \
        if (failures < 30)                                                                                             \
            printf(__VA_ARGS__);                                                                                       \
        failures++;                                                                                                    \
    } while (0)

/* ---------------------------------------------------------------- the callback */
typedef struct {
    const byte* data;
    long len;
    long pos;
    int c;
    int var;
    int swap;
    int fetches;
    int bad;
    unsigned rs;
    byte* own;
} Src;

static int nextChunk(Src* s)
{
    if (!s->var)
        return s->c;
    s->rs = s->rs * 1103515245u + 12345u;
    return 1 + (int)((s->rs >> 16) % (unsigned)s->c);
}

void fetchData(BitStream* bs, void* prm)
{
    Src* s = (Src*)prm;
    long n = s->len - s->pos;
    int c = nextChunk(s);
    /* the runtime gives the stream back on this callback's buffer, at its end */
    if (bs->buf != s->own || bs->currentByte != bs->count)
        s->bad++;
    if (n > c)
        n = c;
    s->fetches++;
    if (n <= 0) {
        bs->count = 0;
        return;
    }
    if (s->swap) {
        byte* nb = malloc((size_t)n);
        memcpy(nb, s->data + s->pos, (size_t)n);
        free(s->own);
        s->own = nb;
        bs->buf = nb;
    } else {
        memset(s->own, 0xA5, 64);
        memcpy(s->own, s->data + s->pos, (size_t)n);
        bs->buf = s->own;
    }
    bs->count = n;
    s->pos += n;
}

void pushData(BitStream* bs, void* prm)
{
    (void)bs;
    (void)prm;
    abort();
}

/* ---------------------------------------------------------------- types */
typedef flag (*dec_t)(void*, BitStream*, int*);
#define DEC_WRAPPER(T) \
    static flag dec_##T(void* v, BitStream* b, int* e) { return T##_ACN_Decode((T*)v, b, e); }
DEC_WRAPPER(Sq8) DEC_WRAPPER(Oc) DEC_WRAPPER(Bs) DEC_WRAPPER(BsFix) DEC_WRAPPER(Sq16) DEC_WRAPPER(SqD)
static flag dec_Str(void* v, BitStream* b, int* e) { return Str_ACN_Decode((char*)v, b, e); }
DEC_WRAPPER(U3Sq) DEC_WRAPPER(U3Oc) DEC_WRAPPER(U3Bs) DEC_WRAPPER(Sq3) DEC_WRAPPER(U5Sq3)
DEC_WRAPPER(Two) DEC_WRAPPER(Long10) DEC_WRAPPER(Max15) DEC_WRAPPER(U3Max15) DEC_WRAPPER(Max16)
DEC_WRAPPER(U3Max16) DEC_WRAPPER(Over17) DEC_WRAPPER(Odd5) DEC_WRAPPER(BsOdd13) DEC_WRAPPER(SqAl) DEC_WRAPPER(SqR)
DEC_WRAPPER(SqR4)

static const byte pFFFE[] = { 0xFF, 0xFE };
static const byte pFF[] = { 0xFF };
static const byte p00[] = { 0x00 };
static const byte pABCDEF[] = { 0xAB, 0xCD, 0xEF };
static const byte p0D0A[] = { 0x0D, 0x0A };
static const byte pLong[] = { 0xFF, 0xFE, 0xFD, 0xFC, 0xFB, 0xFA, 0xF9, 0xF8, 0xF7, 0xF6, 0xF5, 0xF4, 0xF3, 0xF2, 0xF1,
                              0xF0, 0xEF };
static const byte p11111[] = { 0xF8 };
static const byte p13[] = { 0xB7, 0x08 }; /* 1011011100001 */

enum { GEN_BITS, GEN_TWO, GEN_SQAL, GEN_SQR, GEN_SQR4 };
enum { ITEM_ANY, ITEM_NONZERO, ITEM_UPPER };
typedef struct {
    const char* name;
    dec_t dec;
    size_t sz;
    int gen;
    int pre;       /* random bits before the list */
    int item;      /* bits per item */
    int maxItems;
    int itemKind;
    const byte* pat;
    int patBits;
    int tail;      /* bits of the field after the list */
    int refusedErr; /* != 0: the pattern does not fit the look-ahead window */
} Ty;

#define T_(T, gen, pre, item, mx, kind, pat, bits, tail, ref) { #T, dec_##T, sizeof(T), gen, pre, item, mx, kind, pat, bits, tail, ref }
static const Ty types[] = {
    T_(Sq8, GEN_BITS, 0, 8, 12, ITEM_ANY, pFFFE, 16, 0, 0),
    T_(Oc, GEN_BITS, 0, 8, 12, ITEM_ANY, pFFFE, 16, 0, 0),
    T_(Bs, GEN_BITS, 0, 1, 40, ITEM_ANY, pFFFE, 16, 0, 0),
    T_(BsFix, GEN_BITS, 0, 1, 13, ITEM_ANY, pFF, 8, 0, 0),
    T_(Sq16, GEN_BITS, 0, 16, 8, ITEM_ANY, pABCDEF, 24, 0, 0),
    T_(SqD, GEN_BITS, 0, 8, 12, ITEM_NONZERO, p00, 8, 0, 0),
    T_(Str, GEN_BITS, 0, 8, 12, ITEM_UPPER, p0D0A, 16, 0, 0),
    T_(U3Sq, GEN_BITS, 3, 8, 12, ITEM_ANY, pFFFE, 16, 8, 0),
    T_(U3Oc, GEN_BITS, 3, 8, 12, ITEM_ANY, pFFFE, 16, 8, 0),
    T_(U3Bs, GEN_BITS, 3, 1, 40, ITEM_ANY, pFFFE, 16, 8, 0),
    T_(Sq3, GEN_BITS, 0, 3, 6, ITEM_ANY, pFF, 8, 0, 0),
    T_(U5Sq3, GEN_BITS, 5, 3, 6, ITEM_ANY, pFF, 8, 8, 0),
    T_(Long10, GEN_BITS, 0, 8, 6, ITEM_ANY, pLong, 80, 0, 0),
    T_(Max15, GEN_BITS, 0, 8, 6, ITEM_ANY, pLong, 120, 0, 0),
    T_(U3Max15, GEN_BITS, 3, 8, 6, ITEM_ANY, pLong, 120, 0, 0),
    T_(Max16, GEN_BITS, 0, 8, 6, ITEM_ANY, pLong, 128, 0, 0),
    T_(U3Max16, GEN_BITS, 3, 8, 6, ITEM_ANY, pLong, 128, 0, ERR_ACN_DECODE_MAX16),
    T_(Over17, GEN_BITS, 0, 8, 6, ITEM_ANY, pLong, 136, 0, ERR_ACN_DECODE_OVER17),
    T_(Odd5, GEN_BITS, 0, 4, 8, ITEM_ANY, p11111, 5, 0, 0),
    T_(BsOdd13, GEN_BITS, 0, 1, 40, ITEM_ANY, p13, 13, 0, 0),
    T_(Two, GEN_TWO, 0, 0, 0, 0, NULL, 0, 0, 0),
    T_(SqAl, GEN_SQAL, 0, 0, 0, 0, NULL, 0, 0, 0),
    T_(SqR, GEN_SQR, 0, 0, 0, 0, NULL, 0, 0, 0),
    T_(SqR4, GEN_SQR4, 0, 0, 0, 0, NULL, 0, 0, 0),
};

/* ---------------------------------------------------------------- random streams */
static unsigned rs = 12345u;
static unsigned rnd(void)
{
    rs = rs * 1664525u + 1013904223u;
    return rs >> 8;
}

typedef struct {
    byte d[96];
    long bits;
} Bits;
static void put(Bits* b, unsigned long v, int n)
{
    int i;
    for (i = n - 1; i >= 0; i--) {
        if ((v >> i) & 1)
            b->d[b->bits / 8] |= (byte)(0x80 >> (b->bits % 8));
        b->bits++;
    }
}
static int patBit(const Ty* t, int k) { return (t->pat[k / 8] >> (7 - k % 8)) & 1; }

/* random item, biased to the bits of the pattern */
static unsigned long item(const Ty* t)
{
    unsigned long v = 0;
    int i;
    if (t->itemKind == ITEM_UPPER)
        return rnd() % 4 == 0 ? (rnd() % 2 ? 0x0D : 0x0A) : 'A' + rnd() % 26;
    if (t->item >= 8 && rnd() % 3 == 0) {
        for (i = 0; i < t->item / 8; i++)
            v = v << 8 | t->pat[rnd() % (unsigned)((t->patBits + 7) / 8)];
    } else if (rnd() % 3 == 0) {
        v = (1ul << t->item) - 1;
    } else {
        v = rnd() & ((1ul << t->item) - 1);
    }
    if (t->itemKind == ITEM_NONZERO && v == 0)
        v = 1;
    return v;
}

static long genBits(const Ty* t, byte* out)
{
    Bits b;
    int k, i, r;
    memset(&b, 0, sizeof b);
    put(&b, rnd(), t->pre);
    k = (int)(rnd() % (unsigned)(t->maxItems + 2));
    if (t == &types[3] && rnd() % 4 != 0)
        k = t->maxItems; /* BsFix: mostly its fixed size */
    for (i = 0; i < k; i++)
        put(&b, item(t), t->item);
    r = (int)(rnd() % 10);
    if (r < 6) {
        for (i = 0; i < t->patBits; i++)
            put(&b, (unsigned long)patBit(t, i), 1);
    } else if (r < 8) {
        int m = (int)(rnd() % (unsigned)t->patBits);
        for (i = 0; i < m; i++)
            put(&b, (unsigned long)patBit(t, i), 1);
        put(&b, (unsigned long)!patBit(t, m), 1);
    }
    put(&b, rnd(), t->tail);
    k = (int)(rnd() % 4);
    for (i = 0; i < k; i++)
        put(&b, rnd() % 2 ? 0xFF : rnd(), 8);
    put(&b, rnd(), (int)((8 - b.bits % 8) % 8));
    memcpy(out, b.d, (size_t)(b.bits / 8));
    return b.bits / 8;
}

static byte poolByte(void)
{
    static const byte pool[] = { 0xFF, 0xFE, 0xFD, 0x00, 0x01, 0x7F, 0x80 };
    return rnd() % 2 ? pool[rnd() % 7] : (byte)rnd();
}

/* encodings of random values; srcLen = encoded octets, SqR also its region map */
static long genEncoded(const Ty* t, byte* out)
{
    BitStream bs;
    int e = 0, i, j;
    flag ok = FALSE;
    memset(out, 0, 96);
    BitStream_Init(&bs, out, 96);
    if (t->gen == GEN_TWO) {
        Two v;
        memset(&v, 0, sizeof v);
        v.a.nCount = (int)(rnd() % 13);
        for (i = 0; i < v.a.nCount; i++)
            v.a.arr[i] = poolByte();
        v.b.nCount = (int)(rnd() % 13);
        for (i = 0; i < v.b.nCount; i++)
            v.b.arr[i] = poolByte();
        v.c.nCount = (int)(rnd() % 41);
        for (i = 0; i < 5; i++)
            v.c.arr[i] = poolByte();
        for (i = v.c.nCount; i < 40; i++)
            v.c.arr[i / 8] &= (byte) ~(0x80 >> (i % 8));
        ok = Two_ACN_Encode(&v, &bs, &e, TRUE);
    } else if (t->gen == GEN_SQAL) {
        SqAl v;
        memset(&v, 0, sizeof v);
        v.nCount = (int)(rnd() % 6);
        for (i = 0; i < v.nCount; i++) {
            v.arr[i].a = poolByte();
            v.arr[i].b = poolByte();
            v.arr[i].c = poolByte();
        }
        ok = SqAl_ACN_Encode(&v, &bs, &e, TRUE);
    } else {
        SqR v;
        SqR4 v4;
        memset(&v, 0, sizeof v);
        memset(&v4, 0, sizeof v4);
        v.nCount = v4.nCount = (int)(rnd() % 6);
        for (j = 0; j < v.nCount; j++) {
            v.arr[j].payload.nCount = (int)(rnd() % 4);
            for (i = 0; i < 3; i++)
                v.arr[j].payload.arr[i] = rnd() % 3 == 0 ? 200 : rnd() % 201;
            v4.arr[j] = v.arr[j];
        }
        ok = t->gen == GEN_SQR ? SqR_ACN_Encode(&v, &bs, &e, TRUE) : SqR4_ACN_Encode(&v4, &bs, &e, TRUE);
    }
    if (!ok)
        return -1;
    return (bs.currentByte * 8 + bs.currentBit + 7) / 8;
}

/* ---------------------------------------------------------------- decoding */
typedef struct {
    flag ret;
    int err;
    long end;
    int fetches;
    int bad;
    flag onOwn;
} Res;

static Res plainDecode(const Ty* t, void* v, const byte* d, long n)
{
    Res r;
    BitStream bs;
    byte* whole = malloc((size_t)(n > 0 ? n : 1));
    memcpy(whole, d, (size_t)n);
    BitStream_AttachBuffer(&bs, whole, n);
    memset(v, 0, t->sz);
    r.err = 0;
    r.ret = t->dec(v, &bs, &r.err);
    r.end = bs.currentByte * 8 + bs.currentBit;
    r.fetches = 0;
    r.bad = 0;
    r.onOwn = TRUE;
    free(whole);
    return r;
}

static Res fetchDecode(const Ty* t, void* v, const byte* d, long n, int c, int var, int swap, unsigned seed)
{
    Res r;
    BitStream bs;
    Src s;
    long k;
    s.data = d;
    s.len = n;
    s.pos = 0;
    s.c = c;
    s.var = var;
    s.swap = swap;
    s.fetches = 0;
    s.bad = 0;
    s.rs = seed;
    k = nextChunk(&s);
    if (k > n)
        k = n;
    s.own = malloc(swap ? (size_t)(k > 0 ? k : 1) : 64);
    memcpy(s.own, d, (size_t)k);
    s.pos = k;
    BitStream_AttachBuffer2(&bs, s.own, k, NULL, &s);
    memset(v, 0, t->sz);
    r.err = 0;
    r.ret = t->dec(v, &bs, &r.err);
    r.end = (long)bs.chunkBase * 8 + bs.currentByte * 8 + bs.currentBit;
    r.fetches = s.fetches;
    r.bad = s.bad;
#ifdef ASN1SCC_PATTERN_WINDOW
    r.onOwn = bs.buf == s.own && bs.laSeg == 0;
#else
    r.onOwn = bs.buf == s.own; /* a runtime without the look-ahead (comparison runs on older versions) */
#endif
    /* free the buffer through the callback's own pointer: after a FALSE decode bs.buf may point into the stream */
    free(s.own);
    return r;
}

#ifdef FETCH_V2
/* SqR, SqR4: TRUE iff no region crosses a chunk end of size c (regions decoded in place, fetch suspended); a
   length octet is at most 4, the termination patterns start with FF */
static flag sqrRegionsFit(const byte* d, long n, int c)
{
    long o = 0;
    int j;
    for (j = 0; j < 6 && o < n && d[o] != 0xFF; j++) {
        long len = d[o];
        if (len > 0 && (o + 1) / c != (o + len) / c)
            return FALSE;
        o += 1 + len;
    }
    return TRUE;
}
#endif

static void runStream(const Ty* t, const byte* d, long n, flag regionsKnown)
{
    void* vp = malloc(t->sz);
    void* vf = malloc(t->sz);
    Res p = plainDecode(t, vp, d, n);
    int c, var, swap;
    (void)regionsKnown;
    for (c = 1; c <= CHUNKS; c++)
        for (var = 0; var < 2; var++)
            for (swap = 0; swap < 2; swap++) {
                Res f = fetchDecode(t, vf, d, n, c, var, swap, (unsigned)(c * 7 + n));
                const char* why = NULL;
                if (f.bad)
                    why = "callback did not get its own buffer at its end";
                else if (t->refusedErr != 0) {
                    if (f.ret || (f.err != t->refusedErr && f.err != p.err) || (p.ret && f.err != t->refusedErr))
                        why = "longer than the window, not refused";
                }
#ifdef FETCH_V2
                else if (t->gen >= GEN_SQR && p.ret && regionsKnown && !var && !sqrRegionsFit(d, n, c)) {
                    if (f.ret)
                        why = "a region crossing a chunk end was decoded";
                } else if (t->gen >= GEN_SQR && !f.ret && (!p.ret || !(regionsKnown && !var))) {
                    /* the region rule is checked on known region maps with fixed chunk sizes only; a stream the
                       plain decode rejects may be rejected at a region first (another code) */
                }
#endif
                else if (f.ret != p.ret)
                    why = "result differs from the plain decode";
                else if (f.ret && (memcmp(vp, vf, t->sz) != 0 || f.end != p.end))
                    why = "value or end bit differs";
                else if (f.ret && !f.onOwn)
                    why = "TRUE decode ended in the look-ahead copy";
                else if (!f.ret && f.err != p.err)
                    why = "error code differs";
                if (!why && f.ret && !var) {
                    long e, expF = 0;
                    for (e = c;; e += c) {
                        long E = e < n ? e : n;
                        if (E * 8 > f.end)
                            break;
                        expF++;
                        if (E == n)
                            break;
                    }
                    if (f.fetches != expF)
                        why = "callback calls differ from the chunk ends up to the end bit";
                }
                if (f.ret)
                    rowsTrue++;
                else
                    rowsFalse++;
                if (why) {
                    long i;
                    FAIL("%s c=%d var=%d swap=%d: %s; plain(%d,%d,%ld) fetch(%d,%d,%ld,calls %d):", t->name, c, var,
                         swap, why, p.ret, p.err, p.end, f.ret, f.err, f.end, f.fetches);
                    if (failures <= 30) {
                        for (i = 0; i < n; i++)
                            printf(" %02X", d[i]);
                        printf("\n");
                    }
                }
            }
    free(vp);
    free(vf);
}

/* ---------------------------------------------------------------- two messages on one stream */
static void twoMessages(void)
{
    int it;
    for (it = 0; it < 300; it++) {
        U3Sq a, ad;
        SqAl b, bd;
        byte w[96];
        BitStream bs;
        int e = 0, i, c, swap;
        long n;
        memset(&a, 0, sizeof a);
        memset(&b, 0, sizeof b);
        a.h = rnd() % 8;
        a.t = rnd() % 256;
        a.s.nCount = (int)(rnd() % 6);
        for (i = 0; i < a.s.nCount; i++)
            a.s.arr[i] = poolByte();
        b.nCount = (int)(rnd() % 4);
        for (i = 0; i < b.nCount; i++) {
            b.arr[i].a = poolByte();
            b.arr[i].b = poolByte();
            b.arr[i].c = poolByte();
        }
        memset(w, 0, sizeof w);
        BitStream_Init(&bs, w, sizeof w);
        if (!U3Sq_ACN_Encode(&a, &bs, &e, TRUE))
            continue;
        BitStream_StartMessage(&bs);
        if (!SqAl_ACN_Encode(&b, &bs, &e, TRUE))
            continue;
        n = (bs.currentByte * 8 + bs.currentBit + 7) / 8;
        /* reference: the plain decode of both messages gives the values back (else a value holds a pattern) */
        BitStream_AttachBuffer(&bs, w, n);
        if (!U3Sq_ACN_Decode(&ad, &bs, &e) || !U3Sq_Equal(&a, &ad))
            continue;
        BitStream_StartMessage(&bs);
        if (!SqAl_ACN_Decode(&bd, &bs, &e) || !SqAl_Equal(&b, &bd))
            continue;
        for (c = 1; c <= CHUNKS; c++)
            for (swap = 0; swap < 2; swap++) {
                Src s;
                long k = c < n ? c : n;
                flag ok;
                memset(&s, 0, sizeof s);
                s.data = w;
                s.len = n;
                s.c = c;
                s.swap = swap;
                s.own = malloc(swap ? (size_t)k : 64);
                memcpy(s.own, w, (size_t)k);
                s.pos = k;
                BitStream_AttachBuffer2(&bs, s.own, k, NULL, &s);
                memset(&ad, 0, sizeof ad);
                memset(&bd, 0, sizeof bd);
                ok = U3Sq_ACN_Decode(&ad, &bs, &e) && U3Sq_Equal(&a, &ad);
                if (ok) {
                    BitStream_StartMessage(&bs);
                    ok = SqAl_ACN_Decode(&bd, &bs, &e) && SqAl_Equal(&b, &bd) &&
                         (long)bs.chunkBase * 8 + bs.currentByte * 8 + bs.currentBit <= n * 8 && bs.buf == s.own;
                }
                if (!ok || s.bad)
                    FAIL("two messages c=%d swap=%d: err %d\n", c, swap, e);
                free(s.own);
            }
    }
}

/* ---------------------------------------------------------------- pinned encodings and fixed rows */
#define PIN(T, VAL, ...)                                                                                              \
    do {                                                                                                              \
        static const byte expected[] = { __VA_ARGS__ };                                                               \
        T v_ = VAL;                                                                                                   \
        byte w_[64];                                                                                                  \
        BitStream b_;                                                                                                 \
        int e_ = 0;                                                                                                   \
        memset(w_, 0, sizeof w_);                                                                                     \
        BitStream_Init(&b_, w_, sizeof w_);                                                                           \
        if (!T##_ACN_Encode(&v_, &b_, &e_, TRUE) || (b_.currentByte * 8 + b_.currentBit + 7) / 8 != (long)sizeof expected || \
            memcmp(w_, expected, sizeof expected) != 0)                                                               \
            FAIL("line %d: encoding of %s\n", __LINE__, #T);                                                          \
    } while (0)
#define LIST(N, ...) { N, { __VA_ARGS__ } }

static void pinned(void)
{
    static const byte over[] = { 0x01, 0xFF, 0xFE, 0xFD, 0xFC, 0xFB, 0xFA, 0xF9, 0xF8, 0xF7, 0xF6,
                                 0xF5, 0xF4, 0xF3, 0xF2, 0xF1, 0xF0, 0xEF };
    int c;
    PIN(Long10, LIST(2, 0x11, 0x22), 0x11, 0x22, 0xFF, 0xFE, 0xFD, 0xFC, 0xFB, 0xFA, 0xF9, 0xF8, 0xF7, 0xF6);
    PIN(Max16, LIST(1, 0x01), 0x01, 0xFF, 0xFE, 0xFD, 0xFC, 0xFB, 0xFA, 0xF9, 0xF8, 0xF7, 0xF6, 0xF5, 0xF4, 0xF3, 0xF2,
        0xF1, 0xF0);
    PIN(Over17, LIST(1, 0x01), 0x01, 0xFF, 0xFE, 0xFD, 0xFC, 0xFB, 0xFA, 0xF9, 0xF8, 0xF7, 0xF6, 0xF5, 0xF4, 0xF3, 0xF2,
        0xF1, 0xF0, 0xEF);
    PIN(Odd5, LIST(2, 3, 15), 0x3F, 0xF8);               /* 0011 1111 11111 */
    PIN(BsOdd13, LIST(3, 0xA0), 0xB6, 0xE1);             /* 101 1011011100001 */
    PIN(SqD, LIST(3, 2, 3, 255), 0x01, 0x02, 0xFE, 0x00); /* INTEGER (1..255): value - 1 */
    /* a 17-octet pattern is refused with a callback even when the whole message is in the first chunk */
    for (c = 1; c <= 20; c += 19) {
        Over17 v;
        Res f = fetchDecode(&types[17], &v, over, sizeof over, c, 0, 0, 1);
        Res p = plainDecode(&types[17], &v, over, sizeof over);
        if (!p.ret || f.ret || f.err != ERR_ACN_DECODE_OVER17)
            FAIL("Over17 c=%d: plain %d fetch %d err %d\n", c, p.ret, f.ret, f.err);
    }
}

int main(void)
{
    byte d[96];
    size_t t;
    int it;
    long trueBefore = 0, falseBefore = 0;
    if (strcmp(types[17].name, "Over17") != 0)
        return 2;
    pinned();
    for (t = 0; t < sizeof types / sizeof types[0]; t++) {
        const Ty* ty = &types[t];
        for (it = 0; it < STREAMS; it++) {
            long n;
            flag regionsKnown = TRUE;
            if (ty->gen == GEN_BITS) {
                memset(d, 0, sizeof d);
                n = genBits(ty, d);
            } else {
                n = genEncoded(ty, d);
                if (n < 0)
                    continue;
                if (rnd() % 10 < 3) {
                    d[rnd() % (unsigned)n] = poolByte();
                    regionsKnown = FALSE;
                }
            }
            if (rnd() % 5 == 0)
                n = (long)(rnd() % (unsigned)(n + 1));
            runStream(ty, d, n, regionsKnown);
        }
        printf("%-8s TRUE rows %7ld, FALSE rows %7ld\n", ty->name, rowsTrue - trueBefore, rowsFalse - falseBefore);
        trueBefore = rowsTrue;
        falseBefore = rowsFalse;
    }
    twoMessages();
    printf("039s: %ld TRUE rows, %ld FALSE rows, %ld failures\n", rowsTrue, rowsFalse, failures);
    return failures != 0;
}
