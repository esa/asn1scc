/* Checks of 045.asn1 / 045.acn (and 045b with -DWIDE64), run by v4Tests/scripts/runWireTests.sh: C, legacy and
   --acn-v2, without and with -eee 1 (the same rows), ws8 and ws4, ASan / UBSan (cycle en2). With -eee the ACN codecs
   of every ENUMERATED are switch-free: the encoder looks the C value up in the values array and writes the item's
   number (from a table when the numbers are neither the enumeration indexes nor the values), the decoder looks the
   number read up. The rows pin what the switch writes and reads, from a model of each field below (the item, its ACN
   number, whether the type's constraints accept it):
   - every item encoded into a buffer of REQUIRED_BITS (unchecked for an item the constraints remove): TRUE, code 0,
     the field's bits = the number, the end bit; decoded back: the item (or the validator's code for a removed item);
   - C values that are no item, encoded unchecked: FALSE, the encoder's code, the stream at the field;
   - every code of each field of at most 16 bits (BCD / ASCII: every number they can hold; 32 / 64 bits: the numbers,
     their neighbours and the extremes) written into a valid encoding and decoded: an item's number gives the item
     (or the validator's code), any other code FALSE with the field's code and the stream after the field. */
#include <setjmp.h>
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "045.h"
#ifdef WIDE64
#include "045b.h"
#endif

static const char* cur_name = "";
static unsigned long long cur_code = 0;
static int failures = 0;
static long rows = 0;
static jmp_buf row_end;

/* a failed check ends the current row (RUN) */
#define CHECK(c)                                                                          \
    do {                                                                                  \
        if (!(c)) {                                                                       \
            fprintf(stderr, "%s:%d: %s code %llu: check failed: %s\n", __FILE__,          \
                    __LINE__, cur_name, cur_code, #c);                                    \
            failures++;                                                                   \
            longjmp(row_end, 1);                                                          \
        }                                                                                 \
    } while (0)

#define RUN(call)                                                                         \
    do {                                                                                  \
        rows++;                                                                           \
        if (setjmp(row_end) == 0) call;                                                   \
    } while (0)

typedef struct {
    int reqBits;
    size_t size;
    flag (*enc)(const void*, BitStream*, int*, flag);
    flag (*dec)(void*, BitStream*, int*);
} Codec;

#define CODEC(T)                                                                                            \
    static flag T##_enc(const void* v, BitStream* s, int* e, flag c) { return T##_ACN_Encode((const T*)v, s, e, c); } \
    static flag T##_dec(void* v, BitStream* s, int* e) { return T##_ACN_Decode((T*)v, s, e); }               \
    static const Codec T##_codec = {T##_REQUIRED_BITS_FOR_ACN_ENCODING, sizeof(T), T##_enc, T##_dec};

/* how a field writes a number */
typedef enum { POS, TWOS, LE32, BCD, ASC } Kind;

typedef struct {
    long long c;          /* the C value of the item (for a determinant field: the CHOICE selection) */
    unsigned long long n; /* its ACN number (TWOS: a negative number as its 64-bit two's complement) */
    int valErr;           /* 0, or the validator's code: the type's constraints remove the item */
} Item;

typedef struct {
    const char* name;
    const Codec* codec;
    int off, nbits;
    Kind kind;
    const Item* items;
    int nItems;
    int decErr, encErr;          /* the field's decode / encode error code (encErr 0: no non-item C value row) */
    void (*base)(void*);         /* a valid value */
    void (*set)(void*, long long);
    long long (*get)(const void*);
    const unsigned long long* samples; /* more codes decoded when the field is wider than 16 bits */
    int nSamples;
} Field;

static int bit_pos(const BitStream* s) { return (int)(s->currentByte * 8 + s->currentBit); }

static void put_bits(byte* buf, int off, int nbits, unsigned long long v)
{
    for (int i = 0; i < nbits; i++) {
        const int b = off + i;
        const int bit = (int)((v >> (nbits - 1 - i)) & 1u);
        buf[b / 8] = (byte)((buf[b / 8] & ~(0x80 >> (b % 8))) | (bit ? (0x80 >> (b % 8)) : 0));
    }
}

static unsigned long long get_bits(const byte* buf, int off, int nbits)
{
    unsigned long long v = 0;
    for (int i = 0; i < nbits; i++) {
        const int b = off + i;
        v = (v << 1) | (unsigned long long)((buf[b / 8] >> (7 - b % 8)) & 1);
    }
    return v;
}

/* the bits of number n in the field's encoding (fits: checked by the caller) */
static unsigned long long field_bits(const Field* f, unsigned long long n)
{
    unsigned long long r = 0;
    switch (f->kind) {
    case POS:
        return n;
    case TWOS:
        return n & ((1ULL << f->nbits) - 1);
    case LE32:
        for (int i = 0; i < 4; i++) r = (r << 8) | ((n >> (8 * i)) & 0xFF);
        return r;
    case BCD:
        for (int i = f->nbits / 4 - 1; i >= 0; i--) {
            unsigned long long p = 1;
            for (int k = 0; k < i; k++) p *= 10;
            r = (r << 4) | ((n / p) % 10);
        }
        return r;
    case ASC:
        for (int i = f->nbits / 8 - 1; i >= 0; i--) {
            unsigned long long p = 1;
            for (int k = 0; k < i; k++) p *= 10;
            r = (r << 8) | ('0' + (n / p) % 10);
        }
        return r;
    }
    return 0;
}

static const Item* item_of_number(const Field* f, unsigned long long n)
{
    for (int i = 0; i < f->nItems; i++)
        if (field_bits(f, f->items[i].n) == field_bits(f, n)) return &f->items[i];
    return NULL;
}

static int is_item(const Field* f, long long c)
{
    for (int i = 0; i < f->nItems; i++)
        if (f->items[i].c == c) return 1;
    return 0;
}

/* item it encoded (TRUE, the field's bits, the end bit) and decoded back */
static void enc_row_(const Field* f, const Item* it)
{
    const Codec* c = f->codec;
    const int size = (c->reqBits + 7) / 8 > 0 ? (c->reqBits + 7) / 8 : 1;
    byte buf[16] = {0};
    _Alignas(max_align_t) unsigned char v[256] = {0};
    _Alignas(max_align_t) unsigned char d[256] = {0};
    BitStream s;
    int e = 77;
    cur_name = f->name;
    cur_code = it->n;
    CHECK(size <= (int)sizeof buf && c->size <= sizeof v);
    f->base(v);
    f->set(v, it->c);
    BitStream_Init(&s, buf, size);
    CHECK(c->enc(v, &s, &e, it->valErr == 0));
    CHECK(e == 0);
    CHECK(bit_pos(&s) == c->reqBits);
    if (f->nbits > 0) CHECK(get_bits(buf, f->off, f->nbits) == field_bits(f, it->n));
    BitStream_AttachBuffer(&s, buf, size);
    e = 77;
    if (it->valErr == 0) {
        CHECK(c->dec(d, &s, &e));
        CHECK(e == 0);
        CHECK(f->get(d) == it->c);
    } else {
        CHECK(!c->dec(d, &s, &e));
        CHECK(e == it->valErr);
    }
    CHECK(bit_pos(&s) == c->reqBits);
}

/* C value cval (no item) encoded unchecked: FALSE, the encoder's code, the stream at the field */
static void bad_row_(const Field* f, long long cval)
{
    const Codec* c = f->codec;
    const int size = (c->reqBits + 7) / 8 > 0 ? (c->reqBits + 7) / 8 : 1;
    byte buf[16] = {0};
    _Alignas(max_align_t) unsigned char v[256] = {0};
    BitStream s;
    int e = 77;
    cur_name = f->name;
    cur_code = (unsigned long long)cval;
    CHECK(size <= (int)sizeof buf && c->size <= sizeof v);
    f->base(v);
    f->set(v, cval);
    BitStream_Init(&s, buf, size);
    CHECK(!c->enc(v, &s, &e, FALSE));
    CHECK(e == f->encErr);
    CHECK(bit_pos(&s) == f->off);
}

/* code written into the field of a valid encoding, decoded */
static void dec_row_(const Field* f, unsigned long long code)
{
    const Codec* c = f->codec;
    const int size = (c->reqBits + 7) / 8 > 0 ? (c->reqBits + 7) / 8 : 1;
    byte buf[16] = {0};
    _Alignas(max_align_t) unsigned char v[256] = {0};
    _Alignas(max_align_t) unsigned char d[256] = {0};
    const Item* it = item_of_number(f, code);
    BitStream s;
    int e = 77;
    cur_name = f->name;
    cur_code = code;
    CHECK(size <= (int)sizeof buf && c->size <= sizeof v);
    f->base(v);
    BitStream_Init(&s, buf, size);
    CHECK(c->enc(v, &s, &e, TRUE));
    put_bits(buf, f->off, f->nbits, field_bits(f, code));
    BitStream_AttachBuffer(&s, buf, size);
    e = 77;
    if (it != NULL && it->valErr == 0) {
        CHECK(c->dec(d, &s, &e));
        CHECK(e == 0);
        CHECK(f->get(d) == it->c);
        CHECK(bit_pos(&s) == c->reqBits);
    } else if (it != NULL) {
        CHECK(!c->dec(d, &s, &e));
        CHECK(e == it->valErr);
        CHECK(bit_pos(&s) == c->reqBits);
    } else {
        CHECK(!c->dec(d, &s, &e));
        CHECK(e == f->decErr);
        CHECK(bit_pos(&s) == f->off + f->nbits);
    }
}

static void check_field(const Field* f)
{
    for (int i = 0; i < f->nItems; i++) RUN(enc_row_(f, &f->items[i]));
    if (f->encErr != 0) {
        long long lo = f->items[0].c, hi = f->items[0].c;
        for (int i = 1; i < f->nItems; i++) {
            if (f->items[i].c < lo) lo = f->items[i].c;
            if (f->items[i].c > hi) hi = f->items[i].c;
        }
        for (long long cv = lo - 2; cv <= hi + 2; cv++)
            if (!is_item(f, cv)) RUN(bad_row_(f, cv));
    }
    switch (f->kind) {
    case POS:
    case TWOS:
        if (f->nbits == 0) return; /* 0 bits: the number is implicit, decoded by the encoder rows */
        if (f->nbits <= 16) {
            for (unsigned long long code = 0; code < (1ULL << f->nbits); code++) RUN(dec_row_(f, code));
            return;
        }
        break;
    case BCD:
    case ASC: {
        unsigned long long max = 1;
        for (int i = 0; i < (f->kind == BCD ? f->nbits / 4 : f->nbits / 8); i++) max *= 10;
        for (unsigned long long code = 0; code < max; code++) RUN(dec_row_(f, code));
        return;
    }
    case LE32:
        break;
    }
    for (int i = 0; i < f->nItems; i++) {
        RUN(dec_row_(f, f->items[i].n));
        RUN(dec_row_(f, f->items[i].n - 1));
        RUN(dec_row_(f, f->items[i].n + 1));
    }
    for (int i = 0; i < f->nSamples; i++) RUN(dec_row_(f, f->samples[i]));
}

CODEC(Ei)
CODEC(Big)
CODEC(Sub)
CODEC(Sub2)
CODEC(Con)
CODEC(ConN)
CODEC(One)
CODEC(OneF)
CODEC(Bcd)
CODEC(Asc)
CODEC(Le)
CODEC(Sgn)
CODEC(S)
CODEC(T1)
CODEC(T2)
CODEC(Alt)
CODEC(Col)
#ifdef WIDE64
CODEC(W64)
#endif

/* accessors: SET / GET of the field expression e (p is the value) */
#define ACCESS(name, T, ET, e)                                                                 \
    static void name##_set(void* v, long long c) { T* p = (T*)v; e = (ET)c; }                  \
    static long long name##_get(const void* v) { const T* p = (const T*)v; return (long long)(e); }

#define SCALAR(T) \
    ACCESS(T, T, T, *p) \
    static void T##_base(void* v) { T##_Initialize((T*)v); }

SCALAR(Ei)
SCALAR(Big)
SCALAR(Sub)
SCALAR(Sub2)
SCALAR(Con)
SCALAR(ConN)
SCALAR(One)
SCALAR(OneF)
SCALAR(Bcd)
SCALAR(Asc)
SCALAR(Le)
SCALAR(Sgn)
#ifdef WIDE64
SCALAR(W64)
#endif

static void S_base(void* v)
{
    S* p = (S*)v;
    S_Initialize(p);
    p->x = ea; p->y = pa; p->z = za; p->w.arr[0] = ea; p->w.arr[1] = eb; p->r = ia; p->c = g1;
}
ACCESS(Sx, S, Ev, p->x)
ACCESS(Sy, S, Pl, p->y)
ACCESS(Sz, S, S_z, p->z)
ACCESS(Sw0, S, Ev, p->w.arr[0])
ACCESS(Sw1, S, Ev, p->w.arr[1])
ACCESS(Sr, S, Ei, p->r)
ACCESS(Sc, S, G, p->c)

/* the determinant k of T1 / T2: the CHOICE selection (the alternative's value 0) */
static void T1_base(void* v)
{
    T1* p = (T1*)v;
    T1_Initialize(p);
    p->item.kind = ia_PRESENT; p->item.u.ia = 0; p->x = ia;
}
static void T1k_set(void* v, long long c) { T1* p = (T1*)v; p->item.kind = (CH_selection)c; memset(&p->item.u, 0, sizeof p->item.u); }
static long long T1k_get(const void* v) { return (long long)((const T1*)v)->item.kind; }
ACCESS(T1x, T1, Ei, p->x)
static void T2_base(void* v)
{
    T2* p = (T2*)v;
    T2_Initialize(p);
    p->item.kind = g1_PRESENT; p->item.u.g1 = 0; p->x = g1;
}
static void T2k_set(void* v, long long c) { T2* p = (T2*)v; p->item.kind = (CG_selection)c; memset(&p->item.u, 0, sizeof p->item.u); }
static long long T2k_get(const void* v) { return (long long)((const T2*)v)->item.kind; }
ACCESS(T2x, T2, G, p->x)

static void Alt_base(void* v) { Alt_Initialize((Alt*)v); }
static void Alt1_set(void* v, long long c) { Alt* p = (Alt*)v; p->kind = m1_PRESENT; p->u.m1 = (Alt_m1)c; }
static long long Alt1_get(const void* v) { const Alt* p = (const Alt*)v; return p->kind == m1_PRESENT ? (long long)p->u.m1 : -100; }
static void Alt2_set(void* v, long long c) { Alt* p = (Alt*)v; p->kind = m2_PRESENT; p->u.m2 = (Alt_m2)c; }
static long long Alt2_get(const void* v) { const Alt* p = (const Alt*)v; return p->kind == m2_PRESENT ? (long long)p->u.m2 : -100; }
static void Alt2_base(void* v) { Alt* p = (Alt*)v; Alt_Initialize(p); p->kind = m2_PRESENT; p->u.m2 = na2; }

static void Col_base(void* v) { Col* p = (Col*)v; Col_Initialize(p); p->a.b_c = ia; p->a_b.c = ia; }
ACCESS(Colbc, Col, Ei, p->a.b_c)
ACCESS(Colc, Col, Ei, p->a_b.c)

#define N(a) ((int)(sizeof(a) / sizeof((a)[0])))
#define FIELDS(nm, T, off, nbits, kind, items, decErr, encErr, base, acc, samples, nSamples) \
    {nm, &T##_codec, off, nbits, kind, items, N(items), decErr, encErr, base, acc##_set, acc##_get, samples, nSamples}
#define FIELD(nm, T, off, nbits, kind, items, decErr, encErr, base, acc) \
    FIELDS(nm, T, off, nbits, kind, items, decErr, encErr, base, acc, NULL, 0)

/* Ei { ia(5), ib(1), ic(3) } [encode-values, pos-int 8] { ia [20], ib [10], ic [30] }: declaration, value and number
   order all differ */
static const Item ei_items[] = {{ia, 20, 0}, {ib, 10, 0}, {ic, 30, 0}};
/* Big { ba(100), bb(-5), bc(7), bd(0) } [encode-values, pos-int 16] { ba [7], bb [100], bc [65000], bd [1] } */
static const Item big_items[] = {{ba, 7, 0}, {bb, 100, 0}, {bc, 65000, 0}, {bd, 1, 0}};
/* Sub ::= Ei (ia | ib), Sub2 ::= Sub (ib): Ei's numbers; the validators remove ic / ia, ic */
static const Item sub_items[] = {{ia, 20, 0}, {ib, 10, 0}, {ic, 30, ERR_SUB_2}};
static const Item sub2_items[] = {{ia, 20, ERR_SUB2_2_2}, {ib, 10, 0}, {ic, 30, ERR_SUB_2}};
/* Con { ca, cb, cc } (ca | cb), pos-int 8: the indexes; ConN { na(2), nb(0), nc(1) } (na | nc) with numbers */
static const Item con_items[] = {{ca, 0, 0}, {cb, 1, 0}, {cc, 2, ERR_CON}};
static const Item conn_items[] = {{na, 40, 0}, {nb, 50, ERR_CONN}, {nc, 45, 0}};
/* One { oa(4) } [encode-values] { oa [3] }: 0 bits; OneF the same in 8 bits */
static const Item one_items[] = {{oa, 3, 0}};
static const Item onef_items[] = {{fa, 3, 0}};
/* Bcd (2 digits) { da [42], db [7], dc [99] }; Asc (3 characters) { aa [512], ab [7], ac [99] } */
static const Item bcd_items[] = {{da, 42, 0}, {db, 7, 0}, {dc, 99, 0}};
static const Item asc_items[] = {{aa, 512, 0}, {ab, 7, 0}, {ac, 99, 0}};
/* Le: pos-int 32 little-endian { la [4294967295], lb [2147483648], lc [3] }: numbers above INT32_MAX (ws4) */
static const Item le_items[] = {{la, 4294967295ULL, 0}, {lb, 2147483648ULL, 0}, {lc, 3, 0}};
/* Sgn { sg1(-5), sg2(1), sg3(3) } [encode-values, twos-complement 8] { sg2 [7] }: sg1, sg3 keep their values, a signed
   table with a negative number */
static const Item sgn_items[] = {{sg1, (unsigned long long)-5LL, 0}, {sg2, 7, 0}, {sg3, 3, 0}};
static const unsigned long long le_samples[] = {0, 2147483647ULL, 4294967294ULL, 0x80000000ULL + 0x00000003ULL};
/* S.r, T1.x: references to Ei, decoded by Ei_ACN_Decode (its codes) */
/* S.x: Ev [encode-values] with the site list { ea [50], eb [40] } replacing the type's: ec is written as its value 3 */
static const Item sx_items[] = {{ea, 50, 0}, {eb, 40, 0}, {ec, 3, 0}};
/* S.y: Pl with encode-values and numbers of its own { pa [9], pb [7], pc [8] } */
static const Item sy_items[] = {{pa, 9, 0}, {pb, 7, 0}, {pc, 8, 0}};
/* S.z: inline { za(2), zb(0), zc(1) } { za [30], zb [10], zc [20] } */
static const Item sz_items[] = {{za, 30, 0}, {zb, 10, 0}, {zc, 20, 0}};
/* S.w: SEQUENCE OF Ev with the element spec { ec [60] }: ea, eb are written as their values */
static const Item sw_items[] = {{ea, 5, 0}, {eb, 1, 0}, {ec, 60, 0}};
/* S.c / T2: GX ::= GY ::= G, G { g1 [5], g2 [7], g3 [6] }, GY [] { g2 [11] }, GX [] { g1 [] }: merged from the outer
   link down (GX's list replaces GY's, its g1 then takes G's 5; g2, g3 are written as their values 1, 2) */
static const Item gx_items[] = {{g1, 5, 0}, {g2, 1, 0}, {g3, 2, 0}};
/* T1.k: the field k Ei [] holds the number of the selected alternative's item */
static const Item t1k_items[] = {{ia_PRESENT, 20, 0}, {ib_PRESENT, 10, 0}, {ic_PRESENT, 30, 0}};
static const Item t2k_items[] = {{g1_PRESENT, 5, 0}, {g2_PRESENT, 1, 0}, {g3_PRESENT, 2, 0}};
/* Alt: m1 { ma [10], mb [20] }, m2 { na2 [20], nb2 [10] }: mirrored numbers */
static const Item alt1_items[] = {{ma, 10, 0}, {mb, 20, 0}};
static const Item alt2_items[] = {{na2, 20, 0}, {nb2, 10, 0}};
/* Col: a.b-c { ia [40] } (ib, ic: their values), a-b.c { ia [50], ib [60] } (ic: its value) */
static const Item colbc_items[] = {{ia, 40, 0}, {ib, 1, 0}, {ic, 3, 0}};
static const Item colc_items[] = {{ia, 50, 0}, {ib, 60, 0}, {ic, 3, 0}};
#ifdef WIDE64
/* W64: pos-int 64 { wa [18446744073709551615], wb [3], wc [9223372036854775808] } */
static const Item w64_items[] = {{wa, 18446744073709551615ULL, 0}, {wb, 3, 0}, {wc, 9223372036854775808ULL, 0}};
static const unsigned long long w64_samples[] = {0, 9223372036854775807ULL, 18446744073709551614ULL, 0x8000000000000003ULL};
#endif

int main(void)
{
    const Field fields[] = {
        FIELD("Ei", Ei, 0, 8, POS, ei_items, ERR_ACN_DECODE_EI, ERR_ACN_ENCODE_EI, Ei_base, Ei),
        FIELD("Big", Big, 0, 16, POS, big_items, ERR_ACN_DECODE_BIG, ERR_ACN_ENCODE_BIG, Big_base, Big),
        FIELD("Sub", Sub, 0, 8, POS, sub_items, ERR_ACN_DECODE_SUB, ERR_ACN_ENCODE_SUB, Sub_base, Sub),
        FIELD("Sub2", Sub2, 0, 8, POS, sub2_items, ERR_ACN_DECODE_SUB2, ERR_ACN_ENCODE_SUB2, Sub2_base, Sub2),
        FIELD("Con", Con, 0, 8, POS, con_items, ERR_ACN_DECODE_CON, ERR_ACN_ENCODE_CON, Con_base, Con),
        FIELD("ConN", ConN, 0, 8, POS, conn_items, ERR_ACN_DECODE_CONN, ERR_ACN_ENCODE_CONN, ConN_base, ConN),
        FIELD("One", One, 0, 0, POS, one_items, ERR_ACN_DECODE_ONE, ERR_ACN_ENCODE_ONE, One_base, One),
        FIELD("OneF", OneF, 0, 8, POS, onef_items, ERR_ACN_DECODE_ONEF, ERR_ACN_ENCODE_ONEF, OneF_base, OneF),
        FIELD("Bcd", Bcd, 0, 8, BCD, bcd_items, ERR_ACN_DECODE_BCD, ERR_ACN_ENCODE_BCD, Bcd_base, Bcd),
        FIELD("Asc", Asc, 0, 24, ASC, asc_items, ERR_ACN_DECODE_ASC, ERR_ACN_ENCODE_ASC, Asc_base, Asc),
        FIELDS("Le", Le, 0, 32, LE32, le_items, ERR_ACN_DECODE_LE, ERR_ACN_ENCODE_LE, Le_base, Le, le_samples, N(le_samples)),
        FIELD("Sgn", Sgn, 0, 8, TWOS, sgn_items, ERR_ACN_DECODE_SGN, ERR_ACN_ENCODE_SGN, Sgn_base, Sgn),
        FIELD("S.x", S, 0, 8, POS, sx_items, ERR_ACN_DECODE_S_X, ERR_ACN_ENCODE_S_X, S_base, Sx),
        FIELD("S.y", S, 8, 8, POS, sy_items, ERR_ACN_DECODE_S_Y, ERR_ACN_ENCODE_S_Y, S_base, Sy),
        FIELD("S.z", S, 16, 8, POS, sz_items, ERR_ACN_DECODE_S_Z, ERR_ACN_ENCODE_S_Z, S_base, Sz),
        FIELD("S.w[0]", S, 24, 8, POS, sw_items, ERR_ACN_DECODE_S_W_ELM, ERR_ACN_ENCODE_S_W_ELM, S_base, Sw0),
        FIELD("S.w[1]", S, 32, 8, POS, sw_items, ERR_ACN_DECODE_S_W_ELM, ERR_ACN_ENCODE_S_W_ELM, S_base, Sw1),
        FIELD("S.r", S, 40, 8, POS, ei_items, ERR_ACN_DECODE_EI, ERR_ACN_ENCODE_EI, S_base, Sr),
        FIELD("S.c", S, 48, 8, POS, gx_items, ERR_ACN_DECODE_S_C, ERR_ACN_ENCODE_S_C, S_base, Sc),
        FIELD("T1.k", T1, 0, 8, POS, t1k_items, ERR_ACN_DECODE_T1_K, 0, T1_base, T1k),
        FIELD("T1.x", T1, 16, 8, POS, ei_items, ERR_ACN_DECODE_EI, ERR_ACN_ENCODE_EI, T1_base, T1x),
        FIELD("T2.k", T2, 0, 8, POS, t2k_items, ERR_ACN_DECODE_T2_K, 0, T2_base, T2k),
        FIELD("T2.x", T2, 16, 8, POS, gx_items, ERR_ACN_DECODE_T2_X, ERR_ACN_ENCODE_T2_X, T2_base, T2x),
        FIELD("Alt.m1", Alt, 1, 8, POS, alt1_items, ERR_ACN_DECODE_ALT_M1, ERR_ACN_ENCODE_ALT_M1, Alt_base, Alt1),
        FIELD("Alt.m2", Alt, 1, 8, POS, alt2_items, ERR_ACN_DECODE_ALT_M2, ERR_ACN_ENCODE_ALT_M2, Alt2_base, Alt2),
        FIELD("Col.a.b-c", Col, 0, 8, POS, colbc_items, ERR_ACN_DECODE_COL_A_B_C, ERR_ACN_ENCODE_COL_A_B_C, Col_base, Colbc),
        FIELD("Col.a-b.c", Col, 8, 8, POS, colc_items, ERR_ACN_DECODE_COL_A_B_C_2, ERR_ACN_ENCODE_COL_A_B_C_2, Col_base, Colc),
#ifdef WIDE64
        FIELDS("W64", W64, 0, 64, POS, w64_items, ERR_ACN_DECODE_W64, ERR_ACN_ENCODE_W64, W64_base, W64, w64_samples, N(w64_samples)),
#endif
    };
    for (int i = 0; i < N(fields); i++) check_field(&fields[i]);
    if (failures > 0) {
        printf("045 wire rows: %d of %ld failed\n", failures, rows);
        return 1;
    }
    printf("045 wire rows OK (%ld)\n", rows);
    return 0;
}
