/* Checks of 043.asn1 / 043.acn (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2, with ASan / UBSan;
   Issue 449). An ACN-inserted ENUMERATED field without properties of its own is written as the component x of the
   same type next to it: with the item numbers of the type's ACN, through a reference chain with the chain's merged
   ACN. Rows: encoded from start bits 0 and 3 (8 for the types that align) into a buffer of exactly (start +
   REQUIRED_BITS + 7) / 8 octets: TRUE, error code 0, end bit and bits pinned, nothing after the end; decoded from the
   written octets (TRUE, Equal, end bit). Rejection rows: FALSE, the error code and the stream position pinned. A
   failing row is reported and the next one runs; the exit status is 1 if any row failed. The Ada twin
   043_wire_test.adb checks the same rows. */
#include <setjmp.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "043.h"

static const char* cur_name = "";
static int cur_off = -1;
static int failures = 0;
static jmp_buf row_end;

/* a failed check ends the current row (RUN) */
#define CHECK(c)                                                                          \
    do {                                                                                  \
        if (!(c)) {                                                                       \
            fprintf(stderr, "%s:%d: %s from bit %d: check failed: %s\n", __FILE__,        \
                    __LINE__, cur_name, cur_off, #c);                                     \
            failures++;                                                                   \
            longjmp(row_end, 1);                                                          \
        }                                                                                 \
    } while (0)

#define RUN(call)                                                                         \
    do {                                                                                  \
        if (setjmp(row_end) == 0) call;                                                   \
    } while (0)

typedef struct {
    int reqBits;
    size_t size;
    flag (*enc)(const void*, BitStream*, int*, flag);
    flag (*dec)(void*, BitStream*, int*);
    flag (*eq)(const void*, const void*);
    void (*init)(void*);
} Codec;

#define CODEC(T)                                                                                            \
    static flag T##_enc(const void* v, BitStream* s, int* e, flag c) { return T##_ACN_Encode((const T*)v, s, e, c); } \
    static flag T##_dec(void* v, BitStream* s, int* e) { return T##_ACN_Decode((T*)v, s, e); }               \
    static flag T##_eq(const void* a, const void* b) { return T##_Equal((const T*)a, (const T*)b); }         \
    static void T##_ini(void* v) { T##_Initialize((T*)v); }                                                  \
    static const Codec T##_codec = {T##_REQUIRED_BITS_FOR_ACN_ENCODING, sizeof(T), T##_enc, T##_dec, T##_eq, T##_ini};

CODEC(T1)
CODEC(T2)
CODEC(T2B)
CODEC(T2C)
CODEC(T2D)
CODEC(T3)
CODEC(T3B)
CODEC(T3C)
CODEC(T4)
CODEC(T5)
CODEC(T5B)
CODEC(T6)
CODEC(T6B)
CODEC(T7)
CODEC(T8)
CODEC(T9)
CODEC(T10)
CODEC(T10B)
CODEC(T11)
CODEC(T12)

/* "0101 1..." (blanks ignored) as bits from bit off of out (nOut octets, zeroed first); returns the number of bits */
static int bits(const char* str, int off, byte* out, int nOut)
{
    int n = 0;
    memset(out, 0, (size_t)nOut);
    for (; *str; str++) {
        if (*str == ' ') continue;
        CHECK(*str == '0' || *str == '1');
        CHECK((off + n) / 8 < nOut);
        if (*str == '1') out[(off + n) / 8] |= (byte)(0x80 >> ((off + n) % 8));
        n++;
    }
    return n;
}

static int bit_pos(const BitStream* s) { return (int)(s->currentByte * 8 + s->currentBit); }

/* from start bits 0 and off2 (3, or 8 for a type that aligns: the alignment counts from the start of the stream) */
static void row2_(const char* name, const Codec* c, const void* v, const char* expBits, int off2)
{
    const int offs[2] = {0, off2};
    cur_name = name;
    for (int r = 0; r < 2; r++) {
        const int off = offs[r];
        const int size = (off + c->reqBits + 7) / 8;
        byte exp[16];
        const int end = off + bits(expBits, off, exp, (int)sizeof exp);
        const int used = (end + 7) / 8;
        byte* buf = calloc((size_t)size, 1);
        void* dec = malloc(c->size);
        BitStream s;
        int e = 77;
        cur_off = off;
        CHECK(buf != NULL && dec != NULL);
        CHECK(used <= size);
        BitStream_Init(&s, buf, size);
        s.currentByte = off / 8;
        s.currentBit = off % 8;
        CHECK(c->enc(v, &s, &e, TRUE));
        CHECK(e == 0);
        CHECK(bit_pos(&s) == end);
        CHECK(memcmp(buf, exp, (size_t)used) == 0);
        for (int i = used; i < size; i++) CHECK(buf[i] == 0);
        c->init(dec);
        BitStream_AttachBuffer(&s, buf, used);
        s.currentByte = off / 8;
        s.currentBit = off % 8;
        e = 77;
        CHECK(c->dec(dec, &s, &e));
        CHECK(e == 0);
        CHECK(c->eq(dec, v));
        CHECK(bit_pos(&s) == end);
        free(dec);
        free(buf);
    }
}

static void row2(const char* name, const Codec* c, const void* v, const char* expBits, int off2)
{
    RUN(row2_(name, c, v, expBits, off2));
}

static void row(const char* name, const Codec* c, const void* v, const char* expBits) { row2(name, c, v, expBits, 3); }

/* decoding inBits fails with err, the stream at bit endBit (relative to the start) */
static void reject_(const char* name, const Codec* c, const char* inBits, int err, int endBit)
{
    static const int offs[2] = {0, 3};
    cur_name = name;
    for (int r = 0; r < 2; r++) {
        const int off = offs[r];
        const int size = (off + c->reqBits + 7) / 8;
        byte* buf = calloc((size_t)size, 1);
        void* dec = malloc(c->size);
        BitStream s;
        int e = 77;
        cur_off = off;
        CHECK(buf != NULL && dec != NULL);
        bits(inBits, off, buf, size);
        c->init(dec);
        BitStream_AttachBuffer(&s, buf, size);
        s.currentByte = off / 8;
        s.currentBit = off % 8;
        CHECK(!c->dec(dec, &s, &e));
        CHECK(e == err);
        CHECK(bit_pos(&s) == off + endBit);
        free(dec);
        free(buf);
    }
}

static void reject(const char* name, const Codec* c, const char* inBits, int err, int endBit)
{
    RUN(reject_(name, c, inBits, err, endBit));
}

/* T2 with consumers that want different values of k: the encoder rejects the value */
static void inconsistent_(T2* v)
{
    int e = 77;
    byte buf[16];
    BitStream s;
    cur_name = "T2 inconsistent";
    cur_off = 0;
    BitStream_Init(&s, buf, (int)sizeof buf);
    CHECK(!T2_ACN_Encode(v, &s, &e, TRUE));
#ifdef ERR_ACN_ENCODE_UPDATE_T2_K
    CHECK(e == ERR_ACN_ENCODE_UPDATE_T2_K);
#else
    CHECK(e == ERR_ACN_DET_CONSISTENCY_MISMATCH);
#endif
}

#define ALT(v, kd, alt, val) ((v).kind = kd, (v).u.alt = (val))

int main(void)
{
    /* T1: k E [] is the determinant of item; E [encode-values, pos-int 8] { e1 [5], e2 [7] }: k = x */
    {
        T1 v;
        T1_Initialize(&v);
        ALT(v.item, C_e1_PRESENT, e1, 3); v.x = e1;
        row("T1 e1", &T1_codec, &v, "00000101 00000011 00000101");
        ALT(v.item, C_e2_PRESENT, e2, 6); v.x = e2;
        row("T1 e2", &T1_codec, &v, "00000111 00000110 00000111");
        /* k holding the old numbers 0 / 1, a gap and other values: the field's decoder rejects them */
        static const char* const bad[] = {"00000000", "00000001", "00000110", "00001000", "11111111"};
        for (size_t i = 0; i < sizeof bad / sizeof bad[0]; i++) {
            char in[64];
            snprintf(in, sizeof in, "%s 00000011 00000101", bad[i]);
            reject(in, &T1_codec, in, ERR_ACN_DECODE_T1_K, 8);
        }
    }
    /* T2: one k for item <k> (parameter of type E), item2 [determinant k] and inner <k> (forwarded to cc <p>) */
    {
        T2 v;
        T2_Initialize(&v);
        ALT(v.item, C2_e1_PRESENT, e1, 1); ALT(v.item2, C_e1_PRESENT, e1, 2); ALT(v.inner.cc, C2_e1_PRESENT, e1, 3); v.x = e1;
        row("T2 e1", &T2_codec, &v, "00000101 00000001 00000010 00000011 00000101");
        ALT(v.item, C2_e2_PRESENT, e2, 4); ALT(v.item2, C_e2_PRESENT, e2, 5); ALT(v.inner.cc, C2_e2_PRESENT, e2, 6); v.x = e2;
        row("T2 e2", &T2_codec, &v, "00000111 00000100 00000101 00000110 00000111");
        ALT(v.item2, C_e1_PRESENT, e1, 2);
        RUN(inconsistent_(&v));
    }
    /* T2B: k ED [] (ED ::= E, ED [] { e1 [9], e2 [11] }) passed to a parameter of type E: k holds ED's numbers */
    {
        T2B v;
        T2B_Initialize(&v);
        ALT(v.item, C2_e1_PRESENT, e1, 3); v.x = e1;
        row("T2B e1", &T2B_codec, &v, "00001001 00000011 00001001");
        ALT(v.item, C2_e2_PRESENT, e2, 6); v.x = e2;
        row("T2B e2", &T2B_codec, &v, "00001011 00000110 00001011");
    }
    /* T2C: k E [] passed to a parameter of type ED: k holds E's numbers */
    {
        T2C v;
        T2C_Initialize(&v);
        ALT(v.item, C3_e1_PRESENT, e1, 3); v.x = e1;
        row("T2C e1", &T2C_codec, &v, "00000101 00000011 00000101");
        ALT(v.item, C3_e2_PRESENT, e2, 6); v.x = e2;
        row("T2C e2", &T2C_codec, &v, "00000111 00000110 00000111");
    }
    /* T2D: k ED [] read from inside the component deep (deep [] { item [determinant k] }) */
    {
        T2D v;
        T2D_Initialize(&v);
        ALT(v.deep.item, C_e1_PRESENT, e1, 3); v.x = e1;
        row("T2D e1", &T2D_codec, &v, "00001001 00000011 00001001");
        ALT(v.deep.item, C_e2_PRESENT, e2, 6); v.x = e2;
        row("T2D e2", &T2D_codec, &v, "00001011 00000110 00001011");
    }
    /* T3: k EB [], EB ::= E without ACN of its own: E's numbers */
    {
        T3 v;
        T3_Initialize(&v);
        ALT(v.item, C_e1_PRESENT, e1, 3); v.x = e1;
        row("T3 e1", &T3_codec, &v, "00000101 00000011 00000101");
        ALT(v.item, C_e2_PRESENT, e2, 6); v.x = e2;
        row("T3 e2", &T3_codec, &v, "00000111 00000110 00000111");
    }
    /* T3B: k EP [], EP [] { e1 [9] }: the item list of EP replaces E's, e2 is written as its ASN.1 value 1 */
    {
        T3B v;
        T3B_Initialize(&v);
        ALT(v.item, C_e1_PRESENT, e1, 3); v.x = e1;
        row("T3B e1", &T3B_codec, &v, "00001001 00000011 00001001");
        ALT(v.item, C_e2_PRESENT, e2, 6); v.x = e2;
        row("T3B e2", &T3B_codec, &v, "00000001 00000110 00000001");
    }
    /* T3C: k GX [], GX ::= GY ::= G, GX [] { g1 [] }, GY [] { g2 [11] }, G [...] { g1 [5], g2 [7] }: merged from the
       outer link down (GX's list replaces GY's, its g1 then takes G's 5; g2 is written as its ASN.1 value 1) */
    {
        T3C v;
        T3C_Initialize(&v);
        ALT(v.item, g1_PRESENT, g1, 3); v.x = g1;
        row("T3C g1", &T3C_codec, &v, "00000101 00000011 00000101");
        ALT(v.item, g2_PRESENT, g2, 6); v.x = g2;
        row("T3C g2", &T3C_codec, &v, "00000001 00000110 00000001");
    }
    /* T4: k EC [], EC [encoding pos-int, size 16] over E's pos-int 8: the outer link's size wins */
    {
        T4 v;
        T4_Initialize(&v);
        ALT(v.item, C_e1_PRESENT, e1, 3); v.x = e1;
        row("T4 e1", &T4_codec, &v, "00000000 00000101 00000011 00000000 00000101");
        ALT(v.item, C_e2_PRESENT, e2, 6); v.x = e2;
        row("T4 e2", &T4_codec, &v, "00000000 00000111 00000110 00000000 00000111");
    }
    /* T5: k PB [] after a BOOLEAN, PB [align-to-next byte] over P [encoding pos-int, size 8] (no encode-values: the
       enumeration indexes, X.691 13.1, p2(0) = 0, p1(1) = 1; cycle en1, before the declaration positions): k is aligned
       and 8 bits wide */
    {
        T5 v;
        T5_Initialize(&v);
        v.b = TRUE; ALT(v.item, p1_PRESENT, p1, 3); v.x = p1;
        row2("T5 p1", &T5_codec, &v, "10000000 00000001 00000011 00000001", 8);
        v.b = FALSE; ALT(v.item, p2_PRESENT, p2, 6); v.x = p2;
        row2("T5 p2", &T5_codec, &v, "00000000 00000000 00000110 00000000", 8);
    }
    /* T5B: k A [] after a BOOLEAN, A [encode-values, pos-int 8, align-to-next byte] { a1 [5], a2 [7] }: aligned */
    {
        T5B v;
        T5B_Initialize(&v);
        v.b = TRUE; ALT(v.item, a1_PRESENT, a1, 3); v.x = a1;
        row2("T5B a1", &T5B_codec, &v, "10000000 00000101 00000011 00000101", 8);
        v.b = FALSE; ALT(v.item, a2_PRESENT, a2, 6); v.x = a2;
        row2("T5B a2", &T5B_codec, &v, "00000000 00000111 00000110 00000111", 8);
    }
    /* T6: k E [encoding pos-int, size 8]: properties of its own, nothing of E's ACN (the indexes 0 / 1) */
    {
        T6 v;
        T6_Initialize(&v);
        ALT(v.item, C_e1_PRESENT, e1, 3); v.x = e1;
        row("T6 e1", &T6_codec, &v, "00000000 00000011 00000101");
        ALT(v.item, C_e2_PRESENT, e2, 6); v.x = e2;
        row("T6 e2", &T6_codec, &v, "00000001 00000110 00000111");
    }
    /* T6B: k E [align-to-next byte] after a BOOLEAN: an alignment alone is a property of its own too: aligned 1-bit
       index, nothing of E's ACN */
    {
        T6B v;
        T6B_Initialize(&v);
        v.b = TRUE; ALT(v.item, C_e1_PRESENT, e1, 3); v.x = e1;
        row2("T6B e1", &T6B_codec, &v, "10000000 0 00000011 00000101", 8);
        v.b = TRUE; ALT(v.item, C_e2_PRESENT, e2, 6); v.x = e2;
        row2("T6B e2", &T6B_codec, &v, "10000000 1 00000110 00000111", 8);
    }
    /* T7: H ::= ENUMERATED { h1(5), h2(1) }, H [encoding pos-int, size 8]: the enumeration indexes h2 = 0, h1 = 1 */
    {
        T7 v;
        T7_Initialize(&v);
        ALT(v.item, h1_PRESENT, h1, 3); v.x = h1;
        row("T7 h1", &T7_codec, &v, "00000001 00000011 00000001");
        ALT(v.item, h2_PRESENT, h2, 6); v.x = h2;
        row("T7 h2", &T7_codec, &v, "00000000 00000110 00000000");
    }
    /* T8: J ::= ENUMERATED { j1(5), j2(9) }, J [encode-values, encoding pos-int, size 8]: the ASN.1 values */
    {
        T8 v;
        T8_Initialize(&v);
        ALT(v.item, j1_PRESENT, j1, 3); v.x = j1;
        row("T8 j1", &T8_codec, &v, "00000101 00000011 00000101");
        ALT(v.item, j2_PRESENT, j2, 6); v.x = j2;
        row("T8 j2", &T8_codec, &v, "00001001 00000110 00001001");
    }
    /* T9: k EK [], EK ::= E (e1): the field has E's items (only the component x is constrained), E's numbers */
    {
        T9 v;
        T9_Initialize(&v);
        ALT(v.item, C_e1_PRESENT, e1, 3); v.x = e1;
        row("T9 e1", &T9_codec, &v, "00000101 00000011 00000101");
        ALT(v.item, C_e2_PRESENT, e2, 6); v.x = e1;
        row("T9 e2", &T9_codec, &v, "00000111 00000110 00000101");
    }
    /* T10: M ::= ENUMERATED { m1, m2, m3 } (m1 | m2), M [encoding pos-int, size 8]: the indexes; the field holds m3 */
    {
        T10 v;
        T10_Initialize(&v);
        ALT(v.item, m1_PRESENT, m1, 3); v.x = m1;
        row("T10 m1", &T10_codec, &v, "00000000 00000011 00000000");
        ALT(v.item, m3_PRESENT, m3, 6); v.x = m2;
        row("T10 m3", &T10_codec, &v, "00000010 00000110 00000001");
        reject("T10 k=3", &T10_codec, "00000011 00000110 00000001", ERR_ACN_DECODE_T10_K, 8);
    }
    /* T10B: MV ::= ENUMERATED { v1(0), v2(1), v3(2) } (v1 | v2), MV [encode-values, encoding pos-int, size 8]: the
       values; the field holds v3 */
    {
        T10B v;
        T10B_Initialize(&v);
        ALT(v.item, v1_PRESENT, v1, 3); v.x = v1;
        row("T10B v1", &T10B_codec, &v, "00000000 00000011 00000000");
        ALT(v.item, v3_PRESENT, v3, 6); v.x = v2;
        row("T10B v3", &T10B_codec, &v, "00000010 00000110 00000001");
        reject("T10B k=3", &T10B_codec, "00000011 00000110 00000001", ERR_ACN_DECODE_T10B_K, 8);
    }
    /* T11: O ::= ENUMERATED { o1(4) }, O [encode-values] { o1 [3] }: one number, 0 bits for k and x */
    {
        T11 v;
        T11_Initialize(&v);
        ALT(v.item, o1_PRESENT, o1, 3); v.x = o1;
        row("T11 o1", &T11_codec, &v, "00000011");
    }
    /* T12: HU ::= ENUMERATED { u1(5), u2(1) } without ACN properties: the enumeration indexes in 1 bit (u2 0, u1 1) */
    {
        T12 v;
        T12_Initialize(&v);
        ALT(v.item, u1_PRESENT, u1, 3); v.x = u1;
        row("T12 u1", &T12_codec, &v, "1 00000011 1");
        ALT(v.item, u2_PRESENT, u2, 6); v.x = u2;
        row("T12 u2", &T12_codec, &v, "0 00000110 0");
    }
    if (failures > 0) {
        printf("043 wire rows: %d failed\n", failures);
        return 1;
    }
    printf("043 wire rows OK\n");
    return 0;
}
