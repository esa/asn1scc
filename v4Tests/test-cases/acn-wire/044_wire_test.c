/* Checks of 044.asn1 / 044.acn (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2, without and with -eee 1:
   the same rows; ASan / UBSan; cycle en1). Without encode-values an ENUMERATED item is written as its enumeration
   index (X.691 13.1: the position after sorting the items by value, the number uPER writes); before, the declaration
   position (Q q1 00, now 10). Rows as in 043_wire_test.c: encoded from start bits 0 and 3 into a buffer of exactly
   (start + REQUIRED_BITS + 7) / 8 octets (TRUE, error code 0, end bit and bits pinned, nothing after the end), decoded
   from the written octets (TRUE, Equal, end bit); rejection rows: FALSE, the error code and the stream position. The
   Ada twin 044_wire_test.adb checks the same rows (not the validator rows: its _aux decoders do not validate). */
#include <setjmp.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "044.h"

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

CODEC(P)
CODEC(Q)
CODEC(QR)
CODEC(QS)
CODEC(QI)
CODEC(QV)
CODEC(KA)
CODEC(N)
CODEC(S)
CODEC(T1)
CODEC(T2)
CODEC(T3)
CODEC(T4)
CODEC(T5)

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

#define ALT(v, kd, alt, val) ((v).kind = kd, (v).u.alt = (val))

/* encoding v (constraints checked) fails with err, nothing written */
static void enc_reject_(const char* name, const Codec* c, const void* v, int err)
{
    byte buf[4] = {0};
    BitStream s;
    int e = 0;
    cur_name = name;
    cur_off = 0;
    BitStream_Init(&s, buf, (int)sizeof buf);
    CHECK(!c->enc(v, &s, &e, TRUE));
    CHECK(e == err);
    CHECK(bit_pos(&s) == 0);
}

static void enc_reject(const char* name, const Codec* c, const void* v, int err)
{
    RUN(enc_reject_(name, c, v, err));
}

int main(void)
{
    /* P ::= ENUMERATED { p1(1), p2(0) }, not named in the .acn: 1 bit, p2 0, p1 1 */
    {
        P v;
        v = p1; row("P p1", &P_codec, &v, "1");
        v = p2; row("P p2", &P_codec, &v, "0");
    }
    /* Q ::= ENUMERATED { q1(5), q2(1), q3(3) }, Q []: 2 bits, q2 0, q3 1, q1 2 */
    {
        Q v;
        v = q1; row("Q q1", &Q_codec, &v, "10");
        v = q2; row("Q q2", &Q_codec, &v, "00");
        v = q3; row("Q q3", &Q_codec, &v, "01");
        reject("Q index 3", &Q_codec, "11", ERR_ACN_DECODE_Q, 2);
    }
    /* QR ::= Q, QR []: Q's numbers */
    {
        QR v;
        v = q1; row("QR q1", &QR_codec, &v, "10");
        v = q2; row("QR q2", &QR_codec, &v, "00");
        v = q3; row("QR q3", &QR_codec, &v, "01");
    }
    /* QS [encoding pos-int, size 8] without encode-values: the index in 8 bits */
    {
        QS v;
        v = s1; row("QS s1", &QS_codec, &v, "00000010");
        v = s2; row("QS s2", &QS_codec, &v, "00000000");
        v = s3; row("QS s3", &QS_codec, &v, "00000001");
        reject("QS 3", &QS_codec, "00000011", ERR_ACN_DECODE_QS, 8);
    }
    /* QI [encoding pos-int, size 8] { i1 [9], i2 [11] } without encode-values: the item numbers are ignored */
    {
        QI v;
        v = i1; row("QI i1", &QI_codec, &v, "00000010");
        v = i2; row("QI i2", &QI_codec, &v, "00000000");
        v = i3; row("QI i3", &QI_codec, &v, "00000001");
    }
    /* QV [encode-values, encoding pos-int, size 8]: the values (unchanged) */
    {
        QV v;
        v = v1; row("QV v1", &QV_codec, &v, "00000101");
        v = v2; row("QV v2", &QV_codec, &v, "00000001");
        v = v3; row("QV v3", &QV_codec, &v, "00000011");
    }
    /* KA ::= ENUMERATED { k1, k2(10), k3 }: automatic numbering k1 0, k3 1, k2 10 */
    {
        KA v;
        v = k1; row("KA k1", &KA_codec, &v, "00");
        v = k2; row("KA k2", &KA_codec, &v, "10");
        v = k3; row("KA k3", &KA_codec, &v, "01");
    }
    /* N ::= ENUMERATED { n1(100), n2(-5), n3(7), n4(0) } (n1 | n2 | n3): the index counts n4 (n2 0, n4 1, n3 2, n1 3) */
    {
        N v;
        v = n1; row("N n1", &N_codec, &v, "11");
        v = n2; row("N n2", &N_codec, &v, "00");
        v = n3; row("N n3", &N_codec, &v, "10");
        v = n4; enc_reject("N n4", &N_codec, &v, ERR_N);
        reject("N index 1", &N_codec, "01", ERR_N, 2);
    }
    /* S: a P, b ENUMERATED { z1(1), z2(0) } (no child specification), c QR, d QS */
    {
        S v;
        v.a = p1; v.b = S_b_z1; v.c = q1; v.d = s1;
        row("S 1", &S_codec, &v, "1 1 10 00000010");
        v.a = p2; v.b = S_b_z2; v.c = q2; v.d = s3;
        row("S 2", &S_codec, &v, "0 0 00 00000001");
    }
    /* T1: k Q [] determinant of item, written as the component x */
    {
        T1 v;
        T1_Initialize(&v);
        ALT(v.item, q1_PRESENT, q1, 3); v.x = q1;
        row("T1 q1", &T1_codec, &v, "10 00000011 10");
        ALT(v.item, q2_PRESENT, q2, 6); v.x = q3;
        row("T1 q2", &T1_codec, &v, "00 00000110 01");
        ALT(v.item, q3_PRESENT, q3, 7); v.x = q2;
        row("T1 q3", &T1_codec, &v, "01 00000111 00");
        reject("T1 k index 3", &T1_codec, "11 00000011 10", ERR_ACN_DECODE_T1_K, 2);
    }
    /* T2: k Q [encoding pos-int, size 8], properties of its own: the index in 8 bits */
    {
        T2 v;
        T2_Initialize(&v);
        ALT(v.item, q1_PRESENT, q1, 3); v.x = q1;
        row("T2 q1", &T2_codec, &v, "00000010 00000011 10");
        ALT(v.item, q3_PRESENT, q3, 6); v.x = q3;
        row("T2 q3", &T2_codec, &v, "00000001 00000110 01");
    }
    /* T3: k QR [] through the chain */
    {
        T3 v;
        T3_Initialize(&v);
        ALT(v.item, q1_PRESENT, q1, 3); v.x = q1;
        row("T3 q1", &T3_codec, &v, "10 00000011 10");
        ALT(v.item, q2_PRESENT, q2, 6); v.x = q2;
        row("T3 q2", &T3_codec, &v, "00 00000110 00");
    }
    /* T4 / T5: k Q [] / k Q [encoding pos-int, size 8] determinant of an OPTIONAL item: absent, k writes the number of
       Q's first declared item q1 (its index 2; the legacy default q1, the --acn-v2 fallback number); before, 0 */
    {
        T4 v;
        T4_Initialize(&v);
        v.exist.item = 0; v.x = q1;
        row("T4 absent", &T4_codec, &v, "0 10 10");
        v.exist.item = 1; ALT(v.item, q3_PRESENT, q3, 6); v.x = q2;
        row("T4 q3", &T4_codec, &v, "1 01 00000110 00");
    }
    {
        T5 v;
        T5_Initialize(&v);
        v.exist.item = 0; v.x = q3;
        row("T5 absent", &T5_codec, &v, "0 00000010 01");
        v.exist.item = 1; ALT(v.item, q1_PRESENT, q1, 3); v.x = q1;
        row("T5 q1", &T5_codec, &v, "1 00000010 00000011 10");
    }
    if (failures > 0) {
        printf("044 wire rows: %d failed\n", failures);
        return 1;
    }
    printf("044 wire rows OK\n");
    return 0;
}
