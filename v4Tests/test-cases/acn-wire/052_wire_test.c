/* Checks of 052.asn1 / 052.acn (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2, plain and -slim, ASan /
   UBSan; q/issues.md Issues 190 / 356, cycle ch1). An ACN-inserted field is encoded with the constraints of its whole
   reference chain, as a component of its type: a row whose c holds the value of k shows the same bits for both. Rows as
   in 047_wire_test.c: encoded from bit 0 and from bit 3 into a buffer of exactly (start + REQUIRED_BITS + 7) / 8 octets
   (TRUE, error code 0, end bit and the hand-written bits pinned, nothing after the end), decoded from the written
   octets (TRUE, Equal, end bit). Received messages that must be rejected: error code and bit position pinned. */
#include <setjmp.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "052.h"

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

CODEC(A1)
CODEC(A2)
CODEC(A3)
CODEC(A4)
CODEC(A5)
CODEC(A6)
CODEC(A7)
CODEC(A8)
CODEC(AX)
CODEC(A9)
CODEC(AA)
CODEC(AB)
CODEC(AC)
CODEC(AG)
CODEC(AH)
CODEC(AI)
CODEC(L1)
CODEC(L2)
CODEC(S1)
CODEC(S2)
CODEC(S3)
CODEC(S4)
CODEC(S5)
CODEC(S6)
CODEC(ES)
CODEC(BS)
CODEC(D1)
CODEC(D2)
CODEC(D3)
CODEC(D4)
CODEC(D5)
CODEC(D6)
CODEC(D7)
CODEC(SH)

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

static void row_(const char* name, const Codec* c, const void* v, const char* expBits)
{
    const int offs[2] = {0, 3};
    cur_name = name;
    for (int r = 0; r < 2; r++) {
        const int off = offs[r];
        const int size = (off + c->reqBits + 7) / 8;
        byte exp[320];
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

static void row(const char* name, const Codec* c, const void* v, const char* expBits)
{
    RUN(row_(name, c, v, expBits));
}

/* with --acn-v2 a CHOICE consumer has a function of its own, whose codes are defined in 052.c, not in 052.h */
#define ANY_CODE (-1)
#ifdef ERR_ACN_DECODE_A9_ALT
#define CODE_A9_ALT ERR_ACN_DECODE_A9_ALT
#define CODE_S3_ALT ERR_ACN_DECODE_S3_ALT
#else
#define CODE_A9_ALT ANY_CODE
#define CODE_S3_ALT ANY_CODE
#endif

/* a received message (the bits given, in exactly that many octets) that the decoder rejects with this code, at this bit */
static void reject_(const char* name, const Codec* c, const char* inBits, int code, int pos)
{
    byte in[64];
    const int n = (bits(inBits, 0, in, (int)sizeof in) + 7) / 8;
    byte* buf = malloc((size_t)n);
    void* dec = malloc(c->size);
    BitStream s;
    int e = 0;
    cur_name = name;
    cur_off = 0;
    CHECK(buf != NULL && dec != NULL);
    memcpy(buf, in, (size_t)n);
    c->init(dec);
    BitStream_AttachBuffer(&s, buf, n);
    CHECK(!c->dec(dec, &s, &e));
    if ((code == ANY_CODE ? e == 0 : e != code) || bit_pos(&s) != pos) {
        fprintf(stderr, "%s: rejected with code %d at bit %d, expected %d at bit %d\n", name, e, bit_pos(&s), code, pos);
        failures++;
    }
    free(dec);
    free(buf);
}

static void reject(const char* name, const Codec* c, const char* inBits, int code, int pos)
{
    RUN(reject_(name, c, inBits, code, pos));
}

/* component c, then n octets AA in FIELD (data or h.data) */
#define DATA_ROW(T, name, cv, FIELD, n, bits)            \
    do {                                                 \
        T v;                                             \
        T##_Initialize(&v);                              \
        v.c = cv;                                        \
        v.FIELD.nCount = n;                              \
        memset(v.FIELD.arr, 0xAA, sizeof v.FIELD.arr);                  \
        row(name, &T##_codec, &v, bits);                 \
    } while (0)

/* string component c, then the CHOICE FIELD (alt or h.alt) with alternative ALT = AA */
#define STR_ROW(T, name, cv, FIELD, ALT, bits)           \
    do {                                                 \
        T v;                                             \
        T##_Initialize(&v);                              \
        strcpy(v.c, cv);                                 \
        v.FIELD.kind = ALT##_PRESENT;                    \
        v.FIELD.u.ALT = 0xAA;                            \
        row(name, &T##_codec, &v, bits);                 \
    } while (0)

#define AA8 "10101010 "

int main(void)
{
    setvbuf(stdout, NULL, _IONBF, 0);
    /* k 2 bits, c 2 bits, data (before: k 4 bits) */
    DATA_ROW(A1, "A1 2", 3, data, 2, "10 11" AA8 AA8);
    DATA_ROW(A1, "A1 0", 1, data, 0, "00 01");
    DATA_ROW(A1, "A1 3", 0, data, 3, "11 00" AA8 AA8 AA8);
    DATA_ROW(A2, "A2 1", 2, data, 1, "0 1" AA8);
    DATA_ROW(A2, "A2 2", 1, data, 2, "1 0" AA8 AA8);
    DATA_ROW(A3, "A3 2", 3, data, 2, "10 11" AA8 AA8);
    /* k 8 bits without a length octet */
    DATA_ROW(A4, "A4 2", 3, data, 2, "00000010 00000011" AA8 AA8);
    DATA_ROW(A5, "A5 2", 3, data, 2, "00000010 00000011" AA8 AA8);
    /* pos-int 8 on the type: the bytes do not depend on the range */
    DATA_ROW(A6, "A6 2", 3, data, 2, "00000010 00000011" AA8 AA8);
    /* the field's local is signed (-5 .. 10), its encoding counts from 0 */
    DATA_ROW(A7, "A7 2", 3, data, 2, "10 11" AA8 AA8);
    /* extension bit, 2 bits; AX has the additions 4..10: a size outside the root has extension bit 1 and an unconstrained
       INTEGER */
    DATA_ROW(A8, "A8 2", 3, data, 2, "0 10 0 11" AA8 AA8);
    DATA_ROW(AX, "AX 2", 3, data, 2, "0 10 0 11" AA8 AA8);
    DATA_ROW(AX, "AX 7", 3, data, 7, "1 00000001 00000111 0 11" AA8 AA8 AA8 AA8 AA8 AA8 AA8);
    DATA_ROW(AX, "AX 10", 7, data, 10,
             "1 00000001 00001010 1 00000001 00000111" AA8 AA8 AA8 AA8 AA8 AA8 AA8 AA8 AA8 AA8);
    {
        A9 v;
        A9_Initialize(&v);
        v.c = 3; v.alt.kind = cb_PRESENT; v.alt.u.cb = 0xAA;
        row("A9 cb", &A9_codec, &v, "10 11" AA8);
        v.c = 0; v.alt.kind = ca_PRESENT; v.alt.u.ca = 5;
        row("A9 ca", &A9_codec, &v, "01 00 00000101");
    }
    {   /* presence bit of o, k (0 = 2), c; o absent: k takes the value of its range nearest to 0 */
        AA v;
        AA_Initialize(&v);
        v.c = 5; v.exist.o = 1; v.o.alt.kind = cb_PRESENT; v.o.alt.u.cb = 0xAA;
        row("AA cb", &AA_codec, &v, "1 01 11" AA8);
        v.c = 3; v.exist.o = 0;
        row("AA absent", &AA_codec, &v, "0 00 01");
    }
    DATA_ROW(AB, "AB 2", 3, data, 2, "10 11" AA8 AA8);
    DATA_ROW(AC, "AC 2", 3, data, 2, "10 11" AA8 AA8);
    /* 2 is in the gap of (0..1 | 6..7) */
    DATA_ROW(AG, "AG 6", 1, data, 6, "110 001" AA8 AA8 AA8 AA8 AA8 AA8);
    DATA_ROW(AG, "AG 2", 6, data, 2, "010 110" AA8 AA8);
    DATA_ROW(AH, "AH 9", 3, data, 9, "1001 0011" AA8 AA8 AA8 AA8 AA8 AA8 AA8 AA8 AA8);
    DATA_ROW(AI, "AI 2", 3, data, 2, "0001 0010" AA8 AA8);
    DATA_ROW(L1, "L1 3", 2, data, 3, "1 0" AA8 AA8 AA8);
    DATA_ROW(L2, "L2 1", 0, data, 1, "1 0" AA8);

    STR_ROW(S1, "S1 bb", "bb", alt, cb, "1100010 1100010 1100010 1100010" AA8);
    STR_ROW(S1, "S1 aa", "xy", alt, ca, "1100001 1100001 1111000 1111001" AA8);
    STR_ROW(S2, "S2 bb", "bb", alt, cb, "01100010 01100010 01100010 01100010" AA8);
    /* NumericString: the index in " 0123456789", 4 bits */
    STR_ROW(S3, "S3 22", "22", alt, cb, "0011 0011 0011 0011" AA8);
    STR_ROW(S3, "S3 11", " 9", alt, ca, "0010 0010 0000 1010" AA8);
    /* 3 bits of length (0 = 1 character) */
    STR_ROW(S4, "S4 bbb", "bbb", alt, cb, "010 1100010 1100010 1100010 010 1100010 1100010 1100010" AA8);
    STR_ROW(S4, "S4 aaa", "z", alt, ca, "010 1100001 1100001 1100001 000 1111010" AA8);
    STR_ROW(S5, "S5 bbb", "z", alt, cb, "01100010 01100010 01100010 00000000 01111010 00000000" AA8);
    STR_ROW(S6, "S6 22", "22", alt, cb, "0011 0011 0011 0011" AA8);

    {   /* the constraint of EB does not apply to the field (3 = e3) */
        ES v;
        ES_Initialize(&v);
        v.c = e2; v.alt.kind = e3_PRESENT; v.alt.u.e3 = 0xAA;
        row("ES e3", &ES_codec, &v, "00000010 00000001" AA8);
    }
    {
        BS v;
        BS_Initialize(&v);
        v.c = TRUE; v.exist.o = 1; v.o = 0xAA;
        row("BS true", &BS_codec, &v, "1 1" AA8);
        v.exist.o = 0;
        row("BS false", &BS_codec, &v, "0 1");
    }

    DATA_ROW(D1, "D1 2", 3, h.data, 2, "10 11" AA8 AA8);
    DATA_ROW(D2, "D2 2", 3, h.data, 2, "10 11" AA8 AA8);
    DATA_ROW(D3, "D3 2", 3, h.data, 2, "00000010 00000011" AA8 AA8);
    DATA_ROW(D4, "D4 2", 3, h.data, 2, "10 11" AA8 AA8);
    DATA_ROW(D5, "D5 3", 5, h.data, 3, "01 11" AA8 AA8 AA8);
    STR_ROW(D6, "D6 bb", "bb", h.alt, cb, "1100010 1100010 1100010 1100010" AA8);
    STR_ROW(D7, "D7 22", "22", h.alt, cb, "0011 0011 0011 0011" AA8);
    {
        SH v;
        SH_Initialize(&v);
        v.c = 3;
        v.da.nCount = 2; memset(v.da.arr, 0xAA, 2);
        v.db.nCount = 2; memset(v.db.arr, 0x55, 2);
        row("SH 2", &SH_codec, &v, "10 11" AA8 AA8 "01010101 01010101");
    }

    /* received messages: k = 3 and one octet of data; k = 5 outside (0..3) in a pos-int field, rejected by the size
       check of its consumer; k = 3 selects no alternative */
    reject("A1 short", &A1_codec, "11 00" AA8 "0000", ERR_ACN_DECODE_A1_DATA, 4);
    reject("A6 k 5", &A6_codec, "00000101 00000011" AA8 AA8 AA8 AA8 AA8, ERR_ACN_DECODE_A6_DATA, 16);
    reject("A9 k 3", &A9_codec, "11 00" AA8, CODE_A9_ALT, 4);
    reject("S3 k 33", &S3_codec, "0100 0100 0011 0011" AA8, CODE_S3_ALT, 16);

    if (failures > 0) {
        printf("052 wire rows: %d failed\n", failures);
        return 1;
    }
    printf("052 wire rows OK\n");
    return 0;
}
