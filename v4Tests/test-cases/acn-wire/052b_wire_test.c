/* Checks of 052b.asn1 / 052b.acn (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2, ASan / UBSan;
   q/issues.md Issue 471, cycle ch1). An ACN-inserted field with properties of its own takes the others from its type, as a
   component of the type does: in every SEQUENCE the field k and the component c have the same type and the same
   properties at their site, and a row whose c holds the value of k shows the same bits for both. Rows as in
   052_wire_test.c, from bit 0 and from bit 8 (types that align to a byte) or bit 3. */
#include <setjmp.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "052b.h"
#include "ch1_mappers.h"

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

CODEC(O1)
CODEC(O2)
CODEC(O3)
CODEC(O4)
CODEC(O5)
CODEC(O6)
CODEC(O7)
CODEC(O8)
CODEC(O9)
CODEC(O10)
CODEC(O11)
CODEC(O12)
CODEC(O13)
CODEC(O14)
CODEC(O15)
CODEC(O16)
CODEC(O17)
CODEC(O18)
CODEC(O19)
CODEC(O20)
CODEC(O21)
CODEC(O22)
CODEC(O23)
CODEC(O24)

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

static void row_(const char* name, const Codec* c, const void* v, const char* expBits, int off2)
{
    const int offs[2] = {0, off2};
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

static void row(const char* name, const Codec* c, const void* v, const char* expBits, int off2)
{
    RUN(row_(name, c, v, expBits, off2));
}

/* the value of 052b.acn's mapping function on the wire: twice the value */
asn1SccUint ch1_times2_encode(asn1SccUint v) { return v * 2; }
asn1SccUint ch1_times2_decode(asn1SccUint v) { return v / 2; }

/* pre = TRUE, component c, then n octets AA in FIELD */
#define DATA_ROW(T, cv, FIELD, n, bits, off2)                 \
    do {                                                      \
        T v;                                                  \
        T##_Initialize(&v);                                   \
        v.pre = TRUE;                                         \
        v.c = cv;                                             \
        v.FIELD.nCount = n;                                   \
        memset(v.FIELD.arr, 0xAA, sizeof v.FIELD.arr);        \
        row(#T, &T##_codec, &v, bits, off2);                  \
    } while (0)

/* pre = TRUE, component c (SET_C), then the CHOICE FIELD with alternative ALT = AA */
#define ALT_ROW(T, SET_C, FIELD, ALT, bits, off2)             \
    do {                                                      \
        T v;                                                  \
        T##_Initialize(&v);                                   \
        v.pre = TRUE;                                         \
        SET_C;                                                \
        v.FIELD.kind = ALT##_PRESENT;                         \
        v.FIELD.u.ALT = 0xAA;                                 \
        row(#T " " #ALT, &T##_codec, &v, bits, off2);         \
    } while (0)

#define AA8 "10101010 "

int main(void)
{
    DATA_ROW(O1, 2, data, 2, "1 0000000 00000010 00000010" AA8 AA8, 8);
    DATA_ROW(O2, 2, data, 2, "1 0000000 00000000 00000010 00000000 00000010" AA8 AA8, 8);
    DATA_ROW(O3, 1, data, 1, "1 00000000 00000001 00000000 00000001" AA8, 3);
    DATA_ROW(O8, 1, data, 1, "1 00000001 00000000 00000001 00000000" AA8, 3);
    DATA_ROW(O12, 1, data, 1, "1 00000000 00000001 00000000 00000001" AA8, 3);
    DATA_ROW(O18, 1, data, 1, "1 00000000 00000001 00000000 00000001" AA8, 3);
    DATA_ROW(O14, 2, data, 2, "1 0000000 00000100 00000100" AA8 AA8, 8);
    DATA_ROW(O19, 2, data, 2, "1 00000100 00000100" AA8 AA8, 3);
    DATA_ROW(O20, 2, data, 2, "1 0000000 00000010 00000010" AA8 AA8, 8);
    DATA_ROW(O21, 2, data, 2, "1 0000000 00000000 00000010 00000000 00000010" AA8 AA8, 8);
    DATA_ROW(O22, 2, data, 2, "1 0000000 00000010 00000010" AA8 AA8, 8);
    DATA_ROW(O23, 2, data, 2, "1 0000000 00000010 00000010" AA8 AA8, 8);
    DATA_ROW(O24, 2, data, 2, "1 0000000 00000010 00000010" AA8 AA8, 8);
    DATA_ROW(O15, 2, data, 2, "1 0000000 00000000 00000010 00000000 00000010" AA8 AA8, 8);
    DATA_ROW(O17, 2, p.data, 2, "1 0000000 00000010 00000000 00000010 00000000" AA8 AA8, 8);
    ALT_ROW(O6, v.c = e2, alt, e2, "1 00000111 00000111" AA8, 3);
    ALT_ROW(O6, v.c = e1, alt, e1, "1 00000101 00000101" AA8, 3);
    ALT_ROW(O7, v.c = e2, alt, e2, "1 0000000 00000111 00000111" AA8, 8);
    ALT_ROW(O9, strcpy(v.c, "bb"), alt, cb, "1 0000000 01100010 01100010 01100010 01100010" AA8, 8);
    ALT_ROW(O11, v.c = e2, alt, e2, "1 00000111 00000111" AA8, 3);
    ALT_ROW(O13, strcpy(v.c, "bb"), alt, cb, "1 0000000 01100010 01100010 00000000 01100010 01100010 00000000" AA8, 8);
    ALT_ROW(O16, v.c = e2, p.alt, e2, "1 0000000 00000111 00000111" AA8, 8);
    {
        O4 v;
        O4_Initialize(&v);
        v.pre = TRUE; v.c = TRUE; v.exist.o = 1; v.o = 0xAA;
        row("O4", &O4_codec, &v, "1 0000000 11 000000 11" AA8, 8);
    }
    {
        O5 v;
        O5_Initialize(&v);
        v.pre = TRUE; v.c = TRUE; v.exist.o = 1; v.o = 0xAA;
        row("O5", &O5_codec, &v, "1 0000000 11 000000 11" AA8, 8);
    }
    {
        O10 v;
        O10_Initialize(&v);
        v.pre = TRUE; v.x = 0xAA;
        row("O10", &O10_codec, &v, "1 0000000 1010 0000 1010" AA8, 8);
    }
    if (failures > 0) {
        printf("052b wire rows: %d failed\n", failures);
        return 1;
    }
    printf("052b wire rows OK\n");
    return 0;
}
