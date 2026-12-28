/* Checks of 053.asn1 / 053.acn with 053_types.asn1 / 053_types.acn (run by v4Tests/scripts/runWireTests.sh, legacy and
   --acn-v2, ASan / UBSan; cycle ch1, code review r1, R1). An ACN-inserted field whose type is imported from another module is
   encoded like a component of the type, with the ACN of the type in the other module's ACN file: the field k and the component c
   have the same type and the same properties at their site, and the same bits. Rows as in 052b_wire_test.c. */
#include <setjmp.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "053.h"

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

CODEC(U)
CODEC(V)
CODEC(Y)
CODEC(Y2)
CODEC(Y3)
CODEC(EP)
CODEC(EQ)
CODEC(G)
CODEC(KA)
CODEC(F)
CODEC(EA)
CODEC(EO)
CODEC(EM)
CODEC(SA)
CODEC(NA)
CODEC(BA)
CODEC(ZA)
CODEC(PA)
CODEC(PB)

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
    if (e != code || bit_pos(&s) != pos) {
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
#define ALT_ROW(T, SET_C, FIELD, KIND, ALT, bits, off2)       \
    do {                                                      \
        T v;                                                  \
        T##_Initialize(&v);                                   \
        v.pre = TRUE;                                         \
        SET_C;                                                \
        v.FIELD.kind = KIND##_PRESENT;                        \
        v.FIELD.u.ALT = 0xAA;                                 \
        row(#T " " #ALT, &T##_codec, &v, bits, off2);         \
    } while (0)

#define AA8 "10101010 "

int main(void)
{
    DATA_ROW(U, 2, data, 2, "1 0000000 00000010 00000010" AA8 AA8, 8);
    DATA_ROW(V, 2, data, 2, "1 00000010 00000010" AA8 AA8, 3);
    DATA_ROW(Y, 2, data, 2, "1 0000000 00000010 00000010" AA8 AA8, 8);
    DATA_ROW(Y2, 2, data, 2, "1 00000010 00000010" AA8 AA8, 3);
    DATA_ROW(Y3, 2, data, 2, "1 00000000 00000010 00000000 00000010" AA8 AA8, 3);
    DATA_ROW(G, 2, data, 2, "1 00000010 00000010" AA8 AA8, 3);
    DATA_ROW(KA, 2, data, 2, "1 10 10" AA8 AA8, 3);
    DATA_ROW(F, 2, data, 2, "1 00000010 00000010" AA8 AA8, 3);
    DATA_ROW(PA, 2, p.data, 2, "1 00000010 00000010" AA8 AA8, 3);
    ALT_ROW(EA, v.c = e2, alt, Sel_e2, e2, "1 00000111 00000111" AA8, 3);
    ALT_ROW(EA, v.c = e1, alt, Sel_e1, e1, "1 00000101 00000101" AA8, 3);
    ALT_ROW(EO, v.c = e2, alt, Sel_e2, e2, "1 0000000 00000111 00000111" AA8, 8);
    ALT_ROW(EM, v.c = e2, alt, Sel_e2, e2, "1 0000000 00000111 00000111" AA8, 8);
    ALT_ROW(EP, v.c = e2, alt, Sel_e2, e2, "1 00001001 00001001" AA8, 3);
    ALT_ROW(EQ, v.c = f2, alt, f2, f2, "1 00000100 00000100" AA8, 3);
    ALT_ROW(SA, strcpy(v.c, "bb"), alt, cb, cb, "1 01100010 01100010 01100010 01100010" AA8, 3);
    ALT_ROW(NA, strcpy(v.c, "22"), alt, cb, cb, "1 0011 0011 0011 0011" AA8, 3);
    ALT_ROW(PB, v.c = e2, p, PE_e2, e2, "1 00000111 00000111" AA8, 3);
    {
        BA v;
        BA_Initialize(&v);
        v.pre = TRUE; v.c = TRUE; v.exist.o = 1; v.o = 0xAA;
        row("BA", &BA_codec, &v, "1 11 11" AA8, 3);
        v.c = FALSE; v.exist.o = 0;
        row("BA absent", &BA_codec, &v, "1 00 00", 3);
    }
    {
        ZA v;
        ZA_Initialize(&v);
        v.pre = TRUE; v.x = 0xAA;
        row("ZA", &ZA_codec, &v, "1 1010 1010" AA8, 3);
    }
    /* 6 is no item number of E */
    reject("EA k 6", &EA_codec, "1 00000110 00000111" AA8, ERR_ACN_DECODE_EA_K, 9);
    if (failures > 0) {
        printf("053 wire rows: %d failed\n", failures);
        return 1;
    }
    printf("053 wire rows OK\n");
    return 0;
}
