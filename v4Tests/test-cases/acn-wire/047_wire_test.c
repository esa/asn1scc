/* Checks of 047.asn1 / 047.acn and 047b.asn1 / 047b.acn (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2,
   ASan / UBSan; q/issues.md Issue 457, cycle if1). An ACN-inserted field without properties of its own is encoded as a
   component of its type, with the properties of the whole reference chain: in each SEQUENCE the field k and the
   component c have the same chain type, and a row whose c holds the value of k shows the same bits for both. Rows as in
   044_wire_test.c: encoded from bit 0 and from a second start bit (the alignment counts from the start of the stream)
   into a buffer of exactly (start + REQUIRED_BITS + 7) / 8 octets (TRUE, error code 0, end bit and the hand-written bits
   pinned, nothing after the end), decoded from the written octets (TRUE, Equal, end bit). Before, TI / TJ / TD / TS /
   TN wrote k with the properties of the links above the last one only (uPER), and 047b did not compile. */
#include <setjmp.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "047.h"
#include "047b.h"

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

CODEC(TI)
CODEC(TJ)
CODEC(TK)
CODEC(TD)
CODEC(TS)
CODEC(TN)
CODEC(TO)
CODEC(TB)
CODEC(TZ)
CODEC(TL)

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

/* from start bits 0 and off2 (8 for a type that aligns to a byte, 16 to a word: the alignment counts from the start of
   the stream) */
static void row_(const char* name, const Codec* c, const void* v, const char* expBits, int off2)
{
    const int offs[2] = {0, off2};
    cur_name = name;
    for (int r = 0; r < 2; r++) {
        const int off = offs[r];
        const int size = (off + c->reqBits + 7) / 8;
        byte exp[64];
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


int main(void)
{
    /* TI: IB [align-to-next byte] over I [encoding pos-int, size 8]: k = c = aligned pos-int 8 */
    {
        TI v;
        TI_Initialize(&v);
        v.pre = TRUE; v.c = 2; v.data.nCount = 2; v.data.arr[0] = 0xAA; v.data.arr[1] = 0xBB;
        row("TI 2", &TI_codec, &v, "1 0000000 00000010 00000010 10101010 10111011", 8);
        v.pre = FALSE; v.c = 15; v.data.nCount = 0;
        row("TI 0", &TI_codec, &v, "0 0000000 00000000 00001111", 8);
    }
    /* TJ: J3 [align-to-next byte] / JB [] / J [encoding pos-int, size 8]: the properties of the last link */
    {
        TJ v;
        TJ_Initialize(&v);
        v.pre = TRUE; v.c = 1; v.data.nCount = 1; v.data.arr[0] = 0x5A;
        row("TJ 1", &TJ_codec, &v, "1 0000000 00000001 00000001 01011010", 8);
    }
    /* TK: K3 [align-to-next byte] / KB [encoding pos-int, size 8] / K []: the properties of the middle link (already
       right before) */
    {
        TK v;
        TK_Initialize(&v);
        v.pre = TRUE; v.c = 3; v.data.nCount = 3; v.data.arr[0] = 1; v.data.arr[1] = 2; v.data.arr[2] = 3;
        row("TK 3", &TK_codec, &v, "1 0000000 00000011 00000011 00000001 00000010 00000011", 8);
    }
    /* TD: k IB [] passed to PD <IB:n> (with --acn-v2 written by its patch) */
    {
        TD v;
        TD_Initialize(&v);
        v.pre = TRUE; v.c = 2; v.dd.data.nCount = 2; v.dd.data.arr[0] = 0x11; v.dd.data.arr[1] = 0x22;
        row("TD 2", &TD_codec, &v, "1 0000000 00000010 00000010 00010001 00100010", 8);
    }
    /* TS: SB [align-to-next byte] over S [encoding ASCII] (IA5String (SIZE(2))): k = c = aligned ASCII, 2 octets */
    {
        TS v;
        TS_Initialize(&v);
        v.pre = TRUE; strcpy(v.c, "aa"); v.ch.kind = ca_PRESENT; v.ch.u.ca = 7;
        row("TS aa", &TS_codec, &v, "1 0000000 01100001 01100001 01100001 01100001 00000111", 8);
        v.pre = FALSE; strcpy(v.c, "xy"); v.ch.kind = cb_PRESENT; v.ch.u.cb = 9;
        row("TS bb", &TS_codec, &v, "0 0000000 01100010 01100010 01111000 01111001 00001001", 8);
    }
    /* TN: N3 [align-to-next word] / NB [] / N [encoding ASCII] (NumericString (SIZE(3))) */
    {
        TN v;
        TN_Initialize(&v);
        v.pre = TRUE; strcpy(v.c, "456"); v.ch.kind = cb_PRESENT; v.ch.u.cb = 9;
        row("TN 456", &TN_codec, &v,
            "1 000000000000000 00110100 00110101 00110110 00000000 00110100 00110101 00110110 00001001", 16);
        v.pre = TRUE; strcpy(v.c, "789"); v.ch.kind = ca_PRESENT; v.ch.u.ca = 1;
        row("TN 123", &TN_codec, &v,
            "1 000000000000000 00110001 00110010 00110011 00000000 00110111 00111000 00111001 00000001", 16);
    }
    /* TO: k IB [encoding pos-int, size 16], properties of its own: they win, and IB's alignment is appended (Issue
       471; unchanged) */
    {
        TO v;
        TO_Initialize(&v);
        v.pre = TRUE; v.c = 3; v.data.nCount = 3; v.data.arr[0] = 1; v.data.arr[1] = 2; v.data.arr[2] = 3;
        row("TO 3", &TO_codec, &v, "1 0000000 00000000 00000011 00000011 00000001 00000010 00000011", 8);
    }
    /* TB: B3 [align-to-next byte] / BB [] / B [true-value '11'B, false-value '00'B] (unchanged) */
    {
        TB v;
        TB_Initialize(&v);
        v.pre = TRUE; v.c = TRUE; v.exist.o = 1; v.o = 5;
        row("TB true", &TB_codec, &v, "1 0000000 11 000000 11 00000101", 8);
        v.pre = TRUE; v.c = FALSE; v.exist.o = 0;
        row("TB false", &TB_codec, &v, "1 0000000 00 000000 00", 8);
    }
    /* TZ: Z3 [align-to-next byte] / ZB [] / Z [pattern '1010'B] (unchanged) */
    {
        TZ v;
        TZ_Initialize(&v);
        v.pre = TRUE; v.x = 7;
        row("TZ", &TZ_codec, &v, "1 0000000 1010 0000 1010 00000111", 8);
    }
    /* 047b TL: LB [size 16] over L [encoding pos-int, size 8]: k = c = pos-int big-endian 16 (no alignment) */
    {
        TL v;
        TL_Initialize(&v);
        v.pre = TRUE; v.c = 1; v.data.nCount = 1; v.data.arr[0] = 0xAB;
        row("TL 1", &TL_codec, &v, "1 00000000 00000001 00000000 00000001 10101011", 3);
    }
    if (failures > 0) {
        printf("047 wire rows: %d failed\n", failures);
        return 1;
    }
    printf("047 wire rows OK\n");
    return 0;
}
