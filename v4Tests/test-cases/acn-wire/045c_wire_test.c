/* Checks of 045c.asn1 / 045d.asn1 (Issue 466, cycle en2), run by v4Tests/scripts/runWireTests.sh: C, -uPER -ACN,
   legacy and --acn-v2, without and with -eee 1 (the same rows), -std=c99 -pedantic -Werror, ASan / UBSan. With -eee
   the values arrays of the ENUMERATED types are declared in the headers, so the uses before the declaration (Fwd's
   field k of type Kind) and from another input file (D ::= A, Dsub ::= A (a1 | a2), the components of U) compile.
   Rows: values encoded with uPER and ACN (bits pinned, end bit), decoded back (Equal); a value the constraints remove
   rejected by the checked encoder and by the decoder (validator code, stream position). */
#include <stdio.h>
#include <string.h>

#include "045c.h"
#include "045d.h"

static int failures = 0;

#define CHECK(c)                                                                          \
    do {                                                                                  \
        if (!(c)) {                                                                       \
            fprintf(stderr, "%s:%d: %s: check failed: %s\n", __FILE__, __LINE__, name, #c); \
            failures++;                                                                   \
            return;                                                                       \
        }                                                                                 \
    } while (0)

typedef flag (*EncF)(const void*, BitStream*, int*, flag);
typedef flag (*DecF)(void*, BitStream*, int*);
typedef flag (*EqF)(const void*, const void*);

static int bit_pos(const BitStream* s) { return (int)(s->currentByte * 8 + s->currentBit); }

/* "0101 1..." (blanks ignored) into out; returns the number of bits */
static int bits(const char* str, byte* out, int nOut)
{
    int n = 0;
    memset(out, 0, (size_t)nOut);
    for (; *str; str++) {
        if (*str == ' ') continue;
        if (*str == '1') out[n / 8] |= (byte)(0x80 >> (n % 8));
        n++;
    }
    return n;
}

static void row(const char* name, EncF enc, DecF dec, EqF eq, const void* v, size_t size, const char* expBits)
{
    byte buf[32] = {0};
    byte exp[32];
    unsigned char d[64] = {0};
    BitStream s;
    int e = 77;
    const int n = bits(expBits, exp, (int)sizeof exp);
    CHECK(size <= sizeof d);
    BitStream_Init(&s, buf, (int)sizeof buf);
    CHECK(enc(v, &s, &e, TRUE));
    CHECK(e == 0);
    CHECK(bit_pos(&s) == n);
    CHECK(memcmp(buf, exp, (size_t)((n + 7) / 8)) == 0);
    BitStream_AttachBuffer(&s, buf, (n + 7) / 8 > 0 ? (n + 7) / 8 : 1);
    e = 77;
    CHECK(dec(d, &s, &e));
    CHECK(e == 0);
    CHECK(eq(d, v));
    CHECK(bit_pos(&s) == n);
}

static void enc_reject(const char* name, EncF enc, const void* v, int err)
{
    byte buf[32] = {0};
    BitStream s;
    int e = 77;
    BitStream_Init(&s, buf, (int)sizeof buf);
    CHECK(!enc(v, &s, &e, TRUE));
    CHECK(e == err);
}

static void dec_reject(const char* name, DecF dec, size_t size, const char* inBits, int err, int endBit)
{
    byte buf[32];
    unsigned char d[64] = {0};
    BitStream s;
    int e = 77;
    const int n = bits(inBits, buf, (int)sizeof buf);
    CHECK(size <= sizeof d);
    BitStream_AttachBuffer(&s, buf, (n + 7) / 8);
    CHECK(!dec(d, &s, &e));
    CHECK(e == err);
    CHECK(bit_pos(&s) == endBit);
}

#define FUNCS(T)                                                                                                     \
    static flag T##_uenc(const void* v, BitStream* s, int* e, flag c) { return T##_Encode((const T*)v, s, e, c); }   \
    static flag T##_udec(void* v, BitStream* s, int* e) { return T##_Decode((T*)v, s, e); }                          \
    static flag T##_aenc(const void* v, BitStream* s, int* e, flag c) { return T##_ACN_Encode((const T*)v, s, e, c); } \
    static flag T##_adec(void* v, BitStream* s, int* e) { return T##_ACN_Decode((T*)v, s, e); }                      \
    static flag T##_eq(const void* a, const void* b) { return T##_Equal((const T*)a, (const T*)b); }

FUNCS(Fwd)
FUNCS(U)
FUNCS(D)
FUNCS(Dsub)

#define ROWS(nm, T, v, uperBits, acnBits)                                        \
    do {                                                                       \
        row(nm " uPER", T##_uenc, T##_udec, T##_eq, &(v), sizeof(T), uperBits); \
        row(nm " ACN", T##_aenc, T##_adec, T##_eq, &(v), sizeof(T), acnBits);   \
    } while (0)

int main(void)
{
    {
        /* Fwd [] { k Kind [], item [determinant k], tail [] }: k = the index of kb (1) */
        Fwd v;
        Fwd_Initialize(&v);
        v.item.kind = kb_PRESENT; v.item.u.kb = 2; v.tail = TRUE;
        ROWS("Fwd kb", Fwd, v, "01 10 1", "00000001 00000010 1");
        v.item.kind = kc_PRESENT; v.item.u.kc = 3; v.tail = FALSE;
        ROWS("Fwd kc", Fwd, v, "10 11 0", "00000010 00000011 0");
        dec_reject("Fwd k=3", Fwd_adec, sizeof(Fwd), "00000011 00000000 0", ERR_ACN_DECODE_FWD_K, 8);
    }
    {
        /* U { x A, y A (a1), z B, dd D, s Dsub }; A { a1(3), a2(1), a3(2) } [encode-values, pos-int 8]
           { a1 [30], a2 [10], a3 [20] }; uPER: the enumeration indexes a2 0, a3 1, a1 2 (y keeps the 2-bit index) */
        U v;
        U_Initialize(&v);
        v.x = a2; v.y = a1; v.z = b2; v.dd = a3; v.s = a1;
        ROWS("U", U, v, "00 10 1 01 10", "00001010 00011110 00000001 00010100 00011110");
        v.x = a1; v.z = b1; v.dd = a2; v.s = a2;
        ROWS("U 2", U, v, "10 10 0 00 00", "00011110 00011110 00000000 00001010 00001010");
    }
    {
        D v = a3;
        Dsub w = a2;
        ROWS("D a3", D, v, "01", "00010100");
        ROWS("Dsub a2", Dsub, w, "00", "00001010");
        w = a3;
        enc_reject("Dsub a3 uPER", Dsub_uenc, &w, ERR_DSUB_2);
        enc_reject("Dsub a3 ACN", Dsub_aenc, &w, ERR_DSUB_2);
        dec_reject("Dsub 20 (a3)", Dsub_adec, sizeof(Dsub), "00010100", ERR_DSUB_2, 8);
        dec_reject("Dsub uPER 01 (a3)", Dsub_udec, sizeof(Dsub), "01", ERR_DSUB_2, 2);
    }
    if (failures > 0) {
        printf("045c wire rows: %d failed\n", failures);
        return 1;
    }
    printf("045c wire rows OK\n");
    return 0;
}
