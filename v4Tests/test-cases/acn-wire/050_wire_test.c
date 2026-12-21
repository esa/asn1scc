/* acn-wire/050 (cycle pw6, q/issues.md Issue 475): the encoder checks the value a mapping-function returns against the
   values the field's encoding can write. Reads the rows of 050_model.py (input) on stdin: "E <type> <offset> <a> <b>"
   sets the offset of the mapping functions (enc_mappers.c), builds a value of the type from a and b, encodes it and
   prints "E <type> <offset> <a> <b> 1 <bit position> <hex bytes>" or "E <type> <offset> <a> <b> 0 <code> <bit position>".
   The same source builds for 050.asn1 (word size 8) and, with ACN_WIRE_WS4, 050b.asn1 (word size 4); with ACN_WIRE_V2 for the
   --acn-v2 only shapes of 050v2.asn1. A rejection must not set the overflow flag of the stream. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#ifdef ACN_WIRE_WS4
#include "050b.h"
#else
#include "050.h"
#endif
#ifdef ACN_WIRE_V2
#include "050v2.h"
#endif
#include "enc_mappers.h"

static long pos(const BitStream *bs) { return bs->currentByte * 8L + bs->currentBit; }

/* the field codes both modes declare in the header (--acn-v2 declares the code of a field held in a specialised
   function in the .c file only): OTHER */
static const char *cname(int c) {
#define CODE(n) if (c == n) return #n;
    CODE(ERR_ACN_ENCODE_TU8_X) CODE(ERR_ACN_ENCODE_TU16B_X) CODE(ERR_ACN_ENCODE_TU16L_X) CODE(ERR_ACN_ENCODE_TU32B_X)
    CODE(ERR_ACN_ENCODE_TU32L_X) CODE(ERR_ACN_ENCODE_TU64B_X) CODE(ERR_ACN_ENCODE_TU64L_X) CODE(ERR_ACN_ENCODE_TU12_X)
    CODE(ERR_ACN_ENCODE_TS8_X) CODE(ERR_ACN_ENCODE_TS16B_X) CODE(ERR_ACN_ENCODE_TS16L_X) CODE(ERR_ACN_ENCODE_TS32B_X)
    CODE(ERR_ACN_ENCODE_TS32L_X) CODE(ERR_ACN_ENCODE_TS64B_X) CODE(ERR_ACN_ENCODE_TS64L_X) CODE(ERR_ACN_ENCODE_TS12_X)
    CODE(ERR_ACN_ENCODE_TAU_X) CODE(ERR_ACN_ENCODE_TAS_X) CODE(ERR_ACN_ENCODE_TANU_X) CODE(ERR_ACN_ENCODE_TANS_X)
    CODE(ERR_ACN_ENCODE_TBCD_X) CODE(ERR_ACN_ENCODE_TBCDN_X) CODE(ERR_ACN_ENCODE_KM) CODE(ERR_ACN_ENCODE_TN4_N)
    CODE(ERR_ACN_ENCODE_TN8_N) CODE(ERR_ACN_ENCODE_TG_LEN) CODE(ERR_ACN_ENCODE_TF_N) CODE(ERR_ACN_ENCODE_TQ_K)
    CODE(ERR_ACN_ENCODE_TQ2_K) CODE(ERR_ACN_ENCODE_TB1_K) CODE(ERR_ACN_ENCODE_TT_N) CODE(ERR_ACN_ENCODE_TL_L_ELM)
    CODE(ERR_ACN_DET_CONSISTENCY_MISMATCH)
#ifdef ACN_WIRE_V2
    CODE(ERR_ACN_ENCODE_TR_LEN)
#else
    /* legacy only: the code of the field n of the inline PB, the consumers' update code of TT */
    CODE(ERR_ACN_ENCODE_TB1_I_N) CODE(ERR_ACN_ENCODE_UPDATE_TT_N)
#endif
#undef CODE
    return "OTHER";
}

static void hexout(const byte *b, long bits) {
    long i;
    for (i = 0; i < (bits + 7) / 8; i++) printf("%02X", b[i]);
}

static int failed = 0;

#define ENCODER(T, SET)                                                                                                \
    static void enc_##T(const char *row, long long a, long long b) {                                                   \
        static byte buf[T##_REQUIRED_BYTES_FOR_ACN_ENCODING + 16];                                                     \
        BitStream bs; T v; int err = 0; flag ok;                                                                       \
        (void)a; (void)b;                                                                                              \
        memset(buf, 0, sizeof buf); memset(&v, 0, sizeof v); SET; BitStream_Init(&bs, buf, sizeof buf);               \
        ok = T##_ACN_Encode(&v, &bs, &err, FALSE);                                                                     \
        if (ok) { printf("E %s 1 %ld ", row, pos(&bs)); hexout(buf, pos(&bs)); printf("\n"); }                         \
        else printf("E %s 0 %s %ld\n", row, cname(err), pos(&bs));                                                     \
        if (bs.overflow) { printf("FAILED overflow set: %s\n", row); failed = 1; }                                      \
    }

#define DATA(D, N) D.nCount = (int)(N); memset(D.arr, 0x5A, sizeof D.arr)

ENCODER(TU8, v.h = 0xA5; v.x = (asn1SccUint)a) ENCODER(TU16B, v.h = 0xA5; v.x = (asn1SccUint)a)
ENCODER(TU16L, v.h = 0xA5; v.x = (asn1SccUint)a) ENCODER(TU32B, v.h = 0xA5; v.x = (asn1SccUint)a)
ENCODER(TU32L, v.h = 0xA5; v.x = (asn1SccUint)a) ENCODER(TU64B, v.h = 0xA5; v.x = (asn1SccUint)a)
ENCODER(TU64L, v.h = 0xA5; v.x = (asn1SccUint)a) ENCODER(TU12, v.h = 0xA5; v.x = (asn1SccUint)a)
ENCODER(TS8, v.h = 0xA5; v.x = (asn1SccSint)a) ENCODER(TS16B, v.h = 0xA5; v.x = (asn1SccSint)a)
ENCODER(TS16L, v.h = 0xA5; v.x = (asn1SccSint)a) ENCODER(TS32B, v.h = 0xA5; v.x = (asn1SccSint)a)
ENCODER(TS32L, v.h = 0xA5; v.x = (asn1SccSint)a) ENCODER(TS64B, v.h = 0xA5; v.x = (asn1SccSint)a)
ENCODER(TS64L, v.h = 0xA5; v.x = (asn1SccSint)a) ENCODER(TS12, v.h = 0xA5; v.x = (asn1SccSint)a)
ENCODER(TAU, v.h = 0xA5; v.x = (asn1SccUint)a) ENCODER(TAS, v.h = 0xA5; v.x = (asn1SccSint)a)
ENCODER(TANU, v.h = 0xA5; v.x = (asn1SccUint)a) ENCODER(TANS, v.h = 0xA5; v.x = (asn1SccSint)a)
ENCODER(TBCD, v.h = 0xA5; v.x = (asn1SccUint)a) ENCODER(TBCDN, v.h = 0xA5; v.x = (asn1SccUint)a)
ENCODER(TKM, v.h = 0xA5; v.x = (asn1SccUint)a)
ENCODER(TZ0, v.h = 0xA5; DATA(v.d, a)) ENCODER(TN4, v.h = 0xA5; DATA(v.d, a)) ENCODER(TN8, v.h = 0xA5; DATA(v.d, a))
ENCODER(TG, v.h = 0xA5; v.c.v = (asn1SccUint)a)
/* a < 0: d absent */
ENCODER(TF, v.h = 0xA5; if (a >= 0) { v.exist.d = 1; DATA(v.d, a); })
/* a = 1: alternative a (TRUE), else b */
ENCODER(TQ, v.h = 0xA5; if (a == 1) { v.c.kind = TQ_c_a_PRESENT; v.c.u.a = TRUE; } else v.c.kind = TQ_c_b_PRESENT)
ENCODER(TQ2, v.h = 0xA5; if (a == 1) { v.c.kind = CQ_a_PRESENT; v.c.u.a = TRUE; } else v.c.kind = CQ_b_PRESENT)
ENCODER(TQ3, v.h = 0xA5; if (a == 1) { v.c.kind = CQ_a_PRESENT; v.c.u.a = TRUE; } else v.c.kind = CQ_b_PRESENT)
ENCODER(TB1, v.h = 0xA5; DATA(v.i.d, a); DATA(v.i.e, b))
ENCODER(TT, v.h = 0xA5; DATA(v.d, a); DATA(v.e, b))
/* the elements 0, a, 10 */
ENCODER(TL, v.h = 0xA5; v.l.nCount = 3; v.l.arr[0] = 0; v.l.arr[1] = (asn1SccUint)a; v.l.arr[2] = 10)
/* a < 0: c is b (TRUE), else a with the value a; b < 0: o absent, else o with the value b */
ENCODER(TKC, v.h = 0xA5; if (a >= 0) { v.c.kind = TKC_c_a_PRESENT; v.c.u.a = (asn1SccUint)a; } else { v.c.kind = TKC_c_b_PRESENT; v.c.u.b = TRUE; }
             if (b >= 0) { v.exist.o = 1; v.o = (asn1SccUint)b; })
#ifdef ACN_WIRE_V2
/* a = -2: hd absent, d present (3 octets); a = -1: hd and d absent; else hd (v = 0x33) and d of a octets */
ENCODER(TE, v.h = 0xA5; if (a >= 0) { v.exist.hd = 1; v.hd.v = 0x33; v.exist.d = 1; DATA(v.d, a); }
            else if (a == -2) { v.exist.d = 1; DATA(v.d, 3); })
/* a = 1: alternative a (Inner, v = 0x42), else b (Inner2, v = 0x4243) */
ENCODER(TR, v.h = 0xA5; if (a == 1) { v.r.kind = RC_a_PRESENT; v.r.u.a.v = 0x42; } else { v.r.kind = RC_b_PRESENT; v.r.u.b.v = 0x4243; })
#endif

typedef struct { const char *name; void (*enc)(const char *, long long, long long); } Codec;
static const Codec codecs[] = {
    {"TU8", enc_TU8}, {"TU16B", enc_TU16B}, {"TU16L", enc_TU16L}, {"TU32B", enc_TU32B}, {"TU32L", enc_TU32L},
    {"TU64B", enc_TU64B}, {"TU64L", enc_TU64L}, {"TU12", enc_TU12}, {"TS8", enc_TS8}, {"TS16B", enc_TS16B},
    {"TS16L", enc_TS16L}, {"TS32B", enc_TS32B}, {"TS32L", enc_TS32L}, {"TS64B", enc_TS64B}, {"TS64L", enc_TS64L},
    {"TS12", enc_TS12}, {"TAU", enc_TAU}, {"TAS", enc_TAS}, {"TANU", enc_TANU}, {"TANS", enc_TANS},
    {"TBCD", enc_TBCD}, {"TBCDN", enc_TBCDN}, {"TKM", enc_TKM}, {"TZ0", enc_TZ0}, {"TN4", enc_TN4}, {"TN8", enc_TN8},
    {"TG", enc_TG}, {"TF", enc_TF}, {"TQ", enc_TQ}, {"TQ2", enc_TQ2}, {"TQ3", enc_TQ3}, {"TB1", enc_TB1}, {"TT", enc_TT},
    {"TL", enc_TL}, {"TKC", enc_TKC}
#ifdef ACN_WIRE_V2
    , {"TE", enc_TE}, {"TR", enc_TR}
#endif
};

int main(void) {
    char line[256], kind[4], type[8], offs[32];
    long long a, b;
    setvbuf(stdout, NULL, _IONBF, 0);
    while (fgets(line, sizeof line, stdin) != NULL) {
        size_t i, found = 0;
        char row[128];
        if (sscanf(line, "%3s %7s %31s %lld %lld", kind, type, offs, &a, &b) != 5 || kind[0] != 'E') {
            printf("FAILED bad row: %s", line);
            return 1;
        }
        /* the offset (in the signed range of the word size) as the mapping functions take it: modulo 2^64 / 2^32 */
        enc_off_s = (asn1SccSint)strtoll(offs, NULL, 10);
        enc_off_u = (asn1SccUint)enc_off_s;
        snprintf(row, sizeof row, "%s %s %lld %lld", type, offs, a, b);
        for (i = 0; i < sizeof codecs / sizeof codecs[0]; i++) {
            if (strcmp(codecs[i].name, type) != 0) continue;
            found = 1;
            codecs[i].enc(row, a, b);
        }
        if (!found) { printf("FAILED unknown type: %s", line); return 1; }
    }
    return failed;
}
