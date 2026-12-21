/* acn-wire/049 (cycle pw5, q/issues.md Issues 436 / 103): mapped ACN INTEGER fields. Reads the rows of
   049_model.py (input) on stdin: "D <type> <wire value> <hex bytes>" decodes the bytes and prints
   "D <type> <wire> 1 - <bit position> <value>" or "D <type> <wire> 0 <code> <bit position> -"; "E <type> <value>"
   encodes the value and prints "E <type> <value> <hex bytes>". The same source builds for 049.asn1 (word size 8) and
   049b.asn1 (word size 4), with and without -slim (049top.h includes the header of the imported module). */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <inttypes.h>
#include "049top.h"

static long pos(const BitStream *bs) { return bs->currentByte * 8L + bs->currentBit; }

/* the codes every mode defines in the header; a consumer's code (the size field's user, a CONTAINING region) is named
   differently with --acn-v2: OTHER */
static const char *cname(int c) {
#define CODE(n) if (c == n) return #n;
    CODE(ERR_ACN_DECODE_TA_A) CODE(ERR_ACN_DECODE_TS_S) CODE(ERR_ACN_DECODE_TB_B) CODE(ERR_ACN_DECODE_TC_C)
    CODE(ERR_ACN_DECODE_TD_E) CODE(ERR_ACN_DECODE_TZ_Z) CODE(ERR_ACN_DECODE_TN_N) CODE(ERR_ACN_DECODE_TP_P)
    CODE(ERR_ACN_DECODE_TW_W) CODE(ERR_ACN_DECODE_TG_LEN) CODE(ERR_ACN_DECODE_TI_N)
    CODE(ERR_ACN_DECODE_KM) CODE(ERR_ACN_DECODE_TS2_S) CODE(ERR_KM)
    CODE(ERR_K400) CODE(ERR_S100) CODE(ERR_K100) CODE(ERR_K10) CODE(ERR_P300) CODE(ERR_WB)
#undef CODE
    return "OTHER";
}

static void hexout(const byte *b, long bits) {
    long i;
    for (i = 0; i < (bits + 7) / 8; i++) printf("%02X", b[i]);
}

#define DECODER(T, VALUE)                                                                                              \
    static void dec_##T(const char *label, const byte *b, size_t n) {                                                  \
        static byte buf[T##_REQUIRED_BYTES_FOR_ACN_ENCODING + 16];                                                     \
        BitStream bs; T v; int err = 0; flag ok;                                                                       \
        memset(buf, 0, sizeof buf); memcpy(buf, b, n < sizeof buf ? n : sizeof buf); memset(&v, 0, sizeof v);           \
        BitStream_AttachBuffer(&bs, buf, sizeof buf);                                                                  \
        ok = T##_ACN_Decode(&v, &bs, &err);                                                                            \
        if (ok) printf("D " #T " %s 1 - %ld %" PRIdMAX "\n", label, pos(&bs), (intmax_t)(VALUE));                     \
        else printf("D " #T " %s 0 %s %ld -\n", label, cname(err), pos(&bs));                                         \
    }

#define ENCODER(T, SET)                                                                                                \
    static void enc_##T(long long val) {                                                                               \
        static byte buf[T##_REQUIRED_BYTES_FOR_ACN_ENCODING + 16];                                                     \
        BitStream bs; T v; int err = 0;                                                                                \
        memset(buf, 0, sizeof buf); memset(&v, 0, sizeof v); SET; BitStream_Init(&bs, buf, sizeof buf);               \
        if (!T##_ACN_Encode(&v, &bs, &err, TRUE)) { printf("E " #T " %lld FAILED %s\n", val, cname(err)); return; }   \
        printf("E " #T " %lld ", val); hexout(buf, pos(&bs)); printf("\n");                                           \
    }

DECODER(TA, v.a) ENCODER(TA, v.a = (asn1SccUint)val)
DECODER(TS, v.s) ENCODER(TS, v.s = (asn1SccSint)val)
DECODER(TB, v.b) ENCODER(TB, v.b = (asn1SccUint)val)
DECODER(TC, v.c) ENCODER(TC, v.c = (asn1SccUint)val)
DECODER(TD, v.e) ENCODER(TD, v.e = (asn1SccUint)val)
DECODER(TZ, v.z) ENCODER(TZ, v.z = (asn1SccSint)val)
DECODER(TP, v.p) ENCODER(TP, v.p = (asn1SccUint)val)
DECODER(TW, v.w) ENCODER(TW, v.w = (asn1SccUint)val)
DECODER(TN, v.d.nCount) ENCODER(TN, v.d.nCount = (int)val; memset(v.d.arr, 0x5A, sizeof v.d.arr))
DECODER(TG, v.c.v) ENCODER(TG, v.c.v = (asn1SccUint)val)
DECODER(TI, v.d.nCount) ENCODER(TI, v.d.nCount = (int)val; memset(v.d.arr, 0x5A, sizeof v.d.arr))
DECODER(KM, v) ENCODER(KM, v = (asn1SccUint)val)
DECODER(TS2, v.s) ENCODER(TS2, v.s = (asn1SccSint)val)

typedef struct { const char *name; void (*dec)(const char *, const byte *, size_t); void (*enc)(long long); } Codec;
static const Codec codecs[] = {
    {"TA", dec_TA, enc_TA}, {"TS", dec_TS, enc_TS}, {"TB", dec_TB, enc_TB}, {"TC", dec_TC, enc_TC},
    {"TD", dec_TD, enc_TD}, {"TZ", dec_TZ, enc_TZ}, {"TP", dec_TP, enc_TP}, {"TW", dec_TW, enc_TW},
    {"TN", dec_TN, enc_TN}, {"TG", dec_TG, enc_TG}, {"TI", dec_TI, enc_TI}, {"KM", dec_KM, enc_KM},
    {"TS2", dec_TS2, enc_TS2}};

int main(void) {
    char line[256], kind[4], type[8], label[32], hex[128];
    setvbuf(stdout, NULL, _IONBF, 0);
    while (fgets(line, sizeof line, stdin) != NULL) {
        int k = sscanf(line, "%3s %7s %31s %127s", kind, type, label, hex);
        size_t i, found = 0;
        for (i = 0; i < sizeof codecs / sizeof codecs[0]; i++) {
            if (strcmp(codecs[i].name, type) != 0) continue;
            found = 1;
            if (kind[0] == 'D' && k == 4) {
                byte b[64];
                size_t n = strlen(hex) / 2, j;
                for (j = 0; j < n && j < sizeof b; j++) {
                    unsigned x;
                    if (sscanf(hex + 2 * j, "%2x", &x) != 1) { printf("FAILED bad row: %s", line); return 1; }
                    b[j] = (byte)x;
                }
                codecs[i].dec(label, b, j);
            } else if (kind[0] == 'E' && k == 3) {
                codecs[i].enc(strtoll(label, NULL, 10));
            } else {
                printf("FAILED bad row: %s", line);
                return 1;
            }
        }
        if (!found) { printf("FAILED unknown type: %s", line); return 1; }
    }
    return 0;
}
