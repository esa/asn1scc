/* 063.asn1 / 063w.asn1 (cycle dp1, q/issues.md Issue 470), run by v4Tests/scripts/runWireTests.sh: reads the rows of
   063_model.py, prints what the encoder writes and what the decoder makes of the bytes and of changed bytes (the format is in
   the model); 063_wire_test.adb prints the same. Checked here, not printed: every shorter buffer is refused with the
   position inside it (heap blocks of the exact size, ASan), and an encoder that hands its stream out in chunks of 1 to 40
   octets (pushData) writes the same bytes or fails. NO_W: without 063w (word size 4). */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "063.h"
#ifndef NO_W
#include "063w.h"
#endif

static const byte Flip[24] = {0x01, 0x02, 0x04, 0x08, 0x10, 0x20, 0x40, 0x80, 0xFF, 0x03, 0x06, 0x0F,
                              0xF0, 0x10, 0x11, 0x12, 0x13, 0x18, 0x81, 0x90, 0x99, 0x30, 0x07, 0x70};
static int bad = 0;
static byte pushed[40000];
static long nPushed;
void pushData(BitStream* s, void* prm) {
    (void)prm;
    memcpy(pushed + nPushed, s->buf, (size_t)s->count);
    nPushed += s->count;
    memset(s->buf, 0, (size_t)s->count);
}
void fetchData(BitStream* s, void* prm) { (void)s; (void)prm; }

static long endBit(const BitStream* s) { return s->currentByte * 8 + s->currentBit; }
static void put(const byte* b, long bits) {
    long n = (bits + 7) / 8;
    unsigned long sum = 0;
    for (long k = 0; k < n; k++) {
        if (k < 24) printf("%02X", b[k]);
        sum += b[k];
    }
    printf("#%lu", sum);
}
static byte* zeros(long n) {
    byte* p = (byte*)calloc((size_t)(n ? n : 1), 1);
    if (!p) exit(2);
    return p;
}

/* a stream of n octets whose first off bits are 1 */
static void start(BitStream* s, byte* buf, long n, int off) {
    BitStream_Init(s, buf, n);
    for (int k = 0; k < off; k++) BitStream_AppendBit(s, 1);
}

#define CODEC(T)                                                                                                        \
static void dec_##T(const byte* bytes, long len, int off, const T* sent, const char* tag) {                             \
    static T v;                                                                                                         \
    long full = (off + T##_REQUIRED_BITS_FOR_ACN_ENCODING + 7) / 8; /* the room the Ada decoders require */             \
    byte* m = zeros(full);                                                                                              \
    BitStream s;                                                                                                        \
    int err = 0;                                                                                                        \
    flag bit;                                                                                                           \
    memcpy(m, bytes, (size_t)len);                                                                                      \
    BitStream_AttachBuffer(&s, m, full);                                                                                \
    for (int k = 0; k < off; k++) (void)BitStream_ReadBit(&s, &bit);                                                    \
    memset(&v, 0, sizeof v);                                                                                            \
    if (T##_ACN_Decode(&v, &s, &err)) {                                                                                 \
        long cap = (T##_REQUIRED_BITS_FOR_ACN_ENCODING + 7) / 8;                                                        \
        byte* again = zeros(cap);                                                                                       \
        BitStream e;                                                                                                    \
        printf("%s 1 %ld %s ", tag, endBit(&s), sent && T##_Equal(&v, sent) ? "equal" : "other");                       \
        start(&e, again, cap, 0);                                                                                       \
        if (T##_ACN_Encode(&v, &e, &err, TRUE)) put(again, endBit(&e)); else printf("FAILED");                          \
        printf("\n");                                                                                                   \
        free(again);                                                                                                    \
    } else                                                                                                              \
        printf("%s 0 %ld\n", tag, endBit(&s));                                                                          \
    free(m);                                                                                                            \
}                                                                                                                       \
static void enc_##T(const T* v, const char* tag) {                                                                      \
    for (int off = 0; off <= 3; off += 3) {                                                                             \
        long cap = (off + T##_REQUIRED_BITS_FOR_ACN_ENCODING + 7) / 8, len;                                             \
        byte* buf = zeros(cap);                                                                                         \
        BitStream s;                                                                                                    \
        int err = 0;                                                                                                    \
        start(&s, buf, cap, off);                                                                                       \
        printf("E %s +%d ", tag, off);                                                                                  \
        if (!T##_ACN_Encode(v, &s, &err, TRUE)) {                                                                       \
            printf("FAILED\n");                                                                                         \
            free(buf);                                                                                                  \
            continue;                                                                                                   \
        }                                                                                                               \
        printf("%ld ", endBit(&s));                                                                                     \
        put(buf, endBit(&s));                                                                                           \
        printf("\n");                                                                                                   \
        len = (endBit(&s) + 7) / 8;                                                                                     \
        dec_##T(buf, len, off, v, "same");                                                                              \
        for (long p = 0; len < 2000 && p < 24 * 24 && p / 24 < len; p++) {                                              \
            char what[32];                                                                                              \
            buf[p / 24] ^= Flip[p % 24];                                                                                \
            sprintf(what, "%ld", p);                                                                                    \
            dec_##T(buf, len, off, v, what);                                                                            \
            buf[p / 24] ^= Flip[p % 24];                                                                                \
        }                                                                                                               \
        for (long n = 1; len < 2000 && n < len; n++) {                                                                  \
            byte* few = zeros(n);                                                                                       \
            BitStream e;                                                                                                \
            start(&e, few, n, off);                                                                                     \
            if (T##_ACN_Encode(v, &e, &err, TRUE) || endBit(&e) > n * 8) {                                              \
                printf("E %s +%d: %ld of %ld octets accepted, position %ld\n", tag, off, n, len, endBit(&e));           \
                bad = 1;                                                                                                \
            }                                                                                                           \
            free(few);                                                                                                  \
        }                                                                                                               \
        for (long n = 1; n <= 40; n++) {                                                                                \
            byte* chunk = zeros(n);                                                                                     \
            BitStream e;                                                                                                \
            nPushed = 0;                                                                                                \
            start(&e, chunk, n, off);                                                                                   \
            e.pushDataPrm = &nPushed;                                                                                   \
            if (T##_ACN_Encode(v, &e, &err, TRUE)) {                                                                    \
                memcpy(pushed + nPushed, chunk, (size_t)n);                                                             \
                streamed++;                                                                                             \
                if (memcmp(pushed, buf, (size_t)len) != 0) {                                                            \
                    printf("E %s +%d: other bytes in chunks of %ld octets\n", tag, off, n);                             \
                    bad = 1;                                                                                            \
                }                                                                                                       \
            }                                                                                                           \
            free(chunk);                                                                                                \
        }                                                                                                               \
        free(buf);                                                                                                      \
    }                                                                                                                   \
}
static long streamed = 0;

#define ALL(F) F(OB8) F(QU2) F(IL16) F(TS3) F(CB12) F(OL16) F(PS3) F(PL32) F(PL64) F(SB12) F(SU2) F(SS3) F(SL32) \
    F(FB1) F(FS2) F(FL16) F(AB12) F(AU2) F(AS3) F(AL32) F(EL64) F(MB8) F(MS3) F(NL16) F(NS3) F(NL64) F(NB36)
#ifndef NO_W
#define ALL_W(F) F(OB76) F(OB80) F(OU19) F(OU20) F(PS20) F(NB68) F(NU10)
#else
#define ALL_W(F)
#endif
ALL(CODEC) ALL_W(CODEC)

static int octet(int k) { return (0xA0 + k * 7) & 255; }
#define OCTETS(FLD, N) do { (FLD).nCount = (N); for (int k = 0; k < (N); k++) (FLD).arr[k] = (byte)octet(k); } while (0)
#define ALT(ITEM, K, A, B, C) do { (ITEM).kind = (K) == 0 ? A##_PRESENT : (K) == 1 ? B##_PRESENT : C##_PRESENT;          \
        if ((K) == 0) (ITEM).u.A = 9; else if ((K) == 1) (ITEM).u.B = 0xC5; } while (0)
#define ITEM3(ITEM, K, A, B, C) do { (ITEM).kind = (K) == 0 ? A##_PRESENT : (K) == 1 ? B##_PRESENT : C##_PRESENT;        \
        if ((K) == 0) (ITEM).u.A = 0xC5; else if ((K) == 1) (ITEM).u.B = 0xC5; else (ITEM).u.C = 0xC5; } while (0)

/* the value (a, b, c) of each type */
#define FILL(T, SET) static void fill_##T(T* v, int a, int b, int c) { (void)a; (void)b; (void)c; SET; }
#define SIZED(T) FILL(T, OCTETS(v->p.data, a))
SIZED(OB8) SIZED(OL16) SIZED(MB8) SIZED(MS3)
FILL(QU2, v->p.data.nCount = a; for (int k = 0; k < a; k++) v->p.data.arr[k] = (asn1SccUint)(k & 15))
FILL(IL16, for (int k = 0; k < a; k++) v->p.data[k] = (char)('A' + k % 26))
FILL(TS3, v->p.data.nCount = a; for (int k = 0; k < a; k++) if (k % 3) v->p.data.arr[k / 8] |= (byte)(0x80 >> (k % 8)))
FILL(CB12, OCTETS(v->p.data.v, a))
FILL(PS3, ALT(v->p.item, a, a, b, c))
FILL(PL32, ALT(v->p.item, a, a, b, c))
FILL(PL64, ALT(v->p.item, a, a, b, c))
#define SHARED(T) FILL(T, OCTETS(v->p.data, a); OCTETS(v->q.data, b))
SHARED(SB12) SHARED(SU2) SHARED(SS3) SHARED(SL32)
FILL(FB1, v->exist.p = b & 1; OCTETS(v->p.data, a))
FILL(FS2, v->exist.p = b & 1; ALT(v->p.item, a, a, b, c))
FILL(FL16, v->exist.p = b & 1; ALT(v->p.item, a, a, b, c))
#define HOLDER(T) FILL(T, v->exist.h = b & 1; v->h.y = 3; v->exist.p = c & 1; OCTETS(v->p.data, a))
HOLDER(AB12) HOLDER(AU2) HOLDER(AS3) HOLDER(AL32)
FILL(EL64, v->arr.nCount = 3; OCTETS(v->arr.arr[0].p.data, a); OCTETS(v->arr.arr[1].p.data, b); OCTETS(v->arr.arr[2].p.data, c))
FILL(NL16, v->p.item.kind = eo_PRESENT; v->p.item.u.eo = 0xC5)
FILL(NS3, v->p.item.kind = eo_PRESENT; v->p.item.u.eo = 0xC5)
FILL(NL64, ITEM3(v->p.item, a, ia, ib, ic))
FILL(NB36, ITEM3(v->p.item, a, ia, ib, ic))
#ifndef NO_W
SIZED(OB76) SIZED(OB80) SIZED(OU19) SIZED(OU20)
FILL(PS20, ALT(v->p.item, a, wa, wb, wc))
FILL(NB68, ITEM3(v->p.item, a, ja, jb, jc))
FILL(NU10, ITEM3(v->p.item, a, ja, jb, jc))
#endif

#define RUN_E(T) if (strcmp(name, #T) == 0) { static T v; memset(&v, 0, sizeof v); v.x = 5; v.z = 21; fill_##T(&v, a, b, c); enc_##T(&v, tag); return; }
#define RUN_D(T) if (strcmp(name, #T) == 0) { dec_##T(bytes, len, off, NULL, tag); return; }
static void encodeRow(const char* name, int a, int b, int c) {
    char tag[64];
    sprintf(tag, "%s %d %d %d", name, a, b, c);
    ALL(RUN_E) ALL_W(RUN_E)
    printf("no type %s\n", name);
    bad = 1;
}
static void decodeRow(const char* name, const char* text, int off) {
    static char tag[400];
    byte bytes[128];
    long len = (long)strlen(text) / 2;
    for (long k = 0; k < len; k++) {
        char two[3] = {text[2 * k], text[2 * k + 1], 0};
        bytes[k] = (byte)strtol(two, NULL, 16);
    }
    sprintf(tag, "D %s %s %d", name, text, off);
    ALL(RUN_D) ALL_W(RUN_D)
    printf("no type %s\n", name);
    bad = 1;
}

int main(void) {
    static char line[512], name[16], text[300];
    int a, b, c;
    while (fgets(line, sizeof line, stdin)) {
        if (sscanf(line, "E %15s %d %d %d", name, &a, &b, &c) == 4) encodeRow(name, a, b, c);
        else if (sscanf(line, "D %15s %299s %d", name, text, &a) == 3) decodeRow(name, text, a);
        else { printf("row not understood: %s", line); bad = 1; }
    }
    if (streamed == 0) { printf("no value was encoded in chunks\n"); bad = 1; }
    return bad;
}
