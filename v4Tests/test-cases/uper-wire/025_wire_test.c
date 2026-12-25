/* uper-wire/025: see 025.asn1. Compiled with the code of 025.asn1 (-DSIGNED_BASE) and of 025b.asn1: both programs print the same bytes */
#include <stdio.h>
#include <string.h>
#include HEADER
#define N(T) T_##T
#define G2(T, S) T##S
#define G(T, S) G2(T, S)

static int failed = 0;
static const unsigned long long vals[] = {7, 127, 128, 255, 256, 65535, 65536, 2147483647ULL, 2147483648ULL, 4294967296ULL, 9223372036854775807ULL};

static long show(const char *name, unsigned long long v, flag ok, int err, const byte *b, const BitStream *s)
{
    long n = ok ? s->currentByte + (s->currentBit > 0) : 0;
    printf("%s %llu %d %d ", name, v, (int)ok, err);
    for (long i = 0; i < n; i++) printf("%02X", b[i]);
    printf("\n");
    return n;
}

/* encode, decode the bytes, and refuse every shorter stream */
#define ONE(T, ENC, v) do { N(T) x = (N(T))(v), y = 0; BitStream s; byte b[40] = {0}; int e = 0; flag r; \
    BitStream_Init(&s, b, sizeof b); r = G(N(T), ENC##Encode)(&x, &s, &e, TRUE); \
    long n = show(#T #ENC, v, r, e, b, &s); \
    BitStream_AttachBuffer(&s, b, n); \
    if (!G(N(T), ENC##Decode)(&y, &s, &e) || y != x) { failed = 1; printf(#T #ENC " not decoded (%d)\n", e); } \
    for (long k = 0; k < n; k++) { BitStream_AttachBuffer(&s, b, k); \
        if (G(N(T), ENC##Decode)(&y, &s, &e)) { failed = 1; printf(#T #ENC " decoded from %ld octets\n", k); } } } while (0)
#define ALL(T) for (size_t i = 0; i < sizeof vals / sizeof *vals; i++) ONE(T, _, vals[i]); \
               for (size_t i = 0; i < sizeof vals / sizeof *vals; i++) ONE(T, _ACN_, vals[i]);

int main(void)
{
    ALL(Pos) ALL(P5) ALL(Pn) ALL(Pc) ALL(Px)
    for (int i = 0; i < 8; i++) {
        N(Rec) t, u; BitStream s; byte b[200]; int e = 0; flag r;
        memset(&t, 0, sizeof t);
        t.a = (G(N(Rec), _a))vals[i]; t.exist.b = i & 1; t.b = (G(N(Rec), _a))vals[i + 1]; t.exist.c = i > 3; t.c = (G(N(Rec), _c))vals[i + 2];
        t.d.nCount = 1 + i % 3;
        for (int k = 0; k < 3; k++) t.d.arr[k] = (G(N(Rec), _a))vals[i + k];
        t.e.kind = (i & 1) ? x_PRESENT : y_PRESENT;
        if (i & 1) t.e.u.x = (G(N(Rec), _a))vals[i + 3]; else t.e.u.y = (N(Pn))vals[i + 3];
        for (int acn = 0; acn < 2; acn++) {
            memset(b, 0, sizeof b); memset(&u, 0, sizeof u);
            BitStream_Init(&s, b, sizeof b);
            r = acn ? G(N(Rec), _ACN_Encode)(&t, &s, &e, TRUE) : G(N(Rec), _Encode)(&t, &s, &e, TRUE);
            long n = show(acn ? "Rec_ACN" : "Rec", vals[i], r, e, b, &s);
            BitStream_AttachBuffer(&s, b, n);
            r = acn ? G(N(Rec), _ACN_Decode)(&u, &s, &e) : G(N(Rec), _Decode)(&u, &s, &e);
            if (!r || !G(N(Rec), _Equal)(&t, &u)) { failed = 1; printf("Rec not decoded (%d)\n", e); }
        }
    }
#ifdef SIGNED_BASE
    /* the largest value is 2^63 - 1: larger numbers are refused, also when the lower bound is added to them */
    {
        static const struct { byte first, last; int pos, p5; } rows[] = {{0xFF, 0xFF, 0, 0}, {0x80, 0, 0, 0}, {0x7F, 0xFF, 1, 0}, {0x7F, 0xFB, 1, 0}, {0x7F, 0xFA, 1, 1}};
        for (size_t i = 0; i < sizeof rows / sizeof *rows; i++) {
            byte b[9] = {8, rows[i].first, 255, 255, 255, 255, 255, 255, rows[i].last}; BitStream s; T_Pos p = 0; T_P5 q = 0; int e = 0;
            BitStream_AttachBuffer(&s, b, sizeof b);
            if (T_Pos_Decode(&p, &s, &e) != rows[i].pos) { failed = 1; printf("Pos %02X..%02X: wrong result\n", rows[i].first, rows[i].last); }
            BitStream_AttachBuffer(&s, b, sizeof b);
            if (T_P5_Decode(&q, &s, &e) != rows[i].p5) { failed = 1; printf("P5 %02X..%02X: wrong result\n", rows[i].first, rows[i].last); }
        }
    }
#endif
    return failed;
}
