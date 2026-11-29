/* C string values without their terminating NUL are never read past their array (cycle 15n; run by
   v4Tests/scripts/runWireTests.sh, legacy and --acn-v2, -uPER -ACN -XER, ASan / UBSan).
   An IA5String SIZE (0 .. N) is a char[N + 1]; a user can fill all N + 1 characters. The validator, the FROM check,
   the uPER / ACN / XER encoders (checked and unchecked), the ACN size fields and Equal read at most the array.
   - Rows "marker": the filled string is component a, b = "ZZ" follows it in the struct. ASan cannot see a read that
     stays inside the struct, so the effect is pinned: result, error code, end position and every byte of the unchecked
     encodings (a strlen would run into b and change the length written), and Equal of the component a against a copy
     with another b must be TRUE (a strcmp would compare b too).
   - Rows "heap": the filled string is the last byte of a heap block of exactly the value's size (top-level strings,
     structs with the filled component last): any read past the array is an ASan report.
   - StrG / Pg: the FROM check comes before the SIZE check, so it reads the filled array itself.
   - Ps: a subtype SIZE (1 .. 5) on a char[21] array: its Equal compares the whole array (two terminated values that
     differ after character 6 are unequal), its validator accepts lengths 1 .. 5 only.
   - Sub's own bound: its encoders read at most 5 characters (a 6-byte heap block), a longer terminated value is
     encoded with the length clamped to 5.
   - Exact buffers: every unchecked uPER / ACN encode of a value without NUL fits REQUIRED_BYTES (the encoders write at
     most the maximum number of characters); with -DASN1SCC_UNCHECKED_WRITES + ASan a longer write is a report.
   The checked encoders must return FALSE with the validator's error code; the unchecked ones write an encoding with
   the length clamped to the maximum or, XER, refuse with the type's code. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stddef.h>
#include "024.h"

static int failures = 0;

static void fail(const char* row, const char* what)
{
    printf("%s: %s\n", row, what);
    failures++;
}

static void expect_int(const char* row, const char* what, long actual, long expected)
{
    if (actual != expected) {
        char msg[200];
        snprintf(msg, sizeof msg, "%s = %ld, expected %ld", what, actual, expected);
        fail(row, msg);
    }
}

/* one encoding: result, error code, end position (bits for BitStream, bytes for XER) and the bytes written */
typedef struct {
    int ret;
    int err;
    long pos;
    int nBytes;
    unsigned char bytes[64];
} Enc;

static void expect_enc(const char* row, const Enc* a, const Enc* e)
{
    int i;
    expect_int(row, "result", a->ret, e->ret);
    expect_int(row, "error code", a->err, e->err);
    expect_int(row, "end position", a->pos, e->pos);
    for (i = 0; i < 64; i++) {
        if (a->bytes[i] != (i < e->nBytes ? e->bytes[i] : 0)) {
            char msg[100];
            snprintf(msg, sizeof msg, "byte %d = 0x%02X, expected 0x%02X", i, a->bytes[i], i < e->nBytes ? e->bytes[i] : 0);
            fail(row, msg);
            break;
        }
    }
}

#define BIT_ENC(OUT, FN, PV, CHECK) do { \
    static byte buf_[64]; BitStream bs_; int err_ = 0; \
    memset(buf_, 0, sizeof buf_); BitStream_Init(&bs_, buf_, sizeof buf_); \
    (OUT).ret = FN(PV, &bs_, &err_, CHECK); (OUT).err = err_; \
    (OUT).pos = bs_.currentByte * 8L + bs_.currentBit; memcpy((OUT).bytes, buf_, 64); \
} while (0)

#define XER_ENC(OUT, FN, PV, CHECK) do { \
    static byte xbuf_[1024]; ByteStream xs_; int err_ = 0; \
    memset(xbuf_, 0, sizeof xbuf_); ByteStream_Init(&xs_, xbuf_, sizeof xbuf_); \
    (OUT).ret = FN(PV, &xs_, &err_, CHECK); (OUT).err = err_; (OUT).pos = xs_.currentByte; \
    memset((OUT).bytes, 0, 64); \
} while (0)

/* the validator and every checked encoder reject the value with the validator's code */
#define CHECKED_REJECT(ROW, T, PV, EXPECTED_ERR) do { \
    int verr_ = 0; Enc c_; \
    expect_int(ROW, #T "_IsConstraintValid", T##_IsConstraintValid(PV, &verr_), 0); \
    expect_int(ROW, #T "_IsConstraintValid error code", verr_, EXPECTED_ERR); \
    BIT_ENC(c_, T##_Encode, PV, TRUE); \
    expect_int(ROW, #T "_Encode (checked)", c_.ret, 0); expect_int(ROW, #T "_Encode (checked) code", c_.err, EXPECTED_ERR); \
    BIT_ENC(c_, T##_ACN_Encode, PV, TRUE); \
    expect_int(ROW, #T "_ACN_Encode (checked)", c_.ret, 0); expect_int(ROW, #T "_ACN_Encode (checked) code", c_.err, EXPECTED_ERR); \
    XER_ENC(c_, T##_XER_Encode, PV, TRUE); \
    expect_int(ROW, #T "_XER_Encode (checked)", c_.ret, 0); expect_int(ROW, #T "_XER_Encode (checked) code", c_.err, EXPECTED_ERR); \
} while (0)

#ifdef WIRE_DUMP
static void dump(const char* row, const Enc* a)
{
    int n = 64, i;
    while (n > 0 && a->bytes[n - 1] == 0) n--;
    printf("%s: {%d, %d, %ld, %d, {", row, a->ret, a->err, a->pos, n);
    for (i = 0; i < n; i++) printf("%s0x%02X", i ? ", " : "", a->bytes[i]);
    printf("}}\n");
}
#define UNCHECKED(ROW, OUT, EXPECTED) dump(ROW, &(OUT))
#else
#define UNCHECKED(ROW, OUT, EXPECTED) do { static const Enc e_ = EXPECTED; expect_enc(ROW, &(OUT), &e_); } while (0)
#endif

/* ---------------------------------------------------------------------------------------------------------------- */
/* expected unchecked encodings of the marker rows (a = N + 1 characters 'A' without NUL, b = "ZZ")                   */

/* uPER (and the uPER-like ACN default class): the encoder's length is clamped to the maximum: a's length field holds
   6 (3 bits '110'), then 6 characters of 7 bits; b: length 2, "ZZ"; 62 bits */
#define PA_UPER   {1, 0, 62, 8, {0xD0, 0x60, 0xC1, 0x83, 0x06, 0x0A, 0xB5, 0x68}}
#define PA_ACN    PA_UPER
/* XER: "<Pa>" written, then Str0's element refused before a byte of it (the type's code) */
#define PA_XER    {0, ERR_XER_ENCODE_STR0, 4, 0, {0}}
/* ACN ASCII with an internal length: the RTL clamps the length to 6 (3 bits '110') and writes 6 characters of 8 bits,
   then b: '010', "ZZ"; 70 bits */
#define PI_ACN    {1, 0, 70, 9, {0xC8, 0x28, 0x28, 0x28, 0x28, 0x28, 0x29, 0x69, 0x68}}
/* ACN ASCII with an external size: la = 6 (the length clamped to the maximum, 8 bits), lb = 2, a's first 6
   characters, "ZZ"; 80 bits */
#define PX_ACN    {1, 0, 80, 10, {0x06, 0x02, 0x41, 0x41, 0x41, 0x41, 0x41, 0x41, 0x5A, 0x5A}}
/* ACN null-terminated: a's first 6 characters (the RTL stops at the maximum) and the terminator, "ZZ" and the
   terminator; 80 bits */
#define PN_ACN    {1, 0, 80, 10, {0x41, 0x41, 0x41, 0x41, 0x41, 0x41, 0x00, 0x5A, 0x5A, 0x00}}
/* Outer: t = 1 (3 bits), len = 6 (the length clamped to the maximum, 8 bits; --acn-v2: patched), s's first 6
   characters; 59 bits */
#define OUTER_ACN {1, 0, 59, 8, {0x20, 0xC8, 0x28, 0x28, 0x28, 0x28, 0x28, 0x20}}
/* Sub (SIZE (1 .. 5) on a char[21] array): the encoders read at most 5 characters (its own maximum): length 5 (3 bits
   '100' = 5 - 1), 5 characters 'A' of 7 bits; 38 bits */
#define SUB_UPER  {1, 0, 38, 5, {0x90, 0x60, 0xC1, 0x83, 0x04}}
#define SUB_ACN   SUB_UPER
/* Ps: a = "ABCDEFGHIJ" (terminated, longer than Sub's maximum): length clamped to 5, "ABCDE"; b = "ZZ"; 55 bits */
#define PS_UPER   {1, 0, 55, 7, {0x90, 0x61, 0x43, 0x89, 0x14, 0xDA, 0xB4}}
#define PS_ACN    PS_UPER

int main(void)
{
    Enc a;

    /* ---- marker rows ---- */
    {
        Pa v, w;
        memset(&v, 0, sizeof v);
        memset(v.a, 'A', sizeof v.a);
        strcpy(v.b, "ZZ");
        w = v;
        strcpy(w.b, "YY");
        CHECKED_REJECT("Pa marker", Pa, &v, ERR_STR0);
        BIT_ENC(a, Pa_Encode, &v, FALSE);     UNCHECKED("Pa marker uPER unchecked", a, PA_UPER);
        BIT_ENC(a, Pa_ACN_Encode, &v, FALSE); UNCHECKED("Pa marker ACN unchecked", a, PA_ACN);
        XER_ENC(a, Pa_XER_Encode, &v, FALSE); UNCHECKED("Pa marker XER unchecked", a, PA_XER);
        expect_int("Pa marker", "Str0_Equal(a, a of a copy with another b)", Str0_Equal(v.a, w.a), 1);
        expect_int("Pa marker", "Pa_Equal(v, copy with another b)", Pa_Equal(&v, &w), 0);
        expect_int("Pa marker", "Pa_Equal(v, v)", Pa_Equal(&v, &v), 1);
    }
    {
        Pi v, w;
        memset(&v, 0, sizeof v);
        memset(v.a, 'A', sizeof v.a);
        strcpy(v.b, "ZZ");
        w = v;
        strcpy(w.b, "YY");
        CHECKED_REJECT("Pi marker", Pi, &v, ERR_STR0);
        BIT_ENC(a, Pi_ACN_Encode, &v, FALSE); UNCHECKED("Pi marker ACN unchecked", a, PI_ACN);
        expect_int("Pi marker", "Str0_Equal(a, a of a copy with another b)", Str0_Equal(v.a, w.a), 1);
    }
    {
        Px v, w;
        memset(&v, 0, sizeof v);
        memset(v.a, 'A', sizeof v.a);
        strcpy(v.b, "ZZ");
        w = v;
        strcpy(w.b, "YY");
        CHECKED_REJECT("Px marker", Px, &v, ERR_STR0);
        BIT_ENC(a, Px_ACN_Encode, &v, FALSE); UNCHECKED("Px marker ACN unchecked", a, PX_ACN);
        expect_int("Px marker", "Str0_Equal(a, a of a copy with another b)", Str0_Equal(v.a, w.a), 1);
    }
    {
        Pn v, w;
        memset(&v, 0, sizeof v);
        memset(v.a, 'A', sizeof v.a);
        strcpy(v.b, "ZZ");
        w = v;
        strcpy(w.b, "YY");
        CHECKED_REJECT("Pn marker", Pn, &v, ERR_STR0);
        BIT_ENC(a, Pn_ACN_Encode, &v, FALSE); UNCHECKED("Pn marker ACN unchecked", a, PN_ACN);
        expect_int("Pn marker", "Str0_Equal(a, a of a copy with another b)", Str0_Equal(v.a, w.a), 1);
    }
    {
        Pf v, w;
        memset(&v, 0, sizeof v);
        memset(v.a, 'A', sizeof v.a);
        strcpy(v.b, "ZZ");
        w = v;
        strcpy(w.b, "YY");
        CHECKED_REJECT("Pf marker", Pf, &v, ERR_STRF);
        expect_int("Pf marker", "StrF_Equal(a, a of a copy with another b)", StrF_Equal(v.a, w.a), 1);
        /* the FROM check alone reads the 7 characters (all permitted): a lowercase b must not make a fail */
        strcpy(v.b, "zz");
        CHECKED_REJECT("Pf marker (b outside FROM)", Pf, &v, ERR_STRF);
    }
    {
        /* Ps: a subtype on a char[21] array: all 21 characters set */
        Ps v, w;
        memset(&v, 0, sizeof v);
        memset(v.a, 'A', sizeof v.a);
        strcpy(v.b, "ZZ");
        w = v;
        strcpy(w.b, "YY");
        CHECKED_REJECT("Ps marker", Ps, &v, ERR_STR);
        expect_int("Ps marker", "Sub_Equal(a, a of a copy with another b)", Sub_Equal(v.a, w.a), 1);
    }

    /* ---- heap rows: the filled string ends the heap block ---- */
    {
        char* s = malloc(sizeof(Str0));
        char* s2 = malloc(sizeof(Str0));
        if (s == NULL || s2 == NULL) return 2;
        memset(s, 'A', sizeof(Str0));
        memset(s2, 'A', sizeof(Str0));
        CHECKED_REJECT("Str0 heap", Str0, s, ERR_STR0);
        BIT_ENC(a, Str0_Encode, s, FALSE);
        BIT_ENC(a, Str0_ACN_Encode, s, FALSE);
        XER_ENC(a, Str0_XER_Encode, s, FALSE);
        expect_int("Str0 heap", "Str0_XER_Encode (unchecked)", a.ret, 0);
        expect_int("Str0 heap", "Str0_XER_Encode (unchecked) code", a.err, ERR_XER_ENCODE_STR0);
        expect_int("Str0 heap", "Str0_Equal", Str0_Equal(s, s2), 1);
        free(s);
        free(s2);
    }
    {
        char* s = malloc(sizeof(StrF));
        if (s == NULL) return 2;
        memset(s, 'A', sizeof(StrF));
        CHECKED_REJECT("StrF heap", StrF, s, ERR_STRF);
        BIT_ENC(a, StrF_Encode, s, FALSE);
        BIT_ENC(a, StrF_ACN_Encode, s, FALSE);
        XER_ENC(a, StrF_XER_Encode, s, FALSE);
        free(s);
    }
    {
        /* the FROM check comes first: it reads the 7 characters (all permitted), then the SIZE check fails */
        char* s = malloc(sizeof(StrG));
        if (s == NULL) return 2;
        memset(s, 'A', sizeof(StrG));
        CHECKED_REJECT("StrG heap", StrG, s, ERR_STRG);
        BIT_ENC(a, StrG_Encode, s, FALSE);
        BIT_ENC(a, StrG_ACN_Encode, s, FALSE);
        XER_ENC(a, StrG_XER_Encode, s, FALSE);
        free(s);
    }
    {
        char* s = malloc(sizeof(Sub));
        char* s2 = malloc(sizeof(Sub));
        if (s == NULL || s2 == NULL) return 2;
        memset(s, 'A', sizeof(Sub));
        memset(s2, 'A', sizeof(Sub));
        CHECKED_REJECT("Sub heap", Sub, s, ERR_STR);
        BIT_ENC(a, Sub_Encode, s, FALSE);
        BIT_ENC(a, Sub_ACN_Encode, s, FALSE);
        XER_ENC(a, Sub_XER_Encode, s, FALSE);
        expect_int("Sub heap", "Sub_Equal", Sub_Equal(s, s2), 1);
        free(s);
        free(s2);
    }
#define HEAP_PAIR(T, ERR) do { \
        T* v = malloc(sizeof(T)); T* v2 = malloc(sizeof(T)); \
        if (v == NULL || v2 == NULL) return 2; \
        memset(v, 0, sizeof(T)); strcpy(v->a, "Q"); memset(v->b, 'A', sizeof v->b); \
        memcpy(v2, v, sizeof(T)); \
        CHECKED_REJECT(#T " heap", T, v, ERR); \
        BIT_ENC(a, T##_Encode, v, FALSE); \
        BIT_ENC(a, T##_ACN_Encode, v, FALSE); \
        XER_ENC(a, T##_XER_Encode, v, FALSE); \
        expect_int(#T " heap", #T "_Equal", T##_Equal(v, v2), 1); \
        free(v); free(v2); \
    } while (0)
    HEAP_PAIR(Pa, ERR_STR0);
    HEAP_PAIR(Pi, ERR_STR0);
    HEAP_PAIR(Px, ERR_STR0);
    HEAP_PAIR(Pn, ERR_STR0);
    HEAP_PAIR(Pf, ERR_STRF);
    HEAP_PAIR(Pg, ERR_STRG);
    HEAP_PAIR(Ps, ERR_STR);
    {
        /* Outer: the size field of Inner's string is computed by Outer (--acn-v2: a deferred PatchDet) */
        size_t n = offsetof(Outer, pl) + sizeof(Inner);
        Outer* v = malloc(n);
        if (v == NULL) return 2;
        memset(v, 0, n);
        v->t = 1;
        memset(v->pl.s, 'A', sizeof v->pl.s);
        CHECKED_REJECT("Outer heap", Outer, v, ERR_STR0);
        BIT_ENC(a, Outer_ACN_Encode, v, FALSE); UNCHECKED("Outer heap ACN unchecked", a, OUTER_ACN);
        BIT_ENC(a, Outer_Encode, v, FALSE);
        XER_ENC(a, Outer_XER_Encode, v, FALSE);
        free(v);
    }

    /* ---- Sub's own bound: its encoders read at most 5 characters of the char[21] array ---- */
    {
        /* a heap block of 6 characters without NUL passed as a Sub: the unchecked encoders read 5 characters (their
           bound is the subtype's maximum, not the array's); a wider bound reads past the block (ASan). The validator
           is not called: Sub's validator calls Str's first, which reads the whole array. */
        char* s = malloc(6);
        char* volatile sv;      /* hides the block's size from the compiler (it would warn on a char[21] parameter) */
        if (s == NULL) return 2;
        memset(s, 'A', 6);
        sv = s;
        BIT_ENC(a, Sub_Encode, sv, FALSE);     UNCHECKED("Sub 6-byte block uPER unchecked", a, SUB_UPER);
        BIT_ENC(a, Sub_ACN_Encode, sv, FALSE); UNCHECKED("Sub 6-byte block ACN unchecked", a, SUB_ACN);
        free(s);
    }
    {
        Ps v;
        int err = 0;
        memset(&v, 0, sizeof v);
        strcpy(v.a, "ABCDEFGHIJ");
        strcpy(v.b, "ZZ");
        expect_int("Ps a = ABCDEFGHIJ", "Ps_IsConstraintValid", Ps_IsConstraintValid(&v, &err), 0);
        expect_int("Ps a = ABCDEFGHIJ", "error code", err, ERR_SUB_2);
        BIT_ENC(a, Ps_Encode, &v, FALSE);     UNCHECKED("Ps a = ABCDEFGHIJ uPER unchecked", a, PS_UPER);
        BIT_ENC(a, Ps_ACN_Encode, &v, FALSE); UNCHECKED("Ps a = ABCDEFGHIJ ACN unchecked", a, PS_ACN);
    }

    /* ---- unchecked encodes of values without NUL into buffers of exactly REQUIRED_BYTES ---- */
    /* The encoders write at most the maximum number of characters, so every encoding fits; built with
       -DASN1SCC_UNCHECKED_WRITES (no run-time bound check of the writes) + ASan, a write past the heap buffer is a
       report. XER refuses such a value before writing. */
#define EXACT(ROW, T, FN, REQ, PV) do { \
        byte* b_ = malloc(REQ); BitStream bs_; int e_ = 0; flag r_; \
        if (b_ == NULL) return 2; \
        memset(b_, 0, REQ); BitStream_Init(&bs_, b_, REQ); \
        r_ = FN(PV, &bs_, &e_, FALSE); \
        expect_int(ROW, #FN " (unchecked, exact buffer)", r_, 1); \
        expect_int(ROW, #FN " (unchecked, exact buffer) code", e_, 0); \
        if (bs_.currentByte * 8L + bs_.currentBit > (REQ) * 8L) fail(ROW, "encoding longer than REQUIRED_BYTES"); \
        free(b_); \
    } while (0)
    {
        char* s = malloc(sizeof(Str0));
        char* f = malloc(sizeof(StrF));
        char* g = malloc(sizeof(StrG));
        char* u = malloc(sizeof(Sub));
        if (s == NULL || f == NULL || g == NULL || u == NULL) return 2;
        memset(s, 'A', sizeof(Str0)); memset(f, 'A', sizeof(StrF)); memset(g, 'A', sizeof(StrG)); memset(u, 'A', sizeof(Sub));
        EXACT("Str0 exact", Str0, Str0_Encode, Str0_REQUIRED_BYTES_FOR_ENCODING, s);
        EXACT("Str0 exact", Str0, Str0_ACN_Encode, Str0_REQUIRED_BYTES_FOR_ACN_ENCODING, s);
        EXACT("StrF exact", StrF, StrF_Encode, StrF_REQUIRED_BYTES_FOR_ENCODING, f);
        EXACT("StrF exact", StrF, StrF_ACN_Encode, StrF_REQUIRED_BYTES_FOR_ACN_ENCODING, f);
        EXACT("StrG exact", StrG, StrG_Encode, StrG_REQUIRED_BYTES_FOR_ENCODING, g);
        EXACT("StrG exact", StrG, StrG_ACN_Encode, StrG_REQUIRED_BYTES_FOR_ACN_ENCODING, g);
        EXACT("Sub exact", Sub, Sub_Encode, Sub_REQUIRED_BYTES_FOR_ENCODING, u);
        EXACT("Sub exact", Sub, Sub_ACN_Encode, Sub_REQUIRED_BYTES_FOR_ACN_ENCODING, u);
        free(s); free(f); free(g); free(u);
    }
#define EXACT_PAIR(T) do { \
        T v; memset(&v, 'A', sizeof v); \
        EXACT(#T " exact", T, T##_Encode, T##_REQUIRED_BYTES_FOR_ENCODING, &v); \
        EXACT(#T " exact", T, T##_ACN_Encode, T##_REQUIRED_BYTES_FOR_ACN_ENCODING, &v); \
    } while (0)
    EXACT_PAIR(Pa);
    EXACT_PAIR(Pi);
    EXACT_PAIR(Px);
    EXACT_PAIR(Pn);
    EXACT_PAIR(Pf);
    EXACT_PAIR(Pg);
    EXACT_PAIR(Ps);
    {
        Outer v;
        memset(&v, 0, sizeof v);
        v.t = 1;
        memset(v.pl.s, 'A', sizeof v.pl.s);
        EXACT("Outer exact", Outer, Outer_Encode, Outer_REQUIRED_BYTES_FOR_ENCODING, &v);
        EXACT("Outer exact", Outer, Outer_ACN_Encode, Outer_REQUIRED_BYTES_FOR_ACN_ENCODING, &v);
    }

    /* ---- Ps / Sub: terminated values (subtype on a wider array) ---- */
    {
        Sub x, y;
        int k;
        for (k = 0; k <= 20; k++) {
            int err = 0;
            flag ok;
            char row[40];
            memset(x, 0, sizeof x);
            memset(x, 'B', (size_t)k);
            ok = Sub_IsConstraintValid(x, &err);
            snprintf(row, sizeof row, "Sub length %d", k);
            expect_int(row, "Sub_IsConstraintValid", ok, k >= 1 && k <= 5);
            expect_int(row, "error code", err, k == 0 ? ERR_STR : k <= 5 ? 0 : ERR_SUB_2);
            memcpy(y, x, sizeof y);
            expect_int(row, "Sub_Equal(x, x)", Sub_Equal(x, y), 1);
            if (k >= 1) {
                y[k - 1] = 'C';
                expect_int(row, "Sub_Equal(x, last character changed)", Sub_Equal(x, y), 0);
            }
        }
        memset(x, 0, sizeof x);
        memset(y, 0, sizeof y);
        strcpy(x, "ABCDEFG");
        strcpy(y, "ABCDEFH");
        expect_int("Sub ABCDEFG / ABCDEFH", "Sub_Equal", Sub_Equal(x, y), 0);
        strcpy(y, "ABCDEFG");
        expect_int("Sub ABCDEFG / ABCDEFG", "Sub_Equal", Sub_Equal(x, y), 1);
    }

    if (failures != 0) {
        printf("%d failures\n", failures);
        return 1;
    }
    printf("024 wire test OK\n");
    return 0;
}
