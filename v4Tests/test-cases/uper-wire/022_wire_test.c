/* Checks of 022.asn1 with 022b.asn1 (run by v4Tests/scripts/runWireTests.sh: both orders of the modules, with and without a type
   prefix, legacy and --acn-v2; Issues 169, 515, 516, 523, 300). PREFIX is the -typePrefix; OWN / LIB: what C inserts into the name of
   a type of UPER-WIRE-FROM / UPER-WIRE-FROM-LIB that the other module, first on the command line, has too. */
#include <stdio.h>
#include <string.h>

#include "022.h"
#include "022b.h"

#define CAT2(a, b) a##b
#define CAT(a, b) CAT2(a, b)

static int failures = 0;

static flag allowed(const char *set, int c) { return strchr(set, c) != NULL; }

/* For every character: the string of two of it is accepted by the validator and by both encoders exactly when the character is in the set,
   and decodes to itself. An empty set prefix '^' would be the complement: `not` is TRUE for "all but these". */
#define CHARS(name, ref, SET, str, not, set) CHARS2(CAT(PREFIX, name), ref, SET, str, not, set)
#define CHARS2(T, ref, SET, str, not, set)                                                                    \
    do {                                                                                                      \
        static T v, d;                                                                                        \
        static byte b[CAT(T, _REQUIRED_BYTES_FOR_ENCODING) + CAT(T, _REQUIRED_BYTES_FOR_ACN_ENCODING)];       \
        BitStream s;                                                                                          \
        int c, err = 0;                                                                                       \
        for (c = 1; c < 128; c++) {                                                                           \
            char two[3] = {(char)c, (char)c, 0};                                                              \
            const flag ok = allowed(set, c) != (not);                                                         \
            CAT(T, _Initialize)(ref v);                                                                       \
            SET;                                                                                              \
            strcpy(str(v), two);                                                                              \
            if (CAT(T, _IsConstraintValid)(ref v, &err) != ok) { bad(#T, "validator", c); }                   \
            BitStream_Init(&s, b, (long)sizeof b);                                                            \
            if (CAT(T, _Encode)(ref v, &s, &err, TRUE) != ok) { bad(#T, "uPER encoder", c); }                 \
            if (ok) {                                                                                         \
                BitStream_AttachBuffer(&s, b, (long)sizeof b);                                                \
                if (!CAT(T, _Decode)(ref d, &s, &err) || strcmp(str(d), two) != 0) { bad(#T, "uPER decoder", c); } \
            }                                                                                                 \
            BitStream_Init(&s, b, (long)sizeof b);                                                            \
            if (CAT(T, _ACN_Encode)(ref v, &s, &err, TRUE) != ok) { bad(#T, "ACN encoder", c); }              \
            if (ok) {                                                                                         \
                BitStream_AttachBuffer(&s, b, (long)sizeof b);                                                \
                if (!CAT(T, _ACN_Decode)(ref d, &s, &err) || strcmp(str(d), two) != 0) { bad(#T, "ACN decoder", c); } \
            }                                                                                                 \
        }                                                                                                     \
    } while (0)

/* the uPER bytes of a value with the string txt */
#define BYTES(name, ref, SET, str, txt, nBits, ...) BYTES2(CAT(PREFIX, name), ref, SET, str, txt, nBits, __VA_ARGS__)
#define BYTES2(T, ref, SET, str, txt, nBits, ...)                                                             \
    do {                                                                                                      \
        static const byte exp[] = {__VA_ARGS__};                                                              \
        static T v;                                                                                           \
        static byte b[CAT(T, _REQUIRED_BYTES_FOR_ENCODING) + 1];                                              \
        BitStream s;                                                                                          \
        int err = 0;                                                                                          \
        CAT(T, _Initialize)(ref v);                                                                           \
        SET;                                                                                                  \
        strcpy(str(v), txt);                                                                                  \
        BitStream_Init(&s, b, (long)sizeof b);                                                                \
        if (!CAT(T, _Encode)(ref v, &s, &err, TRUE) || s.currentByte * 8L + s.currentBit != (nBits)           \
            || memcmp(b, exp, sizeof exp) != 0) { bad(#T, "bytes", txt[0]); }                                 \
    } while (0)

/* a message with a character that only the type's own check excludes: the decoder rejects it with the error of the encoder */
#define REJ(name, ref, SET, str, txt) REJ2(CAT(PREFIX, name), ref, SET, str, txt)
#define REJ2(T, ref, SET, str, txt)                                                                           \
    do {                                                                                                      \
        static T v, d;                                                                                        \
        static byte b[CAT(T, _REQUIRED_BYTES_FOR_ENCODING) + 1];                                              \
        BitStream s;                                                                                          \
        int errE = 0, errD = 0;                                                                               \
        CAT(T, _Initialize)(ref v);                                                                           \
        SET;                                                                                                  \
        strcpy(str(v), txt);                                                                                  \
        BitStream_Init(&s, b, (long)sizeof b);                                                                \
        if (CAT(T, _Encode)(ref v, &s, &errE, TRUE) || errE == 0) { bad(#T, "encoder", txt[0]); }             \
        BitStream_Init(&s, b, (long)sizeof b);                                                                \
        if (!CAT(T, _Encode)(ref v, &s, &errD, FALSE)) { bad(#T, "unchecked encoder", txt[0]); }              \
        BitStream_AttachBuffer(&s, b, (long)sizeof b);                                                        \
        if (CAT(T, _Decode)(ref d, &s, &errD) || errD != errE) { bad(#T, "decoder", txt[0]); }                \
    } while (0)

static void bad(const char *type, const char *what, int c)
{
    if (failures++ < 40) fprintf(stderr, "FAILED: %s, '%c' (%d): %s\n", type, c >= 32 ? c : '?', c, what);
}

#define NONE (void)0
#define SELF(x) x
#define F_u(x) x.u
#define F_w(x) x.w
#define F_y(x) x.y
#define F_s(x) x.s
#define F_0(x) x.arr[0]
#define F_c1(x) x.u.c1
#define F_c2(x) x.u.c2
#define F_p0(x) x.p.arr[0]
#define F_qru(x) x.q.r.u
#define PL strcpy(v.u, "AZ"); strcpy(v.w, "x"); strcpy(v.y, "09")
#define NS v.p.nCount = 1; strcpy(v.p.arr[0], "x"); strcpy(v.q.r.u, "K")
#define PZ strcpy(v.u, "b"); strcpy(v.w, "f")
#define UPPER "ABCDEFGHIJKLMNOPQRSTUVWXYZ"

int main(void)
{
    /* the set of another type of the same path; a narrower set on the same component */
    CHARS(D1, &, strcpy(v.t, "q"), F_s, FALSE, "ab");
    CHARS(CAT(OWN, Uu), &, v.k = TRUE, F_u, FALSE, "abc");
    CHARS(Uu_u, , NONE, SELF, FALSE, "xyz");
    CHARS(Arr_elm, , NONE, SELF, FALSE, "xy");
    CHARS(Arr, &, v.nCount = 1, F_0, FALSE, "ab");
    CHARS(Aa, &, NONE, F_s, FALSE, "ab");
    CHARS(AA_s, , NONE, SELF, FALSE, "xy");
    /* places */
    CHARS(CAT(OWN, Str), , NONE, SELF, TRUE, "");
    CHARS(CAT(OWN, A1), , NONE, SELF, FALSE, UPPER);
    CHARS(A2, , NONE, SELF, FALSE, "ABCDEF");
    CHARS(A3, , NONE, SELF, FALSE, "ABCDEF");
    CHARS(Pl, &, PL, F_u, FALSE, UPPER);
    CHARS(Pl, &, PL, F_w, FALSE, "abcx");
    CHARS(Pl, &, PL, F_y, FALSE, "0123456789");
    CHARS(El, &, v.nCount = 1, F_0, FALSE, "pqr");
    CHARS(Cc, &, v.kind = 1, F_c1, FALSE, "mn");
    CHARS(Cc, &, v.kind = 2, F_c2, TRUE, "mn");
    CHARS(Ss, &, v.i = 1, F_u, FALSE, UPPER);
    CHARS(Wq, &, v.i = 1, F_u, FALSE, "ABCDEF");
    CHARS(Ll, &, v.nCount = 1, F_0, TRUE, "");
    CHARS(Lw, &, v.nCount = 1, F_0, FALSE, "ABCDEF");
    CHARS(Ns, &, NS, F_p0, FALSE, "xyz");
    CHARS(Ns, &, NS, F_qru, FALSE, "KLM");
    CHARS(P1, &, PZ, F_u, FALSE, "abcd");
    CHARS(P1, &, PZ, F_w, FALSE, "ef");
    CHARS(P2, &, PZ, F_u, FALSE, "bcd");
    CHARS(P2, &, PZ, F_w, FALSE, "ef");
    CHARS(Dead, &, v.nCount = 1, F_0, TRUE, "");
    /* extension additions */
    CHARS(Ext, , NONE, SELF, FALSE, "abe");
    CHARS(Ex2, , NONE, SELF, FALSE, "ab");
    CHARS(Ex3, , NONE, SELF, FALSE, "ab");
    CHARS(Ex4, &, v.k = TRUE, F_u, FALSE, "ab");
    CHARS(S8, , NONE, SELF, FALSE, "abce");
    CHARS(S11, , NONE, SELF, FALSE, "abc");
    CHARS(S12, &, NONE, F_u, FALSE, "abc");
    CHARS(Eal, , NONE, SELF, FALSE, "abe");
    CHARS(Ex5, , NONE, SELF, FALSE, "ab");
    CHARS(Own, , NONE, SELF, FALSE, "abe");
    CHARS(Ow2, , NONE, SELF, FALSE, "abe");
    /* the second module */
    CHARS(CAT(LIB, Str), , NONE, SELF, FALSE, "ABCD");
    CHARS(CAT(LIB, A1), , NONE, SELF, FALSE, "BC");
    CHARS(CAT(LIB, Uu), &, NONE, F_u, FALSE, "CD");
    CHARS(Im, , NONE, SELF, FALSE, "CDE");
    CHARS(Imx, &, NONE, F_u, FALSE, "ab");

    BYTES(D1, &, strcpy(v.t, "q"), F_s, "b", 14, 0x09, 0xC4);               /* 000 01, 00 1110001 */
    BYTES(CAT(OWN, Uu), &, v.k = TRUE, F_u, "b", 6, 0x0C);                  /* 000 01, 1 */
    BYTES(Arr, &, v.nCount = 1, F_0, "b", 9, 0x31, 0x00);                   /* 0, 0 1100010: SIZE ^ WITH COMPONENT, 7 bits */
    BYTES(Pl, &, PL, F_u, "AZ", 25, 0x41, 0x91, 0x84, 0x80);                /* 01 00000 11001, 000 11, 0000 1001 */
    BYTES(A2, , NONE, SELF, "F", 6, 0x14);                                  /* 000 101 */
    BYTES(A3, , NONE, SELF, "F", 4, 0x50);                                  /* 0 101 */
    BYTES(Wq, &, v.i = 1, F_u, "F", 10, 0x05, 0x40);                        /* 000 00101, 01: the 5 bits of A..Z */
    BYTES(Lw, &, v.nCount = 1, F_0, "A", 12, 0x04, 0x10);                   /* 00, 000 1000001 */
    BYTES(Ext, , NONE, SELF, "e", 10, 0x19, 0x40);                          /* 000 1100101: an extensible alphabet: 7 bits */
    BYTES(Ex3, , NONE, SELF, "b", 2, 0x40);                                 /* 0 1 */
    BYTES(Ex4, &, v.k = TRUE, F_u, "b", 5, 0x18);                           /* 000 1, 1 */
    BYTES(S11, , NONE, SELF, "c", 3, 0x40);                                 /* 0 10 */
    BYTES(Own, , NONE, SELF, "e", 10, 0x19, 0x40);
    BYTES(Ow2, , NONE, SELF, "e", 8, 0x65);                                 /* 0 1100101 */
    BYTES(Im, , NONE, SELF, "E", 5, 0x10);                                  /* 000 10 */
    BYTES(CAT(LIB, Uu), &, NONE, F_u, "D", 4, 0x10);                        /* 000 1 */

    REJ(D1, &, strcpy(v.t, "q"), F_s, "c");
    REJ(Arr, &, v.nCount = 1, F_0, "x");
    REJ(Aa, &, NONE, F_s, "x");
    REJ(Wq, &, v.i = 1, F_u, "G");
    REJ(Lw, &, v.nCount = 1, F_0, "G");
    REJ(Ns, &, NS, F_qru, "N");

    {
        int x;
        for (x = 0; x < 8; x++) {
            CAT(PREFIX, Bi5) v = (CAT(PREFIX, Bi5))x;
            int err = 0;
            if (CAT(CAT(PREFIX, Bi5), _IsConstraintValid)(&v, &err) != (x < 4)) { bad("Bi5", "validator", '0' + x); }
        }
    }
    if (failures == 0) printf("uper-wire/022 OK\n");
    return failures != 0;
}
