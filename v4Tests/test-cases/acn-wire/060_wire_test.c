/* Checks of 060.asn1 with 060_lib and 060_mid (run by v4Tests/scripts/runWireTests.sh: both orders of the modules, with and
   without a type prefix, legacy and --acn-v2; Issue 510). The modules define types of the same names; an ACN-inserted field is
   declared with the generated name of its own type. Each row: a hand-written message is decoded, the values are checked, and
   the encoding of the values is the message. PREFIX is the -typePrefix. The alternatives and the enumerators are compared by position: their
   generated names depend on the options. */
#include <stdio.h>
#include <string.h>

#include "060.h"
#include "060_lib.h"
#include "060_mid.h"

#define CAT2(a, b) a##b
#define CAT(a, b) CAT2(a, b)
#define N(T) CAT(PREFIX, T)

static int failures = 0;

#define ROW(T, cond, ...)                                                                            \
    do {                                                                                             \
        static const byte msg[] = {__VA_ARGS__};                                                     \
        static byte in[sizeof(msg)];                                                                 \
        static byte out[CAT(N(T), _REQUIRED_BYTES_FOR_ACN_ENCODING)];                                \
        static N(T) v;                                                                               \
        BitStream s;                                                                                 \
        int err = 0;                                                                                 \
        memcpy(in, msg, sizeof(msg));                                                                \
        CAT(N(T), _Initialize)(&v);                                                                  \
        BitStream_AttachBuffer(&s, in, (long)sizeof(in));                                            \
        flag ok = CAT(N(T), _ACN_Decode)(&v, &s, &err) && BitStream_GetLength(&s) == (long)sizeof(msg) && (cond); \
        if (!ok) { fprintf(stderr, "%s, line %d: decoding, error %d\n", #T, __LINE__, err); failures++; } \
        BitStream_Init(&s, out, (long)sizeof(out));                                                  \
        ok = CAT(N(T), _ACN_Encode)(&v, &s, &err, TRUE) && BitStream_GetLength(&s) == (long)sizeof(msg) \
            && memcmp(out, msg, sizeof(msg)) == 0;                                                   \
        if (!ok) { fprintf(stderr, "%s, line %d: encoding, error %d\n", #T, __LINE__, err); failures++; } \
    } while (0)

#define A20 'A', 'A', 'A', 'A', 'A', 'A', 'A', 'A', 'A', 'A', 'A', 'A', 'A', 'A', 'A', 'A', 'A', 'A', 'A', 'A'

int main(void)
{
    /* own field, with a type of the same name in the other modules */
    ROW(A1, v.v.u.x == 5 && v.k == 2, 0, 5, 2);
    ROW(A1, v.v.u.y == 0x102 && v.k == 0, 1, 1, 2, 0);
    ROW(A1, v.v.kind == 3 && v.k == 1, 2, 1);
    ROW(L1, v.v.u.a == 5, 3, 5);
    ROW(L1, v.v.u.b == 0x102, 9, 1, 2);
    ROW(L2, v.v.u.a == 5, A20, 0, 5);
    ROW(L2, v.v.u.b == 0x102, 'B', 0, 1, 2);
    ROW(M1, v.v.u.c == 5, 0, 0, 5);
    ROW(M1, v.v.kind == 2, 0, 1);
    /* field of LIB: qualified name, alias, together with a field of MID, template */
    ROW(A2, v.v.u.a == 5 && v.k == 2, 3, 5, 2);
    ROW(A2, v.v.u.b == 0x102 && v.k == 1, 9, 1, 2, 1);
    ROW(A3, v.v.u.a == 5 && v.k == 2, 3, 5, 2);
    ROW(A3, v.v.u.b == 0x102 && v.k == 1, 9, 1, 2, 1);
    ROW(A4, v.v.u.a == 5 && v.w.u.c == 6 && v.k == 2, 3, 0, 0, 5, 6, 2);
    ROW(A4, v.v.u.b == 0x102 && v.w.kind == 2 && v.k == 1, 9, 0, 1, 1, 2, 1);
    ROW(A5, v.v.u.a == 5, 3, 5);
    ROW(A5, v.v.u.b == 0x102, 9, 1, 2);
    /* string fields of LIB */
    ROW(A6, v.v.u.a == 5 && strcmp(v.k, "XYZ") == 0, A20, 0, 5, 'X', 'Y', 'Z', 0);
    ROW(A6, v.v.u.b == 0x102 && strcmp(v.k, "X") == 0, 'B', 0, 1, 2, 'X', 0);
    ROW(A7, v.v.u.a == 5 && strcmp(v.k, "AAAAAAAAAAAAAAAAAAAA") == 0, 'A', 'A', 'A', 0, 5, A20, 0);
    ROW(A7, v.v.u.b == 0x102 && strcmp(v.k, "X") == 0, 'B', 0, 1, 2, 'X', 0);
    /* OCTET STRING (CONTAINING Cont): the own Cont of each module */
    ROW(A8, v.v.a == 5 && v.k == 6, 1, 5, 6);
    ROW(L3, v.v.a == 5 && v.v.b == 0x102, 3, 5, 1, 2);
    ROW(L4, v.v.u.lo == 5, 0, 5);
    ROW(L4, v.v.kind == 2, 1);

    if (failures == 0) printf("acn-wire/060 OK\n");
    return failures != 0;
}
