/* Checks of 062.asn1 with 062_lib, and (-DSPEC) of 062_spec.asn1 (run by v4Tests/scripts/runWireTests.sh: both orders of the
   modules, with and without a type prefix, legacy and --acn-v2; Issues 514, 517, 519, 522). Each row: a hand-written message is decoded,
   the values are checked, and the encoding of the values is the message. PREFIX is the -typePrefix; OWN / LIB: what C inserts into
   the name of a type of ACN-WIRE-MODULES / ACN-WIRE-MODULES-LIB that the other module, first on the command line, has too. */
#include <stdio.h>
#include <string.h>

#ifdef SPEC
#include "062_spec.h"
#else
#include "062.h"
#include "062_lib.h"
#endif

#define CAT2(a, b) a##b
#define CAT(a, b) CAT2(a, b)

static int failures = 0;

#define ROW(name, cond, ...) ROW2(CAT(PREFIX, name), cond, __VA_ARGS__)
#define ROW2(T, cond, ...)                                                                           \
    do {                                                                                             \
        static const byte msg[] = {__VA_ARGS__};                                                     \
        static byte in[sizeof(msg)];                                                                 \
        static byte out[CAT(T, _REQUIRED_BYTES_FOR_ACN_ENCODING)];                                   \
        static T v;                                                                                  \
        BitStream s;                                                                                 \
        int err = 0;                                                                                 \
        memcpy(in, msg, sizeof(msg));                                                                \
        CAT(T, _Initialize)(&v);                                                                     \
        BitStream_AttachBuffer(&s, in, (long)sizeof(in));                                            \
        flag ok = CAT(T, _ACN_Decode)(&v, &s, &err) && BitStream_GetLength(&s) == (long)sizeof(msg) && (cond); \
        if (!ok) { fprintf(stderr, "line %d: decoding, error %d\n", __LINE__, err); failures++; }    \
        BitStream_Init(&s, out, (long)sizeof(out));                                                  \
        ok = CAT(T, _ACN_Encode)(&v, &s, &err, TRUE) && BitStream_GetLength(&s) == (long)sizeof(msg) \
            && memcmp(out, msg, sizeof(msg)) == 0;                                                   \
        if (!ok) { fprintf(stderr, "line %d: encoding, error %d\n", __LINE__, err); failures++; }    \
    } while (0)

int main(void)
{
#ifdef SPEC
    ROW(Spc, v.z.k == 5, 0, 5);
    ROW(ACN_WIRE_SPEC_LIB_Spc, v.z.k == 0x102, 0, 1, 2);
#else
    /* the same path in both modules: a parameter, a CONTAINING with a size field */
    ROW(CAT(OWN, Rec), v.v.nCount == 2 && v.v.arr[0] == 1 && v.v.arr[1] == 2 && v.w.k == 5, 2, 1, 1, 2, 5);
    ROW(CAT(LIB, Rec), v.v.nCount == 1 && v.v.arr[0] == 0x102 && v.w.k == 0x304, 1, 2, 1, 2, 3, 4);
    /* parameters of LIB's types: imported, named by the ACN only, IA5String and INTEGER, through a second type, a third module */
    ROW(P1, v.v.u.x == 5 && v.u.u.x == 6, 0, 5, 6);
    ROW(P1, v.v.u.y == 0x102 && v.u.u.y == 0x304, 1, 1, 2, 3, 4);
    ROW(P2, v.v.u.a == 5 && v.k == 2, 3, 5, 2);
    ROW(P2, v.v.u.b == 0x102 && v.k == 0, 9, 1, 2, 0);
    ROW(P3, v.v.u.x == 5 && v.l.nCount == 2 && v.l.arr[0] == 7 && v.l.arr[1] == 8, 'A', 0, 2, 5, 7, 8);
    ROW(P3, v.v.u.y == 0x102 && v.l.nCount == 0, 'B', 0, 0, 1, 2);
    ROW(P4, v.w.v.u.x == 5 && v.w.i == 6, 0, 5, 6);
    ROW(P4, v.w.v.u.y == 0x102 && v.w.i == 6, 1, 1, 2, 6);
    ROW(T1, v.v.u.x == 5 && v.w.i == 6 && v.w.v.u.x == 7, 0, 5, 6, 7);
    ROW(T1, v.v.u.y == 0x102 && v.w.i == 6 && v.w.v.u.y == 0x304, 1, 1, 2, 6, 3, 4);
    /* the item a of the two types Disc */
    if ((int)own_disc != 2 || (int)lib_disc != 3) { fprintf(stderr, "Disc: %d %d\n", (int)own_disc, (int)lib_disc); failures++; }
    /* the field range-1 */
    ROW(P5, v.v.u.lo == 5, 0, 5);
    ROW(P5, v.v.u.hi == 0x102, 1, 1, 2);
#endif
    if (failures == 0) printf("acn-wire/062 OK\n");
    return failures != 0;
}
