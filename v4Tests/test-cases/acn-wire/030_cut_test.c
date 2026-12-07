/* Round trips of 030_cut.asn1 / 030_cut.acn (run by v4Tests/scripts/runWireTests.sh, --acn-v2, ASan / UBSan; Issue
   309 cut round): the values of the review that master encodes and decodes and that the exposed-field patches of the
   branch broke before the cut (TopA: the false fallback over a present `y`, TopS: an empty list overriding the size of
   a present `y` with 203, TopC: the compiler stopped, TopT: an IA5String field whose fallback raised in Ada). TopE (an inline CHOICE selected by the field) is
   checked by its Ada build under -gnatwae only: master gives it no patch at all, so none of its values round-trips
   (Issue 309 H2a, kept by the cut). These fields keep master's code; each value must encode with
   error code 0, decode with error code 0 to an equal value and consume exactly the encoded bits. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "030_cut.h"

static int n_failed = 0;

#define ROUND_TRIP(T, name, v)                                                             \
    do {                                                                                   \
        static byte buf[T##_REQUIRED_BYTES_FOR_ACN_ENCODING + 1];                          \
        static T dec;                                                                      \
        BitStream s;                                                                       \
        int e = 77;                                                                        \
        long end;                                                                          \
        memset(buf, 0, sizeof buf);                                                        \
        BitStream_Init(&s, buf, (long)sizeof buf);                                         \
        if (!T##_ACN_Encode(v, &s, &e, TRUE) || e != 0) {                                  \
            fprintf(stderr, "%s: encode failed, code %d\n", name, e);                      \
            n_failed++;                                                                    \
            break;                                                                         \
        }                                                                                  \
        end = s.currentByte * 8 + s.currentBit;                                            \
        BitStream_AttachBuffer(&s, buf, (long)sizeof buf);                                 \
        memset(&dec, 0, sizeof dec);                                                       \
        e = 77;                                                                            \
        if (!T##_ACN_Decode(&dec, &s, &e) || e != 0 || !T##_Equal(v, &dec)                \
            || s.currentByte * 8 + s.currentBit != end) {                                  \
            fprintf(stderr, "%s: decode failed, code %d, end %ld of %ld\n", name, e,       \
                    s.currentByte * 8 + s.currentBit, end);                                \
            n_failed++;                                                                    \
        }                                                                                  \
    } while (0)

int main(void)
{
    {
        static TopA v;
        memset(&v, 0, sizeof v);
        v.head.a = 5;
        v.recip.exist.s1 = 1;
        v.recip.s1.exist.y = 1;
        v.recip.s1.y = 2;
        ROUND_TRIP(TopA, "TopA y present, other / s2 / s3 absent", &v);
    }
    {
        static TopC v;
        memset(&v, 0, sizeof v);
        v.exist.pay = 1;
        v.pay.bytes.nCount = 1;
        v.pay.bytes.arr[0] = 0xAB;
        ROUND_TRIP(TopC, "TopC pay.bytes = 'AB'H", &v);
    }
    {
        static TopS v;
        memset(&v, 0, sizeof v);
        v.w.head.a = 5;
        v.items.nCount = 0;
        v.exist.y = 1;
        v.y.nCount = 0;
        ROUND_TRIP(TopS, "TopS items empty, y = ''H", &v);
    }
    {
        static TopT v;
        memset(&v, 0, sizeof v);
        v.head.a = 5;
        v.exist.cs = 1;
        v.cs.kind = s2_PRESENT;
        v.cs.u.s2 = 7;
        ROUND_TRIP(TopT, "TopT cs s2", &v);
    }
    if (n_failed != 0) {
        printf("acn-wire 030 cut: %d values failed\n", n_failed);
        return 1;
    }
    printf("acn-wire 030 cut: all values round-trip\n");
    return 0;
}
