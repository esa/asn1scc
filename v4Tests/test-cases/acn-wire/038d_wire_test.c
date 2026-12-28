/* Issue 402 (see 038d.asn1; run by v4Tests/scripts/runWireTests.sh at word size 8 only, ASan / UBSan, legacy and
   --acn-v2, also -slim): T5: b [present-when (i1 + i2 > 0)], i1, i2 INTEGER (-2e9..2e9): the sum passes 2^31 (-slim
   int32_t operands are cast to asn1SccSint, Fable i402 F2). At word size 4 the sum fits no integer type: the grammar is
   rejected there (cycle pw2, test-cases-32/acn/00-ExpectToFail/054), so T5 left 038, which also runs at word size 4. */
#include <stdio.h>
#include <string.h>
#include "038d.h"

static int failures = 0;

/* encode the value SET builds; expect BITS bits and exactly the bytes given (zero padded) */
#define ENCODE(T, SET, BITS, ...)                                                                       \
    do {                                                                                                \
        static const byte expected[] = {__VA_ARGS__};                                                   \
        static byte buf[T##_REQUIRED_BYTES_FOR_ACN_ENCODING + 8];                                       \
        BitStream bs;                                                                                   \
        int err = 0;                                                                                    \
        long pos;                                                                                       \
        T v;                                                                                            \
        memset(&v, 0, sizeof v);                                                                        \
        SET;                                                                                            \
        memset(buf, 0, sizeof(buf));                                                                    \
        BitStream_Init(&bs, buf, sizeof(buf));                                                          \
        if (!T##_ACN_Encode(&v, &bs, &err, TRUE) || err != 0) {                                         \
            printf("line %d: encode failed, err %d\n", __LINE__, err);                                  \
            failures++;                                                                                 \
            break;                                                                                      \
        }                                                                                               \
        pos = (long)bs.currentByte * 8 + bs.currentBit;                                                 \
        if (pos != (BITS) || memcmp(buf, expected, sizeof(expected)) != 0) {                            \
            printf("line %d: encoded %ld bits, bytes %02x %02x %02x\n", __LINE__, pos, buf[0], buf[1], buf[2]); \
            failures++;                                                                                 \
        }                                                                                               \
    } while (0)

/* encode the value SET builds; expect a failure with error code ERR, the encoder at bit BIT */
#define REJECT(T, SET, ERR, BIT)                                                                        \
    do {                                                                                                \
        static byte buf[T##_REQUIRED_BYTES_FOR_ACN_ENCODING + 8];                                       \
        BitStream bs;                                                                                   \
        int err = 0;                                                                                    \
        flag ok;                                                                                        \
        long pos;                                                                                       \
        T v;                                                                                            \
        memset(&v, 0, sizeof v);                                                                        \
        SET;                                                                                            \
        memset(buf, 0, sizeof(buf));                                                                    \
        BitStream_Init(&bs, buf, sizeof(buf));                                                          \
        ok = T##_ACN_Encode(&v, &bs, &err, TRUE);                                                       \
        pos = (long)bs.currentByte * 8 + bs.currentBit;                                                 \
        if (ok || err != (ERR) || pos != (BIT)) {                                                       \
            printf("line %d: encode ok=%d err=%d at bit %ld, expected err %d at bit %d\n", __LINE__, ok, err, \
                   pos, (int)(ERR), (int)(BIT));                                                        \
            failures++;                                                                                 \
        }                                                                                               \
    } while (0)

/* decode the bytes; expect success, the condition CHECK on the decoded value d, and the decoder at bit BITS */
#define DECODE(T, CHECK, BITS, ...)                                                                     \
    do {                                                                                                \
        static byte buf[] = {__VA_ARGS__};                                                              \
        BitStream bs;                                                                                   \
        int err = 0;                                                                                    \
        long pos;                                                                                       \
        T d;                                                                                            \
        memset(&d, 0, sizeof d);                                                                        \
        BitStream_AttachBuffer(&bs, buf, sizeof(buf));                                                  \
        if (!T##_ACN_Decode(&d, &bs, &err) || err != 0) {                                               \
            printf("line %d: decode failed, err %d\n", __LINE__, err);                                  \
            failures++;                                                                                 \
            break;                                                                                      \
        }                                                                                               \
        pos = (long)bs.currentByte * 8 + bs.currentBit;                                                 \
        if (!(CHECK) || pos != (BITS)) {                                                                \
            printf("line %d: decoded b present %d, end bit %ld\n", __LINE__, (int)d.exist.b, pos);       \
            failures++;                                                                                 \
        }                                                                                               \
    } while (0)

int main(void)
{
    /* T5: b [present-when (i1 + i2 > 0)] */
    ENCODE(T5, (v.i1 = 2000000000, v.i2 = 2000000000, v.exist.b = 1, v.b = 9), 72, 0x77, 0x35, 0x94, 0x00, 0x77, 0x35, 0x94, 0x00, 0x09);
    ENCODE(T5, (v.i1 = 2000000000, v.i2 = -2000000000, v.exist.b = 0), 64, 0x77, 0x35, 0x94, 0x00, 0x88, 0xCA, 0x6C, 0x00);
    REJECT(T5, (v.i1 = 2000000000, v.i2 = 2000000000, v.exist.b = 0), ERR_ACN_ENCODE_T5_B_PRESENT_WHEN_EXP_FAILED, 64);
    DECODE(T5, d.i1 == 2000000000 && d.i2 == 2000000000 && d.exist.b && d.b == 9, 72, 0x77, 0x35, 0x94, 0x00, 0x77, 0x35, 0x94, 0x00, 0x09);

    if (failures == 0)
        printf("all checks passed\n");
    return failures == 0 ? 0 : 1;
}
