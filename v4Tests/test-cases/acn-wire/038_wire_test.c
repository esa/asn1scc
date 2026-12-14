/* Present-when expressions on unsigned INTEGER fields are evaluated in the signed integer type (Issue 402; Issue 416:
   a unary minus operand of '+'; run by v4Tests/scripts/runWireTests.sh, ASan / UBSan, legacy and --acn-v2, also
   -wordSize 4 and -slim). Fixed streams pin which values of int1 make b present: b [present-when (int1 - 3 > 2)] is
   absent for int1 = 1, 2 (before: unsigned 1 - 3 wrapped, so the encoder required b and the decoder read it) and 5,
   present for 6. A value whose presence disagrees with the expression is rejected with the component's
   PRESENT_WHEN_EXP_FAILED code; the encoder still writes b when it is present (the check is the last part). */
#include <stdio.h>
#include <string.h>
#include "038.h"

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
    /* T1: b [present-when (int1 - 3 > 2)] */
    ENCODE(T1, (v.int1 = 1, v.exist.b = 0), 8, 0x01);
    ENCODE(T1, (v.int1 = 2, v.exist.b = 0), 8, 0x02);
    ENCODE(T1, (v.int1 = 5, v.exist.b = 0), 8, 0x05);
    ENCODE(T1, (v.int1 = 6, v.exist.b = 1, v.b = 9), 16, 0x06, 0x09);
    REJECT(T1, (v.int1 = 1, v.exist.b = 1, v.b = 9), ERR_ACN_ENCODE_T1_B_PRESENT_WHEN_EXP_FAILED, 16);
    REJECT(T1, (v.int1 = 6, v.exist.b = 0), ERR_ACN_ENCODE_T1_B_PRESENT_WHEN_EXP_FAILED, 8);
    DECODE(T1, d.int1 == 1 && !d.exist.b, 8, 0x01, 0x09);
    DECODE(T1, d.int1 == 2 && !d.exist.b, 8, 0x02, 0x09);
    DECODE(T1, d.int1 == 6 && d.exist.b && d.b == 9, 16, 0x06, 0x09);

    /* T2: b [present-when (int1 == int2)], int1 unsigned, int2 signed */
    ENCODE(T2, (v.int1 = 3, v.int2 = 3, v.exist.b = 1, v.b = 9), 24, 0x03, 0x03, 0x09);
    ENCODE(T2, (v.int1 = 0, v.int2 = 0, v.exist.b = 1, v.b = 9), 24, 0x00, 0x00, 0x09);
    ENCODE(T2, (v.int1 = 3, v.int2 = -3, v.exist.b = 0), 16, 0x03, 0xFD);
    REJECT(T2, (v.int1 = 3, v.int2 = 3, v.exist.b = 0), ERR_ACN_ENCODE_T2_B_PRESENT_WHEN_EXP_FAILED, 16);
    REJECT(T2, (v.int1 = 3, v.int2 = -3, v.exist.b = 1, v.b = 9), ERR_ACN_ENCODE_T2_B_PRESENT_WHEN_EXP_FAILED, 24);
    DECODE(T2, d.int1 == 3 && d.int2 == -3 && !d.exist.b, 16, 0x03, 0xFD, 0x09);
    DECODE(T2, d.int1 == 3 && d.int2 == 3 && d.exist.b && d.b == 9, 24, 0x03, 0x03, 0x09);

    /* T3: b [present-when (int1 + -3 > 2)] (Issue 416: a unary minus operand of '+') */
    ENCODE(T3, (v.int1 = 1, v.exist.b = 0), 8, 0x01);
    ENCODE(T3, (v.int1 = 6, v.exist.b = 1, v.b = 9), 16, 0x06, 0x09);
    REJECT(T3, (v.int1 = 1, v.exist.b = 1, v.b = 9), ERR_ACN_ENCODE_T3_B_PRESENT_WHEN_EXP_FAILED, 16);
    DECODE(T3, d.int1 == 1 && !d.exist.b, 8, 0x01, 0x09);
    DECODE(T3, d.int1 == 6 && d.exist.b && d.b == 9, 16, 0x06, 0x09);

    /* T4: b [present-when (u + w > 5)], u, w INTEGER (0..2^31 - 1): the sum passes the signed maximum at word size 4,
       where the expression keeps the unsigned type (converted, it would overflow) */
    ENCODE(T4, (v.u = 2147483647, v.w = 1, v.exist.b = 1, v.b = 9), 72, 0x7F, 0xFF, 0xFF, 0xFF, 0x00, 0x00, 0x00, 0x01, 0x09);
    ENCODE(T4, (v.u = 0, v.w = 5, v.exist.b = 0), 64, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x05);
    REJECT(T4, (v.u = 2147483647, v.w = 1, v.exist.b = 0), ERR_ACN_ENCODE_T4_B_PRESENT_WHEN_EXP_FAILED, 64);
    DECODE(T4, d.u == 2147483647 && d.w == 1 && d.exist.b && d.b == 9, 72, 0x7F, 0xFF, 0xFF, 0xFF, 0x00, 0x00, 0x00, 0x01, 0x09);
    DECODE(T4, d.u == 0 && d.w == 5 && !d.exist.b, 64, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x05, 0x09);

    /* T5: b [present-when (i1 + i2 > 0)], i1, i2 INTEGER (-2e9..2e9): the sum passes 2^31 (-slim int32_t operands are
       cast, Fable F2); at word size 4 the expression keeps the 32-bit type, whose overflow is Issue 422: no rows there */
    if (sizeof(asn1SccSint) == 8) {
        ENCODE(T5, (v.i1 = 2000000000, v.i2 = 2000000000, v.exist.b = 1, v.b = 9), 72, 0x77, 0x35, 0x94, 0x00, 0x77, 0x35, 0x94, 0x00, 0x09);
        ENCODE(T5, (v.i1 = 2000000000, v.i2 = -2000000000, v.exist.b = 0), 64, 0x77, 0x35, 0x94, 0x00, 0x88, 0xCA, 0x6C, 0x00);
        REJECT(T5, (v.i1 = 2000000000, v.i2 = 2000000000, v.exist.b = 0), ERR_ACN_ENCODE_T5_B_PRESENT_WHEN_EXP_FAILED, 64);
        DECODE(T5, d.i1 == 2000000000 && d.i2 == 2000000000 && d.exist.b && d.b == 9, 72, 0x77, 0x35, 0x94, 0x00, 0x77, 0x35, 0x94, 0x00, 0x09);
    }

    if (failures == 0)
        printf("all checks passed\n");
    return failures == 0 ? 0 : 1;
}
