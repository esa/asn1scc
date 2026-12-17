/* Issue 440 (cycle s3; run by v4Tests/scripts/runWireTests.sh, ASan / UBSan, legacy and --acn-v2): a null-terminated
   SEQUENCE OF / OCTET STRING that holds its maximum number of items must be followed by its termination pattern.
   Fixed streams, decoded from a buffer of their exact size: accepted values (count, items, end bit), rejections (error
   code and the bit where the decoder stopped: after the last item, the pattern is not consumed), and the encodings of
   the maximum. The rows "preset" start from a value whose count is already set: the decoder must not return TRUE with
   the count it found there. The same rows run in Ada (039_wire_test.adb), except the truncated streams. */
#include <stdio.h>
#include <string.h>
#include "039.h"

static int failures = 0;

static void check(int line, flag ok, int err, long pos, flag expOk, int expErr, long expBit, flag valueOk)
{
    if (ok != expOk || err != expErr || pos != expBit || !valueOk) {
        printf("line %d: decode ok=%d err=%d at bit %ld value %s; expected ok=%d err=%d at bit %ld\n", line, ok, err, pos,
               valueOk ? "ok" : "WRONG", expOk, expErr, expBit);
        failures++;
    }
}

/* decode the bytes into a T whose count is PRESET (a list type) and compare with EXP when the decode is expected to
   succeed */
#define DEC_LIST(T, PRESET, EXP, EXP_OK, EXP_ERR, EXP_BIT, ...)                                                       \
    do {                                                                                                              \
        static byte buf[] = {__VA_ARGS__};                                                                            \
        static const T exp_ = EXP;                                                                                    \
        BitStream bs;                                                                                                 \
        int err = 0;                                                                                                  \
        T dec;                                                                                                        \
        flag ok;                                                                                                      \
        memset(&dec, 0, sizeof dec);                                                                                  \
        dec.nCount = (PRESET);                                                                                        \
        BitStream_AttachBuffer(&bs, buf, sizeof(buf));                                                                \
        ok = T##_ACN_Decode(&dec, &bs, &err);                                                                         \
        check(__LINE__, ok, err, (long)bs.currentByte * 8 + bs.currentBit, (EXP_OK), (EXP_ERR), (EXP_BIT),             \
              !(EXP_OK) || T##_Equal(&dec, &exp_));                                                                   \
    } while (0)

/* the same for a type without a count (fixed size) or a SEQUENCE */
#define DEC(T, EXP, EXP_OK, EXP_ERR, EXP_BIT, ...)                                                                    \
    do {                                                                                                              \
        static byte buf[] = {__VA_ARGS__};                                                                            \
        static const T exp_ = EXP;                                                                                    \
        BitStream bs;                                                                                                 \
        int err = 0;                                                                                                  \
        T dec;                                                                                                        \
        flag ok;                                                                                                      \
        memset(&dec, 0, sizeof dec);                                                                                  \
        BitStream_AttachBuffer(&bs, buf, sizeof(buf));                                                                \
        ok = T##_ACN_Decode(&dec, &bs, &err);                                                                         \
        check(__LINE__, ok, err, (long)bs.currentByte * 8 + bs.currentBit, (EXP_OK), (EXP_ERR), (EXP_BIT),             \
              !(EXP_OK) || T##_Equal(&dec, &exp_));                                                                   \
    } while (0)

/* encode VAL; expect exactly the bytes given */
#define ENC(T, VAL, ...)                                                                                              \
    do {                                                                                                              \
        static const byte expected[] = {__VA_ARGS__};                                                                 \
        static const T val_ = VAL;                                                                                    \
        static byte buf[T##_REQUIRED_BYTES_FOR_ACN_ENCODING + 4];                                                     \
        BitStream bs;                                                                                                 \
        int err = 0;                                                                                                  \
        memset(buf, 0, sizeof buf);                                                                                   \
        BitStream_Init(&bs, buf, sizeof buf);                                                                         \
        if (!T##_ACN_Encode(&val_, &bs, &err, TRUE) || err != 0 ||                                                    \
            (long)bs.currentByte * 8 + bs.currentBit != (long)sizeof(expected) * 8 ||                                 \
            memcmp(buf, expected, sizeof expected) != 0) {                                                            \
            printf("line %d: encode err %d, %ld bits\n", __LINE__, err, (long)bs.currentByte * 8 + bs.currentBit);    \
            failures++;                                                                                               \
        }                                                                                                             \
    } while (0)

#define LIST4(N, A, B, C, D) { N, { A, B, C, D } }
#define ARR3(A, B, C) { { A, B, C } }
#define WRAP(N, A, B, C, D, T) { { N, { A, B, C, D } }, T }
#define NOVAL { 0 }

int main(void)
{
    /* Sq8: SEQUENCE (SIZE(0..4)) OF INTEGER (0..255), pattern FF FE */
    ENC(Sq8, LIST4(4, 1, 2, 3, 4), 0x01, 0x02, 0x03, 0x04, 0xFF, 0xFE);
    DEC_LIST(Sq8, 0, LIST4(4, 1, 2, 3, 4), TRUE, 0, 48, 0x01, 0x02, 0x03, 0x04, 0xFF, 0xFE);
    DEC_LIST(Sq8, 0, LIST4(1, 1, 0, 0, 0), TRUE, 0, 24, 0x01, 0xFF, 0xFE);
    DEC_LIST(Sq8, 0, LIST4(0, 0, 0, 0, 0), TRUE, 0, 16, 0xFF, 0xFE);
    /* four items, no pattern after them (Issue 440) */
    DEC_LIST(Sq8, 0, NOVAL, FALSE, ERR_ACN_DECODE_SQ8, 32, 0x01, 0x02, 0x03, 0x04, 0x00, 0x00);
    DEC_LIST(Sq8, 2, NOVAL, FALSE, ERR_ACN_DECODE_SQ8, 32, 0x01, 0x02, 0x03, 0x04, 0x00, 0x00);
    DEC_LIST(Sq8, 4, NOVAL, FALSE, ERR_ACN_DECODE_SQ8, 32, 0x01, 0x02, 0x03, 0x04, 0x00, 0x00);
    /* the first octet of the pattern only */
    DEC_LIST(Sq8, 0, NOVAL, FALSE, ERR_ACN_DECODE_SQ8, 32, 0x01, 0x02, 0x03, 0x04, 0xFF, 0xFF);
    /* four items and the stream ends (fewer bits than the pattern) */
    DEC_LIST(Sq8, 0, NOVAL, FALSE, ERR_ACN_DECODE_SQ8, 32, 0x01, 0x02, 0x03, 0x04, 0xFF);

    /* Oc: OCTET STRING (SIZE(0..4)), pattern FF FE */
    ENC(Oc, LIST4(4, 0xFF, 0xFF, 0xFF, 0xFF), 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFE);
    DEC_LIST(Oc, 0, LIST4(4, 0xFF, 0xFF, 0xFF, 0xFF), TRUE, 0, 48, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFE);
    DEC_LIST(Oc, 0, LIST4(2, 0xFE, 0xFF, 0, 0), TRUE, 0, 32, 0xFE, 0xFF, 0xFF, 0xFE);
    DEC_LIST(Oc, 0, NOVAL, FALSE, ERR_ACN_DECODE_OC, 32, 0x0A, 0x0B, 0x0C, 0x0D, 0xFE, 0xFF);
    DEC_LIST(Oc, 3, NOVAL, FALSE, ERR_ACN_DECODE_OC, 32, 0x0A, 0x0B, 0x0C, 0x0D, 0xFE, 0xFF);
    /* the stream ends: fewer bits than the pattern after three items */
    DEC_LIST(Oc, 0, NOVAL, FALSE, ERR_ACN_DECODE_OC, 24, 0x0A, 0x0B, 0x0C, 0x0D);

    /* SqFix: SEQUENCE (SIZE(3)) OF INTEGER (0..255), pattern FF */
    ENC(SqFix, ARR3(7, 8, 9), 0x07, 0x08, 0x09, 0xFF);
    DEC(SqFix, ARR3(7, 8, 9), TRUE, 0, 32, 0x07, 0x08, 0x09, 0xFF);
    DEC(SqFix, NOVAL, FALSE, ERR_ACN_DECODE_SQFIX, 24, 0x07, 0x08, 0x09, 0x00);
    DEC(SqFix, NOVAL, FALSE, ERR_ACN_DECODE_SQFIX, 24, 0x07, 0x08, 0x09, 0xFE);
    /* the pattern after one item: fewer items than the fixed size (C consumes the pattern) */
    DEC(SqFix, NOVAL, FALSE, ERR_ACN_DECODE_SQFIX, 16, 0x07, 0xFF, 0x09, 0xFF);

    /* OcFix: OCTET STRING (SIZE(3)), pattern FF FE */
    ENC(OcFix, ARR3(0xFF, 0x00, 0xFE), 0xFF, 0x00, 0xFE, 0xFF, 0xFE);
    DEC(OcFix, ARR3(0xFF, 0x00, 0xFE), TRUE, 0, 40, 0xFF, 0x00, 0xFE, 0xFF, 0xFE);
    DEC(OcFix, NOVAL, FALSE, ERR_ACN_DECODE_OCFIX, 24, 0x01, 0x02, 0x03, 0xFE, 0xFE);

    /* Wrap: an inline list (0..4 items, pattern FF FE) followed by an 8-bit field */
    ENC(Wrap, WRAP(4, 1, 2, 3, 4, 7), 0x01, 0x02, 0x03, 0x04, 0xFF, 0xFE, 0x07);
    DEC(Wrap, WRAP(4, 1, 2, 3, 4, 7), TRUE, 0, 56, 0x01, 0x02, 0x03, 0x04, 0xFF, 0xFE, 0x07);
    DEC(Wrap, WRAP(1, 9, 0, 0, 0, 7), TRUE, 0, 32, 0x09, 0xFF, 0xFE, 0x07);
    DEC(Wrap, NOVAL, FALSE, ERR_ACN_DECODE_WRAP_S, 32, 0x01, 0x02, 0x03, 0x04, 0x07, 0xFF, 0xFE);

    if (failures != 0) {
        printf("039: %d failures\n", failures);
        return 1;
    }
    printf("039: all rows passed\n");
    return 0;
}
