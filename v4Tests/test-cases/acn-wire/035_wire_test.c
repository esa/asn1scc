/* HEX / BIT literals as present-when values where the number is the determinant's wire bits (cycle h1; run by
   v4Tests/scripts/runWireTests.sh, ASan / UBSan, legacy and --acn-v2). Fixed streams: the determinant bits written as
   HEX in the grammar select that alternative (a round trip alone would also pass with a reading shared by encoder and
   decoder), the alternatives encode to exactly these bits, and a determinant that matches no alternative is rejected
   with the CHOICE's error code at the end of the determinant. */
#include <stdio.h>
#include <string.h>
#include "035.h"

static int failures = 0;

/* decode the bytes; expect selector KIND, item value 9 in member SEL, and the decoder at bit BITS */
#define DECODE(T, KIND, SEL, BITS, ...)                                                                \
    do {                                                                                                \
        static byte buf[] = {__VA_ARGS__};                                                              \
        BitStream bs;                                                                                   \
        int err = 0;                                                                                    \
        T dec;                                                                                          \
        long pos;                                                                                       \
        memset(&dec, 0, sizeof dec);                                                                    \
        BitStream_AttachBuffer(&bs, buf, sizeof(buf));                                                  \
        if (!T##_ACN_Decode(&dec, &bs, &err) || err != 0) {                                             \
            printf("line %d: decode failed, err %d\n", __LINE__, err);                                  \
            failures++;                                                                                 \
            break;                                                                                      \
        }                                                                                               \
        pos = (long)bs.currentByte * 8 + bs.currentBit;                                                 \
        if (dec.item.kind != KIND || dec.item.u.SEL != 9 || pos != (BITS)) {                            \
            printf("line %d: decoded kind %d, end bit %ld\n", __LINE__, (int)dec.item.kind, pos);       \
            failures++;                                                                                 \
        }                                                                                               \
    } while (0)

/* decode the bytes; expect a failure with error code ERR at bit BIT */
#define REJECT(T, ERR, BIT, ...)                                                                        \
    do {                                                                                                \
        static byte buf[] = {__VA_ARGS__};                                                              \
        BitStream bs;                                                                                   \
        int err = 0;                                                                                    \
        T dec;                                                                                          \
        flag ok;                                                                                        \
        long pos;                                                                                       \
        memset(&dec, 0, sizeof dec);                                                                    \
        BitStream_AttachBuffer(&bs, buf, sizeof(buf));                                                  \
        ok = T##_ACN_Decode(&dec, &bs, &err);                                                           \
        pos = (long)bs.currentByte * 8 + bs.currentBit;                                                 \
        if (ok || err != (ERR) || pos != (BIT)) {                                                       \
            printf("line %d: decode ok=%d err=%d at bit %ld, expected err %d at bit %d\n", __LINE__, ok, err, \
                   pos, (int)(ERR), (int)(BIT));                                                        \
            failures++;                                                                                 \
        }                                                                                               \
    } while (0)

/* encode selector KIND with value 7 in member SEL; expect exactly BITS bits, the bytes given (zero padded) */
#define ENCODE(T, KIND, SEL, BITS, ...)                                                                 \
    do {                                                                                                \
        static const byte expected[] = {__VA_ARGS__};                                                   \
        static byte buf[T##_REQUIRED_BYTES_FOR_ACN_ENCODING + 16];                                      \
        BitStream bs;                                                                                   \
        int err = 0;                                                                                    \
        long pos;                                                                                       \
        T v;                                                                                            \
        memset(&v, 0, sizeof v);                                                                        \
        v.item.kind = KIND;                                                                             \
        v.item.u.SEL = 7;                                                                               \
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

int main(void)
{
    /* pos-int 16 bits big-endian: a '0102'H, b '0201'H, c '1111111111111110'B */
    DECODE(BePDU, BePDU_item_a_PRESENT, a, 24, 0x01, 0x02, 0x09);
    DECODE(BePDU, BePDU_item_b_PRESENT, b, 24, 0x02, 0x01, 0x09);
    DECODE(BePDU, BePDU_item_c_PRESENT, c, 24, 0xFF, 0xFE, 0x09);
    ENCODE(BePDU, BePDU_item_a_PRESENT, a, 24, 0x01, 0x02, 0x07);
    ENCODE(BePDU, BePDU_item_b_PRESENT, b, 24, 0x02, 0x01, 0x07);
    ENCODE(BePDU, BePDU_item_c_PRESENT, c, 24, 0xFF, 0xFE, 0x07);
    REJECT(BePDU, ERR_ACN_DECODE_BEPDU_ITEM, 16, 0x01, 0x01, 0x09);

    /* twos-complement 16 bits: a '0001'H, b '7FFF'H (largest positive), c '0 1 0 0'H; FF FF is -1: no alternative */
    DECODE(SgnPDU, SgnPDU_item_a_PRESENT, a, 24, 0x00, 0x01, 0x09);
    DECODE(SgnPDU, SgnPDU_item_b_PRESENT, b, 24, 0x7F, 0xFF, 0x09);
    DECODE(SgnPDU, SgnPDU_item_c_PRESENT, c, 24, 0x01, 0x00, 0x09);
    ENCODE(SgnPDU, SgnPDU_item_a_PRESENT, a, 24, 0x00, 0x01, 0x07);
    ENCODE(SgnPDU, SgnPDU_item_b_PRESENT, b, 24, 0x7F, 0xFF, 0x07);
    ENCODE(SgnPDU, SgnPDU_item_c_PRESENT, c, 24, 0x01, 0x00, 0x07);
    REJECT(SgnPDU, ERR_ACN_DECODE_SGNPDU_ITEM, 16, 0xFF, 0xFF, 0x09);

    /* pos-int 12 bits: a 'ABC'H, b '00F'H, c '100000000000'B; the item follows in the next 8 bits */
    DECODE(N12PDU, N12PDU_item_a_PRESENT, a, 20, 0xAB, 0xC0, 0x90);
    DECODE(N12PDU, N12PDU_item_b_PRESENT, b, 20, 0x00, 0xF0, 0x90);
    DECODE(N12PDU, N12PDU_item_c_PRESENT, c, 20, 0x80, 0x00, 0x90);
    ENCODE(N12PDU, N12PDU_item_a_PRESENT, a, 20, 0xAB, 0xC0, 0x70);
    ENCODE(N12PDU, N12PDU_item_b_PRESENT, b, 20, 0x00, 0xF0, 0x70);
    ENCODE(N12PDU, N12PDU_item_c_PRESENT, c, 20, 0x80, 0x00, 0x70);
    REJECT(N12PDU, ERR_ACN_DECODE_N12PDU_ITEM, 12, 0x00, 0x10, 0x90);

    /* INTEGER (0..15) without ACN encoding: 4 bits holding the value; a '0F'H, b '1010'B, c '1'H */
    DECODE(UperPDU, UperPDU_item_a_PRESENT, a, 12, 0xF0, 0x90);
    DECODE(UperPDU, UperPDU_item_b_PRESENT, b, 12, 0xA0, 0x90);
    DECODE(UperPDU, UperPDU_item_c_PRESENT, c, 12, 0x10, 0x90);
    ENCODE(UperPDU, UperPDU_item_a_PRESENT, a, 12, 0xF0, 0x70);
    ENCODE(UperPDU, UperPDU_item_b_PRESENT, b, 12, 0xA0, 0x70);
    ENCODE(UperPDU, UperPDU_item_c_PRESENT, c, 12, 0x10, 0x70);
    REJECT(UperPDU, ERR_ACN_DECODE_UPERPDU_ITEM, 4, 0x20, 0x90);

    /* parameterised CHOICE, argument = pos-int 16 bits: a '0102'H, b '0201'H, c 'FFFE'H */
    DECODE(ParPDU, Alt_a_PRESENT, a, 24, 0x01, 0x02, 0x09);
    DECODE(ParPDU, Alt_b_PRESENT, b, 24, 0x02, 0x01, 0x09);
    DECODE(ParPDU, Alt_c_PRESENT, c, 24, 0xFF, 0xFE, 0x09);
    ENCODE(ParPDU, Alt_a_PRESENT, a, 24, 0x01, 0x02, 0x07);
    ENCODE(ParPDU, Alt_b_PRESENT, b, 24, 0x02, 0x01, 0x07);
    ENCODE(ParPDU, Alt_c_PRESENT, c, 24, 0xFF, 0xFE, 0x07);

    if (failures == 0)
        printf("all checks passed\n");
    return failures == 0 ? 0 : 1;
}
