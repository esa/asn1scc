/* Checks of 037b.asn1 / 037b.acn (run by v4Tests/scripts/runWireTests.sh; legacy and --acn-v2; ASan / UBSan; q/issues.md
   Issue 429). Each row is encoded into a buffer of exactly REQUIRED_BYTES (TRUE, error code 0), decoded from the
   written octets (TRUE, error code 0, Equal), and printed as "<row> <bits> <hex>"; runWireTests.sh compares the output
   with 037b_expected.txt, the table 037b_wire_test.py checks the Python backend against. REJECT rows: the encoder returns FALSE with a nonzero
   error code. */
#include <stdio.h>
#include <string.h>

#include "037b.h"

static int failures = 0;

#define ROW(NAME, T, INIT)                                                                                           \
    do {                                                                                                             \
        ASN1SCC_##T v;                                                                                               \
        ASN1SCC_##T d;                                                                                               \
        byte buf[ASN1SCC_##T##_REQUIRED_BYTES_FOR_ACN_ENCODING];                                                     \
        BitStream bs;                                                                                                \
        int err = 0;                                                                                                 \
        ASN1SCC_##T##_Initialize(&v);                                                                                \
        INIT;                                                                                                        \
        memset(buf, 0, sizeof buf);                                                                                  \
        BitStream_Init(&bs, buf, sizeof buf);                                                                        \
        if (!ASN1SCC_##T##_ACN_Encode(&v, &bs, &err, TRUE) || err != 0) {                                            \
            printf("%s encode FAILED (error %d)\n", NAME, err);                                                      \
            failures++;                                                                                              \
            break;                                                                                                   \
        }                                                                                                            \
        long bits = bs.currentByte * 8L + bs.currentBit;                                                             \
        int nBytes = (int)((bits + 7) / 8);                                                                          \
        printf("%s %ld ", NAME, bits);                                                                               \
        for (int i = 0; i < nBytes; i++)                                                                             \
            printf("%02x", buf[i]);                                                                                  \
        printf("\n");                                                                                                \
        BitStream_AttachBuffer(&bs, buf, (long)nBytes);                                                              \
        ASN1SCC_##T##_Initialize(&d);                                                                                \
        if (!ASN1SCC_##T##_ACN_Decode(&d, &bs, &err) || err != 0 || !ASN1SCC_##T##_Equal(&v, &d)) {                  \
            printf("%s decode FAILED (error %d)\n", NAME, err);                                                      \
            failures++;                                                                                              \
        }                                                                                                            \
    } while (0)

/* a value whose presence contradicts the present-when expression: the encoder returns FALSE with an error code */
#define REJECT(NAME, T, INIT)                                                                                        \
    do {                                                                                                             \
        ASN1SCC_##T v;                                                                                               \
        byte buf[ASN1SCC_##T##_REQUIRED_BYTES_FOR_ACN_ENCODING];                                                     \
        BitStream bs;                                                                                                \
        int err = 0;                                                                                                 \
        ASN1SCC_##T##_Initialize(&v);                                                                                \
        INIT;                                                                                                        \
        BitStream_Init(&bs, buf, sizeof buf);                                                                        \
        if (ASN1SCC_##T##_ACN_Encode(&v, &bs, &err, TRUE) || err == 0) {                                             \
            printf("%s accepted (error %d)\n", NAME, err);                                                           \
            failures++;                                                                                              \
            break;                                                                                                   \
        }                                                                                                            \
        printf("%s rejected\n", NAME);                                                                               \
    } while (0)

int main(void)
{
    ROW("Imported.a", Imported, (v.item.kind = Ch_a_PRESENT, v.item.u.a = 5, v.t = 3));
    ROW("Imported.b", Imported, (v.item.kind = Ch_b_PRESENT, v.item.u.b = TRUE, v.t = 3));
    ROW("E1", E1, (v.hdr.c1.kind = ChL_a_PRESENT, v.hdr.c1.u.a = 5, v.hdr.c2.kind = Ch_a_PRESENT, v.hdr.c2.u.a = 6, v.hdr.y = 2, v.t = 3));
    ROW("G2", G2, (v.item.kind = ChM_a_PRESENT, v.item.u.a = 5, v.t = 3));
    return failures == 0 ? 0 : 1;
}
