/* Checks of 037.asn1 / 037.acn (run by v4Tests/scripts/runWireTests.sh; legacy and --acn-v2; ASan / UBSan; q/issues.md
   Issues 400 / 407). Each row is encoded into a buffer of exactly REQUIRED_BYTES (TRUE, error code 0), decoded from the
   written octets (TRUE, error code 0, Equal), and printed as "<row> <bits> <hex>"; runWireTests.sh compares the output
   with 037_expected.txt, the table 037_wire_test.py checks the Python backend against. REJECT rows: the encoder returns FALSE with a nonzero
   error code. */
#include <stdio.h>
#include <string.h>

#include "037.h"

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

#define CH_A(x, val) ((x).kind = ChL_a_PRESENT, (x).u.a = (val))
#define CH_B(x) ((x).kind = ChL_b_PRESENT, (x).u.b = TRUE)
#define CH_C(x, val) ((x).kind = ChL_c_PRESENT, (x).u.c = (val))

int main(void)
{
    ROW("Lit.a", Lit, (CH_A(v.item, 5), v.t = 3));
    ROW("Lit.b", Lit, (CH_B(v.item), v.t = 3));
    ROW("Lit.c", Lit, (CH_C(v.item, 200), v.t = 3));
    ROW("Inl.a", Inl, (v.item.kind = Inl_item_a_PRESENT, v.item.u.a = 5, v.t = 3));
    ROW("Inl.b", Inl, (v.item.kind = Inl_item_b_PRESENT, v.item.u.b = TRUE, v.t = 3));
    ROW("Outer", Outer, (CH_C(v.body.item, 200), v.body.z = 4, v.t = 3));
    ROW("Nest", Nest, (CH_C(v.hdr.item, 200), v.hdr.y = 4, v.t = 3));
    ROW("Opt", Opt, (v.exist.item = 1, CH_C(v.item, 200), v.t = 3));
    ROW("Two.cc", Two, (CH_C(v.i1, 200), CH_C(v.i2, 200)));
    ROW("Two.ba", Two, (CH_B(v.i1), CH_A(v.i2, 7)));
    ROW("Sib", Sib, (v.hdr.q = 9, CH_C(v.item, 200)));
    ROW("Plain", Plain, (CH_C(v.item, 200), v.t = 3));
    ROW("Body", Body, (CH_C(v.item, 200), v.z = 4));
    ROW("Text.a", Text, (CH_A(v.item, 5), v.t = 3));
    ROW("Text.c", Text, (CH_C(v.item, 200), v.t = 3));
    ROW("OuterI", OuterI, (v.body.item.kind = BodyI_item_a_PRESENT, v.body.item.u.a = 5, v.body.z = 4, v.t = 3));
    ROW("Dft.b", Dft, (v.exist.item = 1, CH_B(v.item), v.t = 3));
    ROW("Dft.c", Dft, (v.exist.item = 1, CH_C(v.item, 200), v.t = 3));
    ROW("Top", Top, (v.item.kind = ChP_a_PRESENT, v.item.u.a = 5, v.t = 3));
    ROW("Clash", Clash, (v.h1.q = 9, v.h2.q = 4, CH_A(v.first, 5), CH_B(v.second)));
    ROW("SibS", SibS, (v.hdr.q = 9, CH_A(v.item, 5)));
    ROW("Pw.present", Pw, (v.d = 2, v.exist.x = 1, v.x = TRUE));
    ROW("Pw.absent", Pw, (v.d = 1, v.exist.x = 0));
    REJECT("Pw.bad1", Pw, (v.d = 1, v.exist.x = 1, v.x = TRUE));
    REJECT("Pw.bad2", Pw, (v.d = 2, v.exist.x = 0));
    ROW("Po.present", Po, (v.d = 2, v.exist.x = 1, v.x = TRUE));
    ROW("Po.absent", Po, (v.d = 1, v.exist.x = 0));
    REJECT("Po.bad", Po, (v.d = 2, v.exist.x = 0));
    return failures == 0 ? 0 : 1;
}
