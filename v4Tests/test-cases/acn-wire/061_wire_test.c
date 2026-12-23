/* Every value of 061_values.asn1 (cycle py1) in uPER and ACN, as "<value> <encoding> <bits> <hex>" (061_expected.txt), decoded
   back and compared. Run by v4Tests/scripts/runWireTests.sh with -typePrefix ASN1SCC_. */
#include <stdio.h>
#include <string.h>
#include "061_values.h"

static int failures = 0;

// not in 061_values.asn1: the constant of a fixed-size alias of a type of variable size does not compile (Issue 524)
static const ASN1SCC_S6 s6a = {.o = {.nCount = 2, .arr = {0xAA, 0xBB}}, .b = {.nCount = 8, .arr = {0xA5}}, .l = {.nCount = 2, .arr = {1, 2}}, .z = TRUE};

static void row(const char *name, const char *enc, const byte *buf, const BitStream *bs, flag good) {
    long bits = bs->currentByte * 8L + bs->currentBit;
    printf("%s %s %ld ", name, enc, bits);
    for (long i = 0; i < (bits + 7) / 8; i++) printf("%02X", buf[i]);
    printf("%s\n", good ? "" : " FAILED");
    if (!good) failures++;
}

#define ENC(NAME, T, E, SIZE, ENCODE, DECODE) do { \
    static byte buf[SIZE + 1]; static ASN1SCC_##T back; BitStream w, r; int err = 0; flag good; \
    ASN1SCC_##T##_Initialize(&back); BitStream_Init(&w, buf, SIZE); good = ENCODE(&NAME, &w, &err, TRUE); \
    BitStream_AttachBuffer(&r, buf, SIZE); \
    good = good && DECODE(&back, &r, &err) && ASN1SCC_##T##_Equal(&NAME, &back) && r.currentByte == w.currentByte && r.currentBit == w.currentBit; \
    row(#NAME, E, buf, &w, good); } while (0)
#define ROW(NAME, T) \
    ENC(NAME, T, "UPER", ASN1SCC_##T##_REQUIRED_BYTES_FOR_ENCODING, ASN1SCC_##T##_Encode, ASN1SCC_##T##_Decode); \
    ENC(NAME, T, "ACN", ASN1SCC_##T##_REQUIRED_BYTES_FOR_ACN_ENCODING, ASN1SCC_##T##_ACN_Encode, ASN1SCC_##T##_ACN_Decode)

int main(void) {
    ROW(s1a, S1);
    ROW(s2a, S2);
    ROW(s2b, S2);
    ROW(s3a, S3);
    ROW(s3b, S3);
    ROW(s4a, S4);
    ROW(s5a, S5);
    ROW(a1a, A1);
    ROW(a1b, A1);
    ROW(a2a, A2);
    ROW(a2b, A2);
    ROW(a3a, A3);
    ROW(a4a, A4);
    ROW(a5a, A5);
    ROW(a5b, A5);
    ROW(a5c, A5);
    ROW(a5d, A5);
    ROW(w1a, W1);
    ROW(w2a, W2);
    ROW(w2b, W2);
    ROW(x1a, X1);
    ROW(x2a, X2);
    ROW(x2b, X2);
    ROW(x3a, X3);
    ROW(x3b, X3);
    ROW(c1a, C1);
    ROW(c2a, C2);
    ROW(c3a, C3);
    ROW(i1a, I1);
    ROW(i2a, I2);
    ROW(ex1, E1x);
    ROW(ex2, E1x);
    ROW(n1a, N1);
    ROW(n2a, N2);
    ROW(n2b, N2);
    ROW(n3a, N3);
    ROW(n4a, N4);
    ROW(n4b, N4);
    ROW(n5a, N5);
    ROW(n6a, N6);
    ROW(n6b, N6);
    ROW(h1a, H);
    ROW(t1a, Two);
    ROW(n7a, N7);
    ROW(c4a, C4);
    ROW(n8a, N8);
    ROW(n9a, N9);
    ROW(x4a, X4);
    ROW(x5a, X5);
    ROW(s6a, S6);
    ROW(s7a, S7);
    ROW(s8a, S8);
    ROW(s9a, S9);
    ROW(x7a, X7);
    ROW(x8a, X8);
    ROW(x9a, X9);
    ROW(x9b, X9);
    ROW(q1a, N10);
    ROW(q1b, N10);
    ROW(a6a, A6);
    ROW(a7a, A7);
    ROW(a8a, A8);
    ROW(x6a, X6);
    ROW(x6b, X6);
    return failures != 0;
}
