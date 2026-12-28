/* Checks of 029.asn1 (run by v4Tests/scripts/runWireTests.sh; Issue 602): X.690 8.5, the bytes are worked out with exact fractions. */
#include <stdio.h>
#include <string.h>
#include "029.h"

#if FP_WORD_SIZE == 8
#define ROW_VALUE(d, f) d
#define ROW_BYTES(d, f) d
#else
#define ROW_VALUE(d, f) f
#define ROW_BYTES(d, f) f
#endif

static int failed = 0;

static int from_hex(const char *h, byte *b)
{
    int n = 0;
    unsigned x;
    for (; sscanf(h, "%2x", &x) == 1; h += 2) b[n++] = (byte)x;
    return n;
}

static void row(const char *name, R v, const char *hex, flag encoded)
{
    byte exp[R_REQUIRED_BYTES_FOR_ENCODING] = {0}, b[R_REQUIRED_BYTES_FOR_ENCODING] = {0};
    int n = from_hex(hex, exp), e = 0;
    R d = 5;
    BitStream s;
    if (encoded) {
        BitStream_Init(&s, b, (long)sizeof b);
        if (!R_Encode(&v, &s, &e, TRUE) || BitStream_GetLength(&s) != n || memcmp(b, exp, sizeof b) != 0) { failed++; printf("%s FAILED: encoding\n", name); }
    }
    BitStream_AttachBuffer(&s, exp, (long)sizeof exp);
    if (!R_Decode(&d, &s, &e) || memcmp(&d, &v, sizeof d) != 0) { failed++; printf("%s FAILED: decoding, %g\n", name, (double)d); }
}

static void refused(const char *hex)
{
    byte b[14] = {0};
    int e = 0;
    S d;
    BitStream s;
    from_hex(hex, b);
    BitStream_AttachBuffer(&s, b, (long)sizeof b);
    if (S_Decode(&d, &s, &e)) { failed++; printf("%s FAILED: accepted\n", hex); }
}

int main(void)
{
    row("1.0", 1, ROW_BYTES("0980CC10000000000000", "0580E9800000"), TRUE);
    row("smallest number", ROW_VALUE(0x1p-1074, 0x1p-149f), ROW_BYTES("0A81FB9A10000000000000", "0681FF54800000"), TRUE);
    row("-3 * smallest", ROW_VALUE(-0x3p-1074, -0x3p-149f), ROW_BYTES("0AC1FB9B18000000000000", "06C1FF55C00000"), TRUE);
    row("largest subnormal", ROW_VALUE(0xFFFFFFFFFFFFFp-1074, 0x7FFFFFp-149f), ROW_BYTES("0A81FBCD1FFFFFFFFFFFFE", "0681FF6AFFFFFE"), TRUE);
    row("smallest normal", ROW_VALUE(0x1p-1022, 0x1p-126f), ROW_BYTES("0A81FBCE10000000000000", "0681FF6B800000"), TRUE);
    row("2 ** (-972) or 2 ** (-105)", ROW_VALUE(0x1p-972, 0x1p-105f), ROW_BYTES("0A81FC0010000000000000", "058080800000"), TRUE);
    row("-2 ** (-971) or -2 ** (-104)", ROW_VALUE(-0x1p-971, -0x1p-104f), ROW_BYTES("0AC1FC0110000000000000", "05C081800000"), TRUE);
    row("largest number", ROW_VALUE(0x1FFFFFFFFFFFFFp971, 0xFFFFFFp104f), ROW_BYTES("0A8103CB1FFFFFFFFFFFFF", "058068FFFFFF"), TRUE);
    /* the forms of other encoders: odd mantissa, base 8 and 16 with a scale factor, 3 octets of exponent, no value but zero */
    row("odd mantissa", ROW_VALUE(0x1p-1074, 0x1p-149f), ROW_BYTES("0481FBCE01", "0481FF6B01"), FALSE);
    row("base 8", ROW_VALUE(0x1p-1074, 0x1p-149f), ROW_BYTES("0491FE9A01", "0394CE01"), FALSE);
    row("base 16", ROW_VALUE(0x1p-1074, 0x1p-149f), ROW_BYTES("04A9FEF301", "03ACDA01"), FALSE);
    row("3 octets of exponent", ROW_VALUE(0x1p-1074, 0x1p-149f), ROW_BYTES("0582FFFBCE01", "0582FFFF6B01"), FALSE);
    row("factor 8, mantissa of full length", ROW_VALUE(0x1p66, 0x1p34f), ROW_BYTES("0A8C008000000000000000", "068C0080000000"), FALSE);
    row("mantissa 0", 0, "04817FFF00", FALSE);
    refused("0D80000100000000000000000000");    /* 13 octets */
    refused("FF05");
    refused("0340090907");                      /* PLUS-INFINITY with 3 octets */
    refused("03B0010107");                      /* base bits 11: reserved */
    refused("0B800001020304050607080907");      /* mantissa of 9 octets; 7 is the field behind the REAL */
    if (sizeof(asn1SccMantissa) == 4) refused("0980CC1000000000000007");    /* 1.0 of a 64-bit encoder: mantissa of 7 octets */
    printf("uper-wire/029 (C, %d, %d): %s\n", WORD_SIZE, FP_WORD_SIZE, failed ? "FAILED" : "passed");
    return failed != 0;
}
