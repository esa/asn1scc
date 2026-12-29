/* Checks of 030.asn1 / 030.acn (run by v4Tests/scripts/runWireTests.sh; Issue 594). The bytes come from asn1tools: for uPER of the types
   without the values, for ACN with the sizes of the values in the OCTET STRINGs and the BIT STRING. */
#include <stdio.h>
#include <string.h>
#include "030.h"

static int failed = 0;
static void check(const char *name, int ok) { if (!ok) { failed++; printf("%s FAILED\n", name); } }

int main(void)
{
    static const byte uper[] = {0x20, 0x20, 0x40, 0x05, 0x53, 0x87, 0x11, 0x56, 0x43, 0x10, 0x10, 0x20, 0x10, 0x20, 0x0E};
    static const byte acn[] = {0x01, 0x02, 0x00, 0xD3, 0x87, 0x11, 0x56, 0x43, 0x00, 0x81, 0x00, 0x81, 0x00, 0x70};
    const Msg v = {.one = {2, {1, 2}}, .two = {1, {1}}, .bts = {3, {0xA0}}, .str = "ab", .num = "45", .chr = "abc",
                   .tmp = {.o = {2, {1, 2}}}, .fix = {{1, 2}}, .exc = {1, {7}}};
    /* h, 3 bits of length and 7 bits each: "ab" and x TRUE; "abc" */
    static const byte two[] = {0x38, 0x71, 0x40}, three[] = {0x58, 0x71, 0x63, 0xFF};
    byte b[Msg_REQUIRED_BYTES_FOR_ENCODING + Msg_REQUIRED_BYTES_FOR_ACN_ENCODING] = {0}, h[sizeof three];
    /* one octet of length and "ab", z TRUE */
    static const byte big[] = {0x02, 0xC3, 0x8A, 0, 0, 0};
    byte g[sizeof big];
    Hbg hb;
    Msg d;
    Hdr hd;
    BitStream s;
    int e = 0;
    BitStream_Init(&s, b, Msg_REQUIRED_BYTES_FOR_ENCODING);
    check("uPER encode", Msg_Encode(&v, &s, &e, TRUE) && BitStream_GetLength(&s) == (int)sizeof uper && memcmp(b, uper, sizeof uper) == 0);
    BitStream_AttachBuffer(&s, b, (long)sizeof uper);
    check("uPER decode", Msg_Decode(&d, &s, &e) && Msg_Equal(&d, &v));
    memset(b, 0, sizeof b);
    BitStream_Init(&s, b, Msg_REQUIRED_BYTES_FOR_ACN_ENCODING);
    check("ACN encode", Msg_ACN_Encode(&v, &s, &e, TRUE) && BitStream_GetLength(&s) == (int)sizeof acn && memcmp(b, acn, sizeof acn) == 0);
    BitStream_AttachBuffer(&s, b, (long)sizeof acn);
    check("ACN decode", Msg_ACN_Decode(&d, &s, &e) && Msg_Equal(&d, &v));
    memcpy(h, two, sizeof two);
    BitStream_AttachBuffer(&s, h, (long)sizeof two);
    check("ACN field of 2 characters", Hdr_ACN_Decode(&hd, &s, &e) && hd.c.kind == x_PRESENT && hd.c.u.x);
    memcpy(h, three, sizeof three);
    BitStream_AttachBuffer(&s, h, (long)sizeof three);
    /* refused behind the length, before the characters */
    check("ACN field of 3 characters", !Hdr_ACN_Decode(&hd, &s, &e) && e != 0 && s.currentByte == 0 && s.currentBit == 3);
    memcpy(g, big, sizeof big);
    BitStream_AttachBuffer(&s, g, (long)sizeof big);
    check("ACN field of 70000, 2 characters", Hbg_ACN_Decode(&hb, &s, &e) && hb.c.kind == z_PRESENT && hb.c.u.z);
    g[0] = 3;
    BitStream_AttachBuffer(&s, g, (long)sizeof big);
    check("ACN field of 70000, 3 characters", !Hbg_ACN_Decode(&hb, &s, &e) && e != 0 && s.currentByte == 1 && s.currentBit == 0);
    if (failed) return 1;
    printf("uper-wire 030: sizes of values OK\n");
    return 0;
}
