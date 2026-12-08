/* Checks of 032.asn1 / 032.acn (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2; coverage cycle 15s): an
   Ada align-to-next whose residue (position - origin) mod 8 the earlier siblings of its SEQUENCE prove drops its test
   and pads by a computed amount, (N - (position - origin) mod N) mod N. Round trips cannot see a wrong amount (encoder
   and decoder share the template: a modulus 8 for a word / dword alignment, or N bits at residue 0, still decode), so
   the bytes are pinned: BPad (byte alignment, residue always 5: always pads), BNever (residue always 0: never pads),
   WPad (word alignment, residue 3), DPad (dword alignment, residue 1); controls whose alignment keeps its test (an
   OCTET / BIT STRING CONTAINING of a type aligned in its own ACN, directly and through an alias, is not an anchor: the
   contents' alignment runs inside the region): NOct, NBit, NAlias. COuter / COuterW: BPad / WPad as OCTET STRING CONTAINING
   contents after a 3- / 2-bit field and the length, so the contents start off an octet boundary: --acn-v2 aligns them
   from the contents' origin (legacy: a stream of their own, same bytes), which a decided amount without the origin
   gets wrong. SExt: a string sized by an ACN field between two aligned fields: the encoder's residue is proved (7 per
   character), the decoder's is not (it accepts every length 0 .. 3, the SIZE minimum is checked by the validator):
   only the encoder drops its test. The expected bytes are those of the C code (C
   aligns through the RTL, unchanged; legacy == --acn-v2). Each value is encoded from start bits 0, 3, 5, 11, 13, 19
   and 29 (residues mod 16 / 32 differ) into a buffer of exactly (start + REQUIRED_BITS + 7) / 8 octets: success, end
   bit position and bytes pinned, nothing written after the end; then decoded from the written octets only (Equal,
   end position). runWireTests.sh also counts the decided alignments per Ada subprogram. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "032.h"

static const char* cur_name = "";
static int cur_off = -1;

#define CHECK(c)                                                                          \
    do {                                                                                  \
        if (!(c)) {                                                                       \
            fprintf(stderr, "%s:%d: %s from bit %d: check failed: %s\n", __FILE__,        \
                    __LINE__, cur_name, cur_off, #c);                                     \
            abort();                                                                      \
        }                                                                                 \
    } while (0)

typedef struct {
    int off;         /* start bit */
    int end;         /* end bit position of the encoding */
    byte bytes[10];  /* the (end + 7) / 8 octets written */
} Row;

static const Row rows_BPad[] = {
    {0, 32, {0xA0, 0xA5, 0x98, 0x3C}},
    {3, 32, {0x14, 0xA5, 0x98, 0x3C}},
    {5, 32, {0x05, 0xA5, 0x98, 0x3C}},
    {11, 40, {0x00, 0x14, 0xA5, 0x98, 0x3C}},
    {13, 40, {0x00, 0x05, 0xA5, 0x98, 0x3C}},
    {19, 48, {0x00, 0x00, 0x14, 0xA5, 0x98, 0x3C}},
    {29, 56, {0x00, 0x00, 0x00, 0x05, 0xA5, 0x98, 0x3C}},
};

static void check_BPad(void)
{
    for (size_t k = 0; k < sizeof rows_BPad / sizeof rows_BPad[0]; k++) {
        const Row* w = &rows_BPad[k];
        const long n = (w->off + BPad_REQUIRED_BITS_FOR_ACN_ENCODING + 7) / 8;
        byte* buf = calloc((size_t)n, 1);
        BitStream bs;
        int err = -1;
        BPad v;
        BPad d;
        cur_name = "BPad";
        cur_off = w->off;
        CHECK(buf != NULL);
        BPad_Initialize(&v);
        v.x = 5; v.a = 165; v.f = 19; v.b = 60;
        BitStream_Init(&bs, buf, n);
        bs.currentByte = w->off / 8;
        bs.currentBit = w->off % 8;
        CHECK(BPad_ACN_Encode(&v, &bs, &err, TRUE));
        CHECK(err == 0);
        CHECK(bs.currentByte * 8 + bs.currentBit == w->end);
        CHECK(memcmp(buf, w->bytes, (size_t)((w->end + 7) / 8)) == 0);
        for (long i = (w->end + 7) / 8; i < n; i++) {
            CHECK(buf[i] == 0);
        }
        CHECK(bs.alignOrigin == 0);
        memset(buf, 0, (size_t)n);
        memcpy(buf, w->bytes, (size_t)((w->end + 7) / 8));
        BitStream_AttachBuffer(&bs, buf, n);
        bs.currentByte = w->off / 8;
        bs.currentBit = w->off % 8;
        BPad_Initialize(&d);
        CHECK(BPad_ACN_Decode(&d, &bs, &err));
        CHECK(BPad_Equal(&d, &v));
        CHECK(bs.currentByte * 8 + bs.currentBit == w->end);
        CHECK(bs.alignOrigin == 0);
        free(buf);
    }
}

static const Row rows_BNever[] = {
    {0, 32, {0xC0, 0x81, 0x7E, 0xC3}},
    {3, 32, {0x18, 0x81, 0x7E, 0xC3}},
    {5, 32, {0x06, 0x81, 0x7E, 0xC3}},
    {11, 40, {0x00, 0x18, 0x81, 0x7E, 0xC3}},
    {13, 40, {0x00, 0x06, 0x81, 0x7E, 0xC3}},
    {19, 48, {0x00, 0x00, 0x18, 0x81, 0x7E, 0xC3}},
    {29, 56, {0x00, 0x00, 0x00, 0x06, 0x81, 0x7E, 0xC3}},
};

static void check_BNever(void)
{
    for (size_t k = 0; k < sizeof rows_BNever / sizeof rows_BNever[0]; k++) {
        const Row* w = &rows_BNever[k];
        const long n = (w->off + BNever_REQUIRED_BITS_FOR_ACN_ENCODING + 7) / 8;
        byte* buf = calloc((size_t)n, 1);
        BitStream bs;
        int err = -1;
        BNever v;
        BNever d;
        cur_name = "BNever";
        cur_off = w->off;
        CHECK(buf != NULL);
        BNever_Initialize(&v);
        v.x = 6; v.a = 129; v.y = 126; v.b = 195;
        BitStream_Init(&bs, buf, n);
        bs.currentByte = w->off / 8;
        bs.currentBit = w->off % 8;
        CHECK(BNever_ACN_Encode(&v, &bs, &err, TRUE));
        CHECK(err == 0);
        CHECK(bs.currentByte * 8 + bs.currentBit == w->end);
        CHECK(memcmp(buf, w->bytes, (size_t)((w->end + 7) / 8)) == 0);
        for (long i = (w->end + 7) / 8; i < n; i++) {
            CHECK(buf[i] == 0);
        }
        CHECK(bs.alignOrigin == 0);
        memset(buf, 0, (size_t)n);
        memcpy(buf, w->bytes, (size_t)((w->end + 7) / 8));
        BitStream_AttachBuffer(&bs, buf, n);
        bs.currentByte = w->off / 8;
        bs.currentBit = w->off % 8;
        BNever_Initialize(&d);
        CHECK(BNever_ACN_Decode(&d, &bs, &err));
        CHECK(BNever_Equal(&d, &v));
        CHECK(bs.currentByte * 8 + bs.currentBit == w->end);
        CHECK(bs.alignOrigin == 0);
        free(buf);
    }
}

static const Row rows_WPad[] = {
    {0, 40, {0x60, 0x5A, 0xC0, 0x00, 0x99}},
    {3, 40, {0x0C, 0x5A, 0xC0, 0x00, 0x99}},
    {5, 40, {0x03, 0x5A, 0xC0, 0x00, 0x99}},
    {11, 40, {0x00, 0x0C, 0x5A, 0xC0, 0x99}},
    {13, 40, {0x00, 0x03, 0x5A, 0xC0, 0x99}},
    {19, 56, {0x00, 0x00, 0x0C, 0x5A, 0xC0, 0x00, 0x99}},
    {29, 56, {0x00, 0x00, 0x00, 0x03, 0x5A, 0xC0, 0x99}},
};

static void check_WPad(void)
{
    for (size_t k = 0; k < sizeof rows_WPad / sizeof rows_WPad[0]; k++) {
        const Row* w = &rows_WPad[k];
        const long n = (w->off + WPad_REQUIRED_BITS_FOR_ACN_ENCODING + 7) / 8;
        byte* buf = calloc((size_t)n, 1);
        BitStream bs;
        int err = -1;
        WPad v;
        WPad d;
        cur_name = "WPad";
        cur_off = w->off;
        CHECK(buf != NULL);
        WPad_Initialize(&v);
        v.x = 3; v.a = 90; v.f = 6; v.w = 153;
        BitStream_Init(&bs, buf, n);
        bs.currentByte = w->off / 8;
        bs.currentBit = w->off % 8;
        CHECK(WPad_ACN_Encode(&v, &bs, &err, TRUE));
        CHECK(err == 0);
        CHECK(bs.currentByte * 8 + bs.currentBit == w->end);
        CHECK(memcmp(buf, w->bytes, (size_t)((w->end + 7) / 8)) == 0);
        for (long i = (w->end + 7) / 8; i < n; i++) {
            CHECK(buf[i] == 0);
        }
        CHECK(bs.alignOrigin == 0);
        memset(buf, 0, (size_t)n);
        memcpy(buf, w->bytes, (size_t)((w->end + 7) / 8));
        BitStream_AttachBuffer(&bs, buf, n);
        bs.currentByte = w->off / 8;
        bs.currentBit = w->off % 8;
        WPad_Initialize(&d);
        CHECK(WPad_ACN_Decode(&d, &bs, &err));
        CHECK(WPad_Equal(&d, &v));
        CHECK(bs.currentByte * 8 + bs.currentBit == w->end);
        CHECK(bs.alignOrigin == 0);
        free(buf);
    }
}

static const Row rows_DPad[] = {
    {0, 40, {0xE0, 0x0F, 0x80, 0x00, 0xF0}},
    {3, 40, {0x1C, 0x0F, 0x80, 0x00, 0xF0}},
    {5, 40, {0x07, 0x0F, 0x80, 0x00, 0xF0}},
    {11, 40, {0x00, 0x1C, 0x0F, 0x80, 0xF0}},
    {13, 40, {0x00, 0x07, 0x0F, 0x80, 0xF0}},
    {19, 72, {0x00, 0x00, 0x1C, 0x0F, 0x80, 0x00, 0x00, 0x00, 0xF0}},
    {29, 72, {0x00, 0x00, 0x00, 0x07, 0x0F, 0x80, 0x00, 0x00, 0xF0}},
};

static void check_DPad(void)
{
    for (size_t k = 0; k < sizeof rows_DPad / sizeof rows_DPad[0]; k++) {
        const Row* w = &rows_DPad[k];
        const long n = (w->off + DPad_REQUIRED_BITS_FOR_ACN_ENCODING + 7) / 8;
        byte* buf = calloc((size_t)n, 1);
        BitStream bs;
        int err = -1;
        DPad v;
        DPad d;
        cur_name = "DPad";
        cur_off = w->off;
        CHECK(buf != NULL);
        DPad_Initialize(&v);
        v.x = 7; v.a = 15; v.f = 1; v.d = 240;
        BitStream_Init(&bs, buf, n);
        bs.currentByte = w->off / 8;
        bs.currentBit = w->off % 8;
        CHECK(DPad_ACN_Encode(&v, &bs, &err, TRUE));
        CHECK(err == 0);
        CHECK(bs.currentByte * 8 + bs.currentBit == w->end);
        CHECK(memcmp(buf, w->bytes, (size_t)((w->end + 7) / 8)) == 0);
        for (long i = (w->end + 7) / 8; i < n; i++) {
            CHECK(buf[i] == 0);
        }
        CHECK(bs.alignOrigin == 0);
        memset(buf, 0, (size_t)n);
        memcpy(buf, w->bytes, (size_t)((w->end + 7) / 8));
        BitStream_AttachBuffer(&bs, buf, n);
        bs.currentByte = w->off / 8;
        bs.currentBit = w->off % 8;
        DPad_Initialize(&d);
        CHECK(DPad_ACN_Decode(&d, &bs, &err));
        CHECK(DPad_Equal(&d, &v));
        CHECK(bs.currentByte * 8 + bs.currentBit == w->end);
        CHECK(bs.alignOrigin == 0);
        free(buf);
    }
}

static const Row rows_NOct[] = {
    {0, 24, {0xAA, 0xB0, 0x77}},
    {3, 24, {0x15, 0x56, 0x77}},
    {5, 32, {0x05, 0x55, 0x80, 0x77}},
    {11, 32, {0x00, 0x15, 0x56, 0x77}},
    {13, 40, {0x00, 0x05, 0x55, 0x80, 0x77}},
    {19, 40, {0x00, 0x00, 0x15, 0x56, 0x77}},
    {29, 56, {0x00, 0x00, 0x00, 0x05, 0x55, 0x80, 0x77}},
};

static void check_NOct(void)
{
    for (size_t k = 0; k < sizeof rows_NOct / sizeof rows_NOct[0]; k++) {
        const Row* w = &rows_NOct[k];
        const long n = (w->off + NOct_REQUIRED_BITS_FOR_ACN_ENCODING + 7) / 8;
        byte* buf = calloc((size_t)n, 1);
        BitStream bs;
        int err = -1;
        NOct v;
        NOct d;
        cur_name = "NOct";
        cur_off = w->off;
        CHECK(buf != NULL);
        NOct_Initialize(&v);
        v.x = 5; v.c.v = 171; v.b = 119;
        BitStream_Init(&bs, buf, n);
        bs.currentByte = w->off / 8;
        bs.currentBit = w->off % 8;
        CHECK(NOct_ACN_Encode(&v, &bs, &err, TRUE));
        CHECK(err == 0);
        CHECK(bs.currentByte * 8 + bs.currentBit == w->end);
        CHECK(memcmp(buf, w->bytes, (size_t)((w->end + 7) / 8)) == 0);
        for (long i = (w->end + 7) / 8; i < n; i++) {
            CHECK(buf[i] == 0);
        }
        CHECK(bs.alignOrigin == 0);
        memset(buf, 0, (size_t)n);
        memcpy(buf, w->bytes, (size_t)((w->end + 7) / 8));
        BitStream_AttachBuffer(&bs, buf, n);
        bs.currentByte = w->off / 8;
        bs.currentBit = w->off % 8;
        NOct_Initialize(&d);
        CHECK(NOct_ACN_Decode(&d, &bs, &err));
        CHECK(NOct_Equal(&d, &v));
        CHECK(bs.currentByte * 8 + bs.currentBit == w->end);
        CHECK(bs.alignOrigin == 0);
        free(buf);
    }
}

static const Row rows_NBit[] = {
    {0, 24, {0x41, 0x54, 0xEE}},
    {3, 32, {0x08, 0x2A, 0x80, 0xEE}},
    {5, 32, {0x02, 0x0A, 0xA0, 0xEE}},
    {11, 40, {0x00, 0x08, 0x2A, 0x80, 0xEE}},
    {13, 40, {0x00, 0x02, 0x0A, 0xA0, 0xEE}},
    {19, 48, {0x00, 0x00, 0x08, 0x2A, 0x80, 0xEE}},
    {29, 56, {0x00, 0x00, 0x00, 0x02, 0x0A, 0xA0, 0xEE}},
};

static void check_NBit(void)
{
    for (size_t k = 0; k < sizeof rows_NBit / sizeof rows_NBit[0]; k++) {
        const Row* w = &rows_NBit[k];
        const long n = (w->off + NBit_REQUIRED_BITS_FOR_ACN_ENCODING + 7) / 8;
        byte* buf = calloc((size_t)n, 1);
        BitStream bs;
        int err = -1;
        NBit v;
        NBit d;
        cur_name = "NBit";
        cur_off = w->off;
        CHECK(buf != NULL);
        NBit_Initialize(&v);
        v.x = 2; v.c.v = 85; v.b = 238;
        BitStream_Init(&bs, buf, n);
        bs.currentByte = w->off / 8;
        bs.currentBit = w->off % 8;
        CHECK(NBit_ACN_Encode(&v, &bs, &err, TRUE));
        CHECK(err == 0);
        CHECK(bs.currentByte * 8 + bs.currentBit == w->end);
        CHECK(memcmp(buf, w->bytes, (size_t)((w->end + 7) / 8)) == 0);
        for (long i = (w->end + 7) / 8; i < n; i++) {
            CHECK(buf[i] == 0);
        }
        CHECK(bs.alignOrigin == 0);
        memset(buf, 0, (size_t)n);
        memcpy(buf, w->bytes, (size_t)((w->end + 7) / 8));
        BitStream_AttachBuffer(&bs, buf, n);
        bs.currentByte = w->off / 8;
        bs.currentBit = w->off % 8;
        NBit_Initialize(&d);
        CHECK(NBit_ACN_Decode(&d, &bs, &err));
        CHECK(NBit_Equal(&d, &v));
        CHECK(bs.currentByte * 8 + bs.currentBit == w->end);
        CHECK(bs.alignOrigin == 0);
        free(buf);
    }
}

static const Row rows_NAlias[] = {
    {0, 24, {0x81, 0x20, 0x34}},
    {3, 24, {0x10, 0x24, 0x34}},
    {5, 32, {0x04, 0x09, 0x00, 0x34}},
    {11, 32, {0x00, 0x10, 0x24, 0x34}},
    {13, 40, {0x00, 0x04, 0x09, 0x00, 0x34}},
    {19, 40, {0x00, 0x00, 0x10, 0x24, 0x34}},
    {29, 56, {0x00, 0x00, 0x00, 0x04, 0x09, 0x00, 0x34}},
};

static void check_NAlias(void)
{
    for (size_t k = 0; k < sizeof rows_NAlias / sizeof rows_NAlias[0]; k++) {
        const Row* w = &rows_NAlias[k];
        const long n = (w->off + NAlias_REQUIRED_BITS_FOR_ACN_ENCODING + 7) / 8;
        byte* buf = calloc((size_t)n, 1);
        BitStream bs;
        int err = -1;
        NAlias v;
        NAlias d;
        cur_name = "NAlias";
        cur_off = w->off;
        CHECK(buf != NULL);
        NAlias_Initialize(&v);
        v.x = 4; v.c.v = 18; v.b = 52;
        BitStream_Init(&bs, buf, n);
        bs.currentByte = w->off / 8;
        bs.currentBit = w->off % 8;
        CHECK(NAlias_ACN_Encode(&v, &bs, &err, TRUE));
        CHECK(err == 0);
        CHECK(bs.currentByte * 8 + bs.currentBit == w->end);
        CHECK(memcmp(buf, w->bytes, (size_t)((w->end + 7) / 8)) == 0);
        for (long i = (w->end + 7) / 8; i < n; i++) {
            CHECK(buf[i] == 0);
        }
        CHECK(bs.alignOrigin == 0);
        memset(buf, 0, (size_t)n);
        memcpy(buf, w->bytes, (size_t)((w->end + 7) / 8));
        BitStream_AttachBuffer(&bs, buf, n);
        bs.currentByte = w->off / 8;
        bs.currentBit = w->off % 8;
        NAlias_Initialize(&d);
        CHECK(NAlias_ACN_Decode(&d, &bs, &err));
        CHECK(NAlias_Equal(&d, &v));
        CHECK(bs.currentByte * 8 + bs.currentBit == w->end);
        CHECK(bs.alignOrigin == 0);
        free(buf);
    }
}

static const Row rows_COuter[] = {
    {0, 37, {0xCD, 0x05, 0x2C, 0xC1, 0xE0}},
    {3, 40, {0x19, 0xA0, 0xA5, 0x98, 0x3C}},
    {5, 42, {0x06, 0x68, 0x29, 0x66, 0x0F, 0x00}},
    {11, 48, {0x00, 0x19, 0xA0, 0xA5, 0x98, 0x3C}},
    {13, 50, {0x00, 0x06, 0x68, 0x29, 0x66, 0x0F, 0x00}},
    {19, 56, {0x00, 0x00, 0x19, 0xA0, 0xA5, 0x98, 0x3C}},
    {29, 66, {0x00, 0x00, 0x00, 0x06, 0x68, 0x29, 0x66, 0x0F, 0x00}},
};

static void check_COuter(void)
{
    for (size_t k = 0; k < sizeof rows_COuter / sizeof rows_COuter[0]; k++) {
        const Row* w = &rows_COuter[k];
        const long n = (w->off + COuter_REQUIRED_BITS_FOR_ACN_ENCODING + 7) / 8;
        byte* buf = calloc((size_t)n, 1);
        BitStream bs;
        int err = -1;
        COuter v;
        COuter d;
        cur_name = "COuter";
        cur_off = w->off;
        CHECK(buf != NULL);
        COuter_Initialize(&v);
        v.x = 6; v.c.x = 5; v.c.a = 165; v.c.f = 19; v.c.b = 60;
        BitStream_Init(&bs, buf, n);
        bs.currentByte = w->off / 8;
        bs.currentBit = w->off % 8;
        CHECK(COuter_ACN_Encode(&v, &bs, &err, TRUE));
        CHECK(err == 0);
        CHECK(bs.currentByte * 8 + bs.currentBit == w->end);
        CHECK(memcmp(buf, w->bytes, (size_t)((w->end + 7) / 8)) == 0);
        for (long i = (w->end + 7) / 8; i < n; i++) {
            CHECK(buf[i] == 0);
        }
        CHECK(bs.alignOrigin == 0);
        memset(buf, 0, (size_t)n);
        memcpy(buf, w->bytes, (size_t)((w->end + 7) / 8));
        BitStream_AttachBuffer(&bs, buf, n);
        bs.currentByte = w->off / 8;
        bs.currentBit = w->off % 8;
        COuter_Initialize(&d);
        CHECK(COuter_ACN_Decode(&d, &bs, &err));
        CHECK(COuter_Equal(&d, &v));
        CHECK(bs.currentByte * 8 + bs.currentBit == w->end);
        CHECK(bs.alignOrigin == 0);
        free(buf);
    }
}

static const Row rows_SExt[] = {
    {0, 40, {0x40, 0x81, 0x83, 0x08, 0x7E}},
    {3, 40, {0x08, 0x81, 0x83, 0x08, 0x7E}},
    {5, 40, {0x02, 0x81, 0x83, 0x08, 0x7E}},
    {11, 48, {0x00, 0x08, 0x81, 0x83, 0x08, 0x7E}},
    {13, 48, {0x00, 0x02, 0x81, 0x83, 0x08, 0x7E}},
    {19, 56, {0x00, 0x00, 0x08, 0x81, 0x83, 0x08, 0x7E}},
    {29, 64, {0x00, 0x00, 0x00, 0x02, 0x81, 0x83, 0x08, 0x7E}},
};

static void check_SExt(void)
{
    for (size_t k = 0; k < sizeof rows_SExt / sizeof rows_SExt[0]; k++) {
        const Row* w = &rows_SExt[k];
        const long n = (w->off + SExt_REQUIRED_BITS_FOR_ACN_ENCODING + 7) / 8;
        byte* buf = calloc((size_t)n, 1);
        BitStream bs;
        int err = -1;
        SExt v;
        SExt d;
        cur_name = "SExt";
        cur_off = w->off;
        CHECK(buf != NULL);
        SExt_Initialize(&v);
        v.a = 129; strcpy(v.b, "AB"); v.d = 126;
        BitStream_Init(&bs, buf, n);
        bs.currentByte = w->off / 8;
        bs.currentBit = w->off % 8;
        CHECK(SExt_ACN_Encode(&v, &bs, &err, TRUE));
        CHECK(err == 0);
        CHECK(bs.currentByte * 8 + bs.currentBit == w->end);
        CHECK(memcmp(buf, w->bytes, (size_t)((w->end + 7) / 8)) == 0);
        for (long i = (w->end + 7) / 8; i < n; i++) {
            CHECK(buf[i] == 0);
        }
        CHECK(bs.alignOrigin == 0);
        memset(buf, 0, (size_t)n);
        memcpy(buf, w->bytes, (size_t)((w->end + 7) / 8));
        BitStream_AttachBuffer(&bs, buf, n);
        bs.currentByte = w->off / 8;
        bs.currentBit = w->off % 8;
        SExt_Initialize(&d);
        CHECK(SExt_ACN_Decode(&d, &bs, &err));
        CHECK(SExt_Equal(&d, &v));
        CHECK(bs.currentByte * 8 + bs.currentBit == w->end);
        CHECK(bs.alignOrigin == 0);
        free(buf);
    }
}

static const Row rows_COuterW[] = {
    {0, 44, {0xA6, 0x05, 0xAC, 0x00, 0x09, 0x90}},
    {3, 47, {0x14, 0xC0, 0xB5, 0x80, 0x01, 0x32}},
    {5, 49, {0x05, 0x30, 0x2D, 0x60, 0x00, 0x4C, 0x80}},
    {11, 55, {0x00, 0x14, 0xC0, 0xB5, 0x80, 0x01, 0x32}},
    {13, 57, {0x00, 0x05, 0x30, 0x2D, 0x60, 0x00, 0x4C, 0x80}},
    {19, 63, {0x00, 0x00, 0x14, 0xC0, 0xB5, 0x80, 0x01, 0x32}},
    {29, 73, {0x00, 0x00, 0x00, 0x05, 0x30, 0x2D, 0x60, 0x00, 0x4C, 0x80}},
};

static void check_COuterW(void)
{
    for (size_t k = 0; k < sizeof rows_COuterW / sizeof rows_COuterW[0]; k++) {
        const Row* w = &rows_COuterW[k];
        const long n = (w->off + COuterW_REQUIRED_BITS_FOR_ACN_ENCODING + 7) / 8;
        byte* buf = calloc((size_t)n, 1);
        BitStream bs;
        int err = -1;
        COuterW v;
        COuterW d;
        cur_name = "COuterW";
        cur_off = w->off;
        CHECK(buf != NULL);
        COuterW_Initialize(&v);
        v.x = 2; v.c.x = 3; v.c.a = 90; v.c.f = 6; v.c.w = 153;
        BitStream_Init(&bs, buf, n);
        bs.currentByte = w->off / 8;
        bs.currentBit = w->off % 8;
        CHECK(COuterW_ACN_Encode(&v, &bs, &err, TRUE));
        CHECK(err == 0);
        CHECK(bs.currentByte * 8 + bs.currentBit == w->end);
        CHECK(memcmp(buf, w->bytes, (size_t)((w->end + 7) / 8)) == 0);
        for (long i = (w->end + 7) / 8; i < n; i++) {
            CHECK(buf[i] == 0);
        }
        CHECK(bs.alignOrigin == 0);
        memset(buf, 0, (size_t)n);
        memcpy(buf, w->bytes, (size_t)((w->end + 7) / 8));
        BitStream_AttachBuffer(&bs, buf, n);
        bs.currentByte = w->off / 8;
        bs.currentBit = w->off % 8;
        COuterW_Initialize(&d);
        CHECK(COuterW_ACN_Decode(&d, &bs, &err));
        CHECK(COuterW_Equal(&d, &v));
        CHECK(bs.currentByte * 8 + bs.currentBit == w->end);
        CHECK(bs.alignOrigin == 0);
        free(buf);
    }
}

int main(void)
{
    check_BPad();
    check_BNever();
    check_WPad();
    check_DPad();
    check_NOct();
    check_NBit();
    check_NAlias();
    check_COuter();
    check_SExt();
    check_COuterW();
    printf("acn-wire 032: all rows passed\n");
    return 0;
}
