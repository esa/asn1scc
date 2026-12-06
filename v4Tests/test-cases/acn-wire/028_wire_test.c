/* Checks of 028.asn1 / 028.acn (legacy and --acn-v2) and, with -DWIRE_ACNV2, 028v2.asn1 / 028v2.acn (--acn-v2 only;
   legacy cannot build these shapes), run by v4Tests/scripts/runWireTests.sh, built with -DNDEBUG and ASan / UBSan;
   Issue 307: an align-to-next inside the contents of an OCTET / BIT STRING CONTAINING counts from the first bit of the
   contents, as when the contents are encoded alone. Legacy encodes the contents in a stream of their own, so it always
   did; --acn-v2 runs them in place on the enclosing stream and counted from the start of the buffer, so it wrote other
   bytes whenever the contents did not start at a multiple of the alignment (also a word / dword alignment inside a
   region starting on an odd byte). Shapes (028): the issue example (TA embedded length, TA2 external size), word
   alignment with the region at byte 3 (TW), dword alignment with the region at bit 37 (TD), BIT STRING regions (TBE,
   TBX), a nested region followed by an aligned component of the outer contents (TN: the inner region must give the
   outer origin back), an aligned component after the region at the top level (TZ), an aligned deferred ACN field
   inside the contents (DA, DA2), a one-octet FIXED region (TF), SEQUENCE OF elements that are regions (TS), a control
   without alignment (T0). Expected bytes: legacy's (the compiler before the fix, legacy mode), for both modes.
   Shapes (028v2): a CHOICE region sized by one ACN parameter (TCH, index; TCHP, present-when; TCHB, BIT STRING): the
   origin is the start of the selected alternative's contents, so the contents bytes equal the contents encoded alone
   (checked below), while the CHOICE's own alignment (TCHW) and an alternative's alignment at the site (TCHA) stay in
   the enclosing coordinates; contents with an ACN parameter (TP, TPB: AC 07 40 00 50 C0 from bit 0, worked out by
   hand); a site that overrides the contents' encoding with an aligned component (TSP); TQ for the failed encode.
   Each value is encoded from start bits 0, 3, 5, 11, 13, 19 and 29 into a heap buffer of exactly
   (start + REQUIRED_BITS + 7) / 8 octets: TRUE, error code 0, end bit position and bytes pinned (the octets after the
   end stay zero), the alignment origin of the stream back to 0, then decoded from the written octets only (Equal, end
   position, origin 0); the same success into every buffer from exactly the octets used up to the full size; every
   shorter buffer that holds the start bit: FALSE, ERR_BITSTREAM_OVERFLOW (-1), the overflow member set, the stream
   position pinned (per mode; some refusals land in the padding inside a region whose origin is not 0) and inside the
   buffer, origin 0. Also: a region whose length is one octet short, so that its view ends with the padding inside the
   contents, is rejected by the decoder (TA, TA2); with -DWIRE_ACNV2 the contents of the CHOICE regions equal their
   encoding alone, and an encode that fails inside the contents of a region (TQ: two consumers of one ACN field
   disagree, the contents' function returns early) leaves the origin 0, so the stream encodes the next value as a fresh
   one. CHECK, not assert: NDEBUG removes assert. The Ada twins 028_wire_test.adb / 028v2_wire_test.adb check the full
   rows. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "028.h"
#ifdef WIRE_ACNV2
#include "028v2.h"
#endif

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
    int off;            /* start bit */
    int end;            /* end bit position of the encoding */
    byte bytes[16];      /* the (end + 7) / 8 octets written */
    int firstShort;     /* the shortest buffer (octets) that holds the start bit */
    int nShort;         /* buffers firstShort .. firstShort + nShort - 1 = one octet short of the encoding */
    int shortPos[12];    /* stream position after the refused write, per short buffer (--acn-v2) */
    int shortPosLeg[12]; /* the same in legacy (legacy refuses at other positions where it writes a field
                               bit by bit or encodes CONTAINING contents in a temporary stream) */
} Row;

/* full buffers only: the opt-out ASN1SCC_UNCHECKED_WRITES writes past a short buffer; with ASN1SCC_STREAMING a
   short buffer is refused at other positions (legacy copies a region's octets one by one; pinned by acn-wire/022) */
#if defined(ASN1SCC_UNCHECKED_WRITES) || defined(ASN1SCC_STREAMING)
#define WIRE_SHORT_BUFFERS 0
#else
#define WIRE_SHORT_BUFFERS 1
#endif

#ifdef WIRE_ACNV2
#define SHORT_POS(w, k) ((w)->shortPos[k])
#else
#define SHORT_POS(w, k) ((w)->shortPosLeg[k])
#endif

#define DEFINE_CHECK(T)                                                                   \
    static void check_##T(const char* name, const T* v, const Row* rows, int nRows)       \
    {                                                                                     \
        static T dec;                                                                     \
        cur_name = name;                                                                  \
        for (int r = 0; r < nRows; r++) {                                                 \
            const Row* w = &rows[r];                                                      \
            const int size = (w->off + T##_REQUIRED_BITS_FOR_ACN_ENCODING + 7) / 8;       \
            const int used = (w->end + 7) / 8;                                            \
            byte* buf = calloc((size_t)size, 1);                                          \
            BitStream s;                                                                  \
            int e = 77;                                                                   \
            cur_off = w->off;                                                             \
            CHECK(buf != NULL);                                                           \
            CHECK(used <= size && used <= (int)sizeof w->bytes);                          \
            BitStream_Init(&s, buf, size);                                                \
            s.currentByte = w->off / 8;                                                   \
            s.currentBit = w->off % 8;                                                    \
            CHECK(T##_ACN_Encode(v, &s, &e, TRUE));                                       \
            CHECK(e == 0);                                                                \
            CHECK(s.currentByte * 8 + s.currentBit == w->end);                            \
            CHECK(memcmp(buf, w->bytes, (size_t)used) == 0);                              \
            CHECK(s.alignOrigin == 0); /* the origin is restored after the contents */ \
            for (int k = used; k < size; k++) {                                           \
                CHECK(buf[k] == 0); /* nothing written after the end position */          \
            }                                                                             \
            BitStream_AttachBuffer(&s, buf, used);                                        \
            s.currentByte = w->off / 8;                                                   \
            s.currentBit = w->off % 8;                                                    \
            memset(&dec, 0, sizeof dec);                                                  \
            e = 77;                                                                       \
            CHECK(T##_ACN_Decode(&dec, &s, &e));                                          \
            CHECK(e == 0);                                                                \
            CHECK(s.alignOrigin == 0); /* the origin is restored after the contents */ \
            CHECK(T##_Equal(v, &dec));                                                    \
            CHECK(s.currentByte * 8 + s.currentBit == w->end);                            \
            free(buf);                                                                    \
            /* buffers of exactly the octets used up to one less than the full size: */   \
            /* the same success (no refusal against the maximum padding / size) */        \
            for (int n = used; n < size; n++) {                                           \
                byte* xb = calloc((size_t)n, 1);                                          \
                int xe = 77;                                                              \
                CHECK(xb != NULL);                                                        \
                BitStream_Init(&s, xb, n);                                                \
                s.currentByte = w->off / 8;                                               \
                s.currentBit = w->off % 8;                                                \
                CHECK(T##_ACN_Encode(v, &s, &xe, TRUE));                                  \
                CHECK(xe == 0);                                                           \
                CHECK(!s.overflow);                                                       \
                CHECK(s.currentByte * 8 + s.currentBit == w->end);                        \
                CHECK(memcmp(xb, w->bytes, (size_t)used) == 0);                           \
                free(xb);                                                                 \
            }                                                                             \
            /* every shorter buffer that holds the start bit */                           \
            CHECK(w->firstShort == (w->off / 8) + 1);                                     \
            CHECK(w->firstShort + w->nShort == used);                                     \
            for (int k = 0; WIRE_SHORT_BUFFERS && k < w->nShort; k++) {                   \
                const int n = w->firstShort + k;                                          \
                byte* sb = calloc((size_t)n, 1);                                          \
                int se = 77;                                                              \
                CHECK(sb != NULL);                                                        \
                BitStream_Init(&s, sb, n);                                                \
                s.currentByte = w->off / 8;                                               \
                s.currentBit = w->off % 8;                                                \
                CHECK(!T##_ACN_Encode(v, &s, &se, TRUE));                                 \
                CHECK(se == ERR_BITSTREAM_OVERFLOW);                                      \
                CHECK(s.alignOrigin == 0); /* the origin is restored after the contents */ \
                CHECK(s.overflow);                                                        \
                CHECK(s.currentByte * 8 + s.currentBit == SHORT_POS(w, k));               \
                CHECK(SHORT_POS(w, k) <= n * 8);                                          \
                free(sb);                                                                 \
            }                                                                             \
        }                                                                                 \
    }

DEFINE_CHECK(TA)
DEFINE_CHECK(TA2)
DEFINE_CHECK(TW)
DEFINE_CHECK(TD)
DEFINE_CHECK(TBE)
DEFINE_CHECK(TBX)
DEFINE_CHECK(TN)
DEFINE_CHECK(TZ)
DEFINE_CHECK(DA)
DEFINE_CHECK(DA2)
DEFINE_CHECK(TF)
DEFINE_CHECK(T0)
DEFINE_CHECK(TS)
#ifdef WIRE_ACNV2
DEFINE_CHECK(TCH)
DEFINE_CHECK(TCHP)
DEFINE_CHECK(TCHA)
DEFINE_CHECK(TCHW)
DEFINE_CHECK(TCHB)
DEFINE_CHECK(TP)
DEFINE_CHECK(TPB)
DEFINE_CHECK(TSP)
DEFINE_CHECK(TQ)
#endif

/* start bit, end bit, bytes, short buffers (first, count, positions --acn-v2, positions legacy) */
static const Row rows_ta[] = {
    {0, 22, {0xB6, 0x0C, 0x08}, 1, 2, {7, 15}, {4, 4}},
    {3, 25, {0x16, 0xC1, 0x81, 0x00}, 1, 3, {8, 15, 23}, {7, 7, 23}},
    {5, 27, {0x05, 0xB0, 0x60, 0x40}, 1, 3, {8, 12, 20}, {8, 9, 9}},
    {11, 33, {0x00, 0x16, 0xC1, 0x81, 0x00}, 2, 3, {16, 23, 31}, {15, 15, 31}},
    {13, 35, {0x00, 0x05, 0xB0, 0x60, 0x40}, 2, 3, {16, 20, 28}, {16, 17, 17}},
    {19, 41, {0x00, 0x00, 0x16, 0xC1, 0x81, 0x00}, 3, 3, {24, 31, 39}, {23, 23, 39}},
    {29, 51, {0x00, 0x00, 0x00, 0x05, 0xB0, 0x60, 0x40}, 4, 3, {32, 36, 44}, {32, 33, 33}},
};
static const Row rows_ta2[] = {
    {0, 29, {0xA0, 0x4C, 0x18, 0x10}, 1, 3, {3, 14, 22}, {3, 11, 11}},
    {3, 32, {0x14, 0x09, 0x83, 0x02}, 1, 3, {6, 15, 22}, {6, 14, 14}},
    {5, 34, {0x05, 0x02, 0x60, 0xC0, 0x80}, 1, 4, {8, 16, 24, 32}, {8, 16, 16, 32}},
    {11, 40, {0x00, 0x14, 0x09, 0x83, 0x02}, 2, 3, {14, 23, 30}, {14, 22, 22}},
    {13, 42, {0x00, 0x05, 0x02, 0x60, 0xC0, 0x80}, 2, 4, {16, 24, 32, 40}, {16, 24, 24, 40}},
    {19, 48, {0x00, 0x00, 0x14, 0x09, 0x83, 0x02}, 3, 3, {22, 31, 38}, {22, 30, 30}},
    {29, 58, {0x00, 0x00, 0x00, 0x05, 0x02, 0x60, 0xC0, 0x80}, 4, 4, {32, 40, 48, 56}, {32, 40, 40, 56}},
};
static const Row rows_tw[] = {
    {0, 56, {0xFF, 0x00, 0x03, 0xFF, 0x00, 0xFF, 0xFF}, 1, 6, {0, 16, 24, 32, 40, 48}, {0, 16, 24, 24, 24, 48}},
    {3, 59, {0x1F, 0xE0, 0x00, 0x7F, 0xE0, 0x1F, 0xFF, 0xE0}, 1, 7, {3, 3, 19, 27, 35, 43, 51}, {3, 3, 19, 27, 27, 27, 51}},
    {5, 61, {0x07, 0xF8, 0x00, 0x1F, 0xF8, 0x07, 0xFF, 0xF8}, 1, 7, {5, 5, 21, 29, 37, 45, 53}, {5, 5, 21, 29, 29, 29, 53}},
    {11, 67, {0x00, 0x1F, 0xE0, 0x00, 0x7F, 0xE0, 0x1F, 0xFF, 0xE0}, 2, 7, {11, 11, 27, 35, 43, 51, 59}, {11, 11, 27, 35, 35, 35, 59}},
    {13, 69, {0x00, 0x07, 0xF8, 0x00, 0x1F, 0xF8, 0x07, 0xFF, 0xF8}, 2, 7, {13, 13, 29, 37, 45, 53, 61}, {13, 13, 29, 37, 37, 37, 61}},
    {19, 75, {0x00, 0x00, 0x1F, 0xE0, 0x00, 0x7F, 0xE0, 0x1F, 0xFF, 0xE0}, 3, 7, {19, 19, 35, 43, 51, 59, 67}, {19, 19, 35, 43, 43, 43, 67}},
    {29, 85, {0x00, 0x00, 0x00, 0x07, 0xF8, 0x00, 0x1F, 0xF8, 0x07, 0xFF, 0xF8}, 4, 7, {29, 29, 45, 53, 61, 69, 77}, {29, 29, 45, 53, 53, 53, 77}},
};
static const Row rows_td[] = {
    {0, 79, {0x05, 0xE3, 0x0A, 0x70, 0x2D, 0x00, 0x00, 0x00, 0x06, 0x02}, 1, 9, {5, 13, 21, 29, 40, 40, 40, 40, 72}, {5, 13, 21, 29, 37, 37, 37, 37, 37}},
    {3, 82, {0x00, 0xBC, 0x61, 0x4E, 0x05, 0xA0, 0x00, 0x00, 0x00, 0xC0, 0x40}, 1, 10, {8, 16, 24, 32, 40, 43, 43, 43, 72, 80}, {8, 16, 24, 32, 40, 40, 40, 40, 40, 80}},
    {5, 84, {0x00, 0x2F, 0x18, 0x53, 0x81, 0x68, 0x00, 0x00, 0x00, 0x30, 0x10}, 1, 10, {5, 10, 18, 26, 34, 45, 45, 45, 45, 77}, {5, 10, 18, 26, 34, 42, 42, 42, 42, 42}},
    {11, 90, {0x00, 0x00, 0xBC, 0x61, 0x4E, 0x05, 0xA0, 0x00, 0x00, 0x00, 0xC0, 0x40}, 2, 10, {16, 24, 32, 40, 48, 51, 51, 51, 80, 88}, {16, 24, 32, 40, 48, 48, 48, 48, 48, 88}},
    {13, 92, {0x00, 0x00, 0x2F, 0x18, 0x53, 0x81, 0x68, 0x00, 0x00, 0x00, 0x30, 0x10}, 2, 10, {13, 18, 26, 34, 42, 53, 53, 53, 53, 85}, {13, 18, 26, 34, 42, 50, 50, 50, 50, 50}},
    {19, 98, {0x00, 0x00, 0x00, 0xBC, 0x61, 0x4E, 0x05, 0xA0, 0x00, 0x00, 0x00, 0xC0, 0x40}, 3, 10, {24, 32, 40, 48, 56, 59, 59, 59, 88, 96}, {24, 32, 40, 48, 56, 56, 56, 56, 56, 96}},
    {29, 108, {0x00, 0x00, 0x00, 0x00, 0x2F, 0x18, 0x53, 0x81, 0x68, 0x00, 0x00, 0x00, 0x30, 0x10}, 4, 10, {29, 34, 42, 50, 58, 69, 69, 69, 69, 101}, {29, 34, 42, 50, 58, 66, 66, 66, 66, 66}},
};
static const Row rows_tbe[] = {
    {0, 28, {0xBA, 0xC0, 0x01, 0xA0}, 1, 3, {8, 10, 23}, {7, 7, 23}},
    {3, 31, {0x17, 0x58, 0x00, 0x34}, 1, 3, {6, 13, 13}, {6, 10, 10}},
    {5, 33, {0x05, 0xD6, 0x00, 0x0D, 0x00}, 1, 4, {8, 15, 15, 31}, {8, 12, 12, 31}},
    {11, 39, {0x00, 0x17, 0x58, 0x00, 0x34}, 2, 3, {14, 21, 21}, {14, 18, 18}},
    {13, 41, {0x00, 0x05, 0xD6, 0x00, 0x0D, 0x00}, 2, 4, {16, 23, 23, 39}, {16, 20, 20, 39}},
    {19, 47, {0x00, 0x00, 0x17, 0x58, 0x00, 0x34}, 3, 3, {22, 29, 29}, {22, 26, 26}},
    {29, 57, {0x00, 0x00, 0x00, 0x05, 0xD6, 0x00, 0x0D, 0x00}, 4, 4, {32, 39, 39, 55}, {32, 36, 36, 55}},
};
static const Row rows_tbx[] = {
    {0, 32, {0xA2, 0x6C, 0x00, 0x1A}, 1, 3, {3, 14, 14}, {3, 11, 11}},
    {3, 35, {0x14, 0x4D, 0x80, 0x03, 0x40}, 1, 4, {6, 15, 17, 30}, {6, 14, 14, 30}},
    {5, 37, {0x05, 0x13, 0x60, 0x00, 0xD0}, 1, 4, {8, 16, 19, 32}, {8, 16, 16, 32}},
    {11, 43, {0x00, 0x14, 0x4D, 0x80, 0x03, 0x40}, 2, 4, {14, 23, 25, 38}, {14, 22, 22, 38}},
    {13, 45, {0x00, 0x05, 0x13, 0x60, 0x00, 0xD0}, 2, 4, {16, 24, 27, 40}, {16, 24, 24, 40}},
    {19, 51, {0x00, 0x00, 0x14, 0x4D, 0x80, 0x03, 0x40}, 3, 4, {22, 31, 33, 46}, {22, 30, 30, 46}},
    {29, 61, {0x00, 0x00, 0x00, 0x05, 0x13, 0x60, 0x00, 0xD0}, 4, 4, {32, 40, 43, 56}, {32, 40, 40, 56}},
};
static const Row rows_tn[] = {
    {0, 47, {0xBE, 0xB0, 0x50, 0x00, 0x04, 0x04}, 1, 5, {8, 12, 20, 25, 38}, {5, 5, 5, 5, 5}},
    {3, 50, {0x17, 0xD6, 0x0A, 0x00, 0x00, 0x80, 0x80}, 1, 6, {8, 15, 23, 28, 40, 48}, {8, 8, 8, 8, 8, 48}},
    {5, 52, {0x05, 0xF5, 0x82, 0x80, 0x00, 0x20, 0x20}, 1, 6, {8, 15, 22, 30, 30, 43}, {8, 10, 10, 10, 10, 10}},
    {11, 58, {0x00, 0x17, 0xD6, 0x0A, 0x00, 0x00, 0x80, 0x80}, 2, 6, {16, 23, 31, 36, 48, 56}, {16, 16, 16, 16, 16, 56}},
    {13, 60, {0x00, 0x05, 0xF5, 0x82, 0x80, 0x00, 0x20, 0x20}, 2, 6, {16, 23, 30, 38, 38, 51}, {16, 18, 18, 18, 18, 18}},
    {19, 66, {0x00, 0x00, 0x17, 0xD6, 0x0A, 0x00, 0x00, 0x80, 0x80}, 3, 6, {24, 31, 39, 44, 56, 64}, {24, 24, 24, 24, 24, 64}},
    {29, 76, {0x00, 0x00, 0x00, 0x05, 0xF5, 0x82, 0x80, 0x00, 0x20, 0x20}, 4, 6, {32, 39, 46, 54, 54, 67}, {32, 34, 34, 34, 34, 34}},
};
static const Row rows_tz[] = {
    {0, 26, {0xB6, 0x0C, 0x00, 0x80}, 1, 3, {7, 15, 24}, {4, 4, 24}},
    {3, 26, {0x16, 0xC1, 0x80, 0x80}, 1, 3, {8, 15, 24}, {7, 7, 24}},
    {5, 34, {0x05, 0xB0, 0x60, 0x00, 0x80}, 1, 4, {8, 12, 20, 32}, {8, 9, 9, 32}},
    {11, 34, {0x00, 0x16, 0xC1, 0x80, 0x80}, 2, 3, {16, 23, 32}, {15, 15, 32}},
    {13, 42, {0x00, 0x05, 0xB0, 0x60, 0x00, 0x80}, 2, 4, {16, 20, 28, 40}, {16, 17, 17, 40}},
    {19, 42, {0x00, 0x00, 0x16, 0xC1, 0x80, 0x80}, 3, 3, {24, 31, 40}, {23, 23, 40}},
    {29, 58, {0x00, 0x00, 0x00, 0x05, 0xB0, 0x60, 0x00, 0x80}, 4, 4, {32, 36, 44, 56}, {32, 33, 33, 56}},
};
static const Row rows_da[] = {
    {0, 31, {0xB6, 0x03, 0x3D, 0x04}, 1, 3, {8, 16, 23}, {5, 5, 5}},
    {3, 34, {0x16, 0xC0, 0x67, 0xA0, 0x80}, 1, 4, {8, 16, 22, 32}, {8, 8, 8, 32}},
    {5, 36, {0x05, 0xB0, 0x19, 0xE8, 0x20}, 1, 4, {8, 13, 24, 30}, {8, 10, 10, 10}},
    {11, 42, {0x00, 0x16, 0xC0, 0x67, 0xA0, 0x80}, 2, 4, {16, 24, 30, 40}, {16, 16, 16, 40}},
    {13, 44, {0x00, 0x05, 0xB0, 0x19, 0xE8, 0x20}, 2, 4, {16, 21, 32, 38}, {16, 18, 18, 18}},
    {19, 50, {0x00, 0x00, 0x16, 0xC0, 0x67, 0xA0, 0x80}, 3, 4, {24, 32, 38, 48}, {24, 24, 24, 48}},
    {29, 60, {0x00, 0x00, 0x00, 0x05, 0xB0, 0x19, 0xE8, 0x20}, 4, 4, {32, 37, 48, 54}, {32, 34, 34, 34}},
};
static const Row rows_da2[] = {
    {0, 37, {0xA0, 0x78, 0x0C, 0xF4, 0x10}, 1, 4, {3, 14, 24, 31}, {3, 11, 11, 11}},
    {3, 40, {0x14, 0x0F, 0x01, 0x9E, 0x82}, 1, 4, {6, 14, 22, 32}, {6, 14, 14, 14}},
    {5, 42, {0x05, 0x03, 0xC0, 0x67, 0xA0, 0x80}, 1, 5, {8, 16, 24, 30, 40}, {8, 16, 16, 16, 40}},
    {11, 48, {0x00, 0x14, 0x0F, 0x01, 0x9E, 0x82}, 2, 4, {14, 22, 30, 40}, {14, 22, 22, 22}},
    {13, 50, {0x00, 0x05, 0x03, 0xC0, 0x67, 0xA0, 0x80}, 2, 5, {16, 24, 32, 38, 48}, {16, 24, 24, 24, 48}},
    {19, 56, {0x00, 0x00, 0x14, 0x0F, 0x01, 0x9E, 0x82}, 3, 4, {22, 30, 38, 48}, {22, 30, 30, 30}},
    {29, 66, {0x00, 0x00, 0x00, 0x05, 0x03, 0xC0, 0x67, 0xA0, 0x80}, 4, 5, {32, 40, 48, 54, 64}, {32, 40, 40, 40, 64}},
};
static const Row rows_tf[] = {
    {0, 13, {0xB0, 0x10}, 1, 1, {4}, {3}},
    {3, 16, {0x16, 0x02}, 1, 1, {7}, {6}},
    {5, 18, {0x05, 0x80, 0x80}, 1, 2, {8, 16}, {8, 16}},
    {11, 24, {0x00, 0x16, 0x02}, 2, 1, {15}, {14}},
    {13, 26, {0x00, 0x05, 0x80, 0x80}, 2, 2, {16, 24}, {16, 24}},
    {19, 32, {0x00, 0x00, 0x16, 0x02}, 3, 1, {23}, {22}},
    {29, 42, {0x00, 0x00, 0x00, 0x05, 0x80, 0x80}, 4, 2, {32, 40}, {32, 40}},
};
static const Row rows_t0[] = {
    {0, 13, {0xAF, 0x10}, 1, 1, {6}, {3}},
    {3, 16, {0x15, 0xE2}, 1, 1, {7}, {6}},
    {5, 18, {0x05, 0x78, 0x80}, 1, 2, {8, 16}, {8, 16}},
    {11, 24, {0x00, 0x15, 0xE2}, 2, 1, {15}, {14}},
    {13, 26, {0x00, 0x05, 0x78, 0x80}, 2, 2, {16, 24}, {16, 24}},
    {19, 32, {0x00, 0x00, 0x15, 0xE2}, 3, 1, {23}, {22}},
    {29, 42, {0x00, 0x00, 0x00, 0x05, 0x78, 0x80}, 4, 2, {32, 40}, {32, 40}},
};
static const Row rows_ts[] = {
    {0, 93, {0xAC, 0x60, 0x00, 0x00, 0x00, 0xC0, 0x84, 0x00, 0x00, 0x00, 0x08, 0x10}, 1, 11, {8, 11, 11, 11, 40, 48, 54, 54, 54, 54, 86}, {8, 8, 8, 8, 8, 48, 51, 51, 51, 51, 51}},
    {3, 96, {0x15, 0x8C, 0x00, 0x00, 0x00, 0x18, 0x10, 0x80, 0x00, 0x00, 0x01, 0x02}, 1, 11, {8, 14, 14, 14, 14, 46, 56, 57, 57, 57, 87}, {8, 11, 11, 11, 11, 11, 54, 54, 54, 54, 54}},
    {5, 98, {0x05, 0x63, 0x00, 0x00, 0x00, 0x06, 0x04, 0x20, 0x00, 0x00, 0x00, 0x40, 0x80}, 1, 12, {8, 16, 16, 16, 16, 48, 56, 59, 59, 59, 88, 96}, {8, 13, 13, 13, 13, 13, 56, 56, 56, 56, 56, 96}},
    {11, 104, {0x00, 0x15, 0x8C, 0x00, 0x00, 0x00, 0x18, 0x10, 0x80, 0x00, 0x00, 0x01, 0x02}, 2, 11, {16, 22, 22, 22, 22, 54, 64, 65, 65, 65, 95}, {16, 19, 19, 19, 19, 19, 62, 62, 62, 62, 62}},
    {13, 106, {0x00, 0x05, 0x63, 0x00, 0x00, 0x00, 0x06, 0x04, 0x20, 0x00, 0x00, 0x00, 0x40, 0x80}, 2, 12, {16, 24, 24, 24, 24, 56, 64, 67, 67, 67, 96, 104}, {16, 21, 21, 21, 21, 21, 64, 64, 64, 64, 64, 104}},
    {19, 112, {0x00, 0x00, 0x15, 0x8C, 0x00, 0x00, 0x00, 0x18, 0x10, 0x80, 0x00, 0x00, 0x01, 0x02}, 3, 11, {24, 30, 30, 30, 30, 62, 72, 73, 73, 73, 103}, {24, 27, 27, 27, 27, 27, 70, 70, 70, 70, 70}},
    {29, 122, {0x00, 0x00, 0x00, 0x05, 0x63, 0x00, 0x00, 0x00, 0x06, 0x04, 0x20, 0x00, 0x00, 0x00, 0x40, 0x80}, 4, 12, {32, 40, 40, 40, 40, 72, 80, 83, 83, 83, 112, 120}, {32, 37, 37, 37, 37, 37, 80, 80, 80, 80, 80, 120}},
};
#ifdef WIRE_ACNV2
static const Row rows_tch[] = {
    {0, 42, {0xA8, 0x1A, 0x80, 0x01, 0x80, 0xC0}, 1, 5, {5, 14, 17, 31, 40}, {5, 14, 17, 31, 40}},
    {3, 42, {0x15, 0x03, 0x50, 0x00, 0x30, 0xC0}, 1, 5, {8, 16, 20, 20, 40}, {8, 16, 20, 20, 40}},
    {5, 50, {0x05, 0x40, 0xD4, 0x00, 0x0C, 0x00, 0xC0}, 1, 6, {5, 10, 22, 22, 38, 48}, {5, 10, 22, 22, 38, 48}},
    {11, 50, {0x00, 0x15, 0x03, 0x50, 0x00, 0x30, 0xC0}, 2, 5, {16, 24, 28, 28, 48}, {16, 24, 28, 28, 48}},
    {13, 58, {0x00, 0x05, 0x40, 0xD4, 0x00, 0x0C, 0x00, 0xC0}, 2, 6, {13, 18, 30, 30, 46, 56}, {13, 18, 30, 30, 46, 56}},
    {19, 58, {0x00, 0x00, 0x15, 0x03, 0x50, 0x00, 0x30, 0xC0}, 3, 5, {24, 32, 36, 36, 56}, {24, 32, 36, 36, 56}},
    {29, 74, {0x00, 0x00, 0x00, 0x05, 0x40, 0xD4, 0x00, 0x0C, 0x00, 0xC0}, 4, 6, {29, 34, 46, 46, 62, 72}, {29, 34, 46, 46, 62, 72}},
};
static const Row rows_tchb[] = {
    {0, 34, {0x30, 0x16, 0x02, 0x40, 0x40}, 1, 4, {5, 16, 22, 32}, {5, 16, 22, 32}},
    {3, 34, {0x06, 0x02, 0xC0, 0x48, 0x40}, 1, 4, {8, 16, 19, 32}, {8, 16, 19, 32}},
    {5, 42, {0x01, 0x80, 0xB0, 0x12, 0x00, 0x40}, 1, 5, {7, 10, 21, 31, 40}, {7, 10, 21, 31, 40}},
    {11, 42, {0x00, 0x06, 0x02, 0xC0, 0x48, 0x40}, 2, 4, {16, 24, 27, 40}, {16, 24, 27, 40}},
    {13, 50, {0x00, 0x01, 0x80, 0xB0, 0x12, 0x00, 0x40}, 2, 5, {15, 18, 29, 39, 48}, {15, 18, 29, 39, 48}},
    {19, 50, {0x00, 0x00, 0x06, 0x02, 0xC0, 0x48, 0x40}, 3, 4, {24, 32, 35, 48}, {24, 32, 35, 48}},
    {29, 66, {0x00, 0x00, 0x00, 0x01, 0x80, 0xB0, 0x12, 0x00, 0x40}, 4, 5, {31, 34, 45, 55, 64}, {31, 34, 45, 55, 64}},
};
static const Row rows_tchp[] = {
    {0, 42, {0xAA, 0x07, 0x40, 0x00, 0xC0, 0xC0}, 1, 5, {7, 15, 18, 32, 40}, {7, 15, 18, 32, 40}},
    {3, 50, {0x15, 0x40, 0xE8, 0x00, 0x18, 0x00, 0xC0}, 1, 6, {8, 10, 21, 21, 37, 48}, {8, 10, 21, 21, 37, 48}},
    {5, 50, {0x05, 0x50, 0x3A, 0x00, 0x06, 0x00, 0xC0}, 1, 6, {5, 12, 23, 23, 39, 48}, {5, 12, 23, 23, 39, 48}},
    {11, 58, {0x00, 0x15, 0x40, 0xE8, 0x00, 0x18, 0x00, 0xC0}, 2, 6, {16, 18, 29, 29, 45, 56}, {16, 18, 29, 29, 45, 56}},
    {13, 58, {0x00, 0x05, 0x50, 0x3A, 0x00, 0x06, 0x00, 0xC0}, 2, 6, {13, 20, 31, 31, 47, 56}, {13, 20, 31, 31, 47, 56}},
    {19, 66, {0x00, 0x00, 0x15, 0x40, 0xE8, 0x00, 0x18, 0x00, 0xC0}, 3, 6, {24, 26, 37, 37, 53, 64}, {24, 26, 37, 37, 53, 64}},
    {29, 74, {0x00, 0x00, 0x00, 0x05, 0x50, 0x3A, 0x00, 0x06, 0x00, 0xC0}, 4, 6, {29, 36, 47, 47, 63, 72}, {29, 36, 47, 47, 63, 72}},
};
static const Row rows_tcha[] = {
    {0, 42, {0xA8, 0x18, 0xA0, 0x00, 0x60, 0xC0}, 1, 5, {5, 16, 19, 32, 40}, {5, 16, 19, 32, 40}},
    {3, 50, {0x15, 0x04, 0x00, 0xA0, 0x00, 0x60, 0xC0}, 1, 6, {8, 16, 24, 27, 40, 48}, {8, 16, 24, 27, 40, 48}},
    {5, 58, {0x05, 0x41, 0x00, 0xA0, 0x00, 0x60, 0x00, 0xC0}, 1, 7, {5, 10, 24, 27, 40, 43, 56}, {5, 10, 24, 27, 40, 43, 56}},
    {11, 58, {0x00, 0x15, 0x04, 0x00, 0xA0, 0x00, 0x60, 0xC0}, 2, 6, {16, 24, 32, 35, 48, 56}, {16, 24, 32, 35, 48, 56}},
    {13, 66, {0x00, 0x05, 0x41, 0x00, 0xA0, 0x00, 0x60, 0x00, 0xC0}, 2, 7, {13, 18, 32, 35, 48, 51, 64}, {13, 18, 32, 35, 48, 51, 64}},
    {19, 66, {0x00, 0x00, 0x15, 0x04, 0x00, 0xA0, 0x00, 0x60, 0xC0}, 3, 6, {24, 32, 40, 43, 56, 64}, {24, 32, 40, 43, 56, 64}},
    {29, 82, {0x00, 0x00, 0x00, 0x05, 0x41, 0x00, 0xA0, 0x00, 0x60, 0x00, 0xC0}, 4, 7, {29, 34, 48, 51, 64, 67, 80}, {29, 34, 48, 51, 64, 67, 80}},
};
static const Row rows_tchab[] = {
    {0, 34, {0x30, 0x16, 0x02, 0x40, 0x40}, 1, 4, {5, 16, 22, 32}, {5, 16, 22, 32}},
    {3, 34, {0x06, 0x02, 0xC0, 0x48, 0x40}, 1, 4, {8, 16, 19, 32}, {8, 16, 19, 32}},
    {5, 42, {0x01, 0x80, 0xB0, 0x12, 0x00, 0x40}, 1, 5, {7, 10, 21, 31, 40}, {7, 10, 21, 31, 40}},
    {11, 42, {0x00, 0x06, 0x02, 0xC0, 0x48, 0x40}, 2, 4, {16, 24, 27, 40}, {16, 24, 27, 40}},
    {13, 50, {0x00, 0x01, 0x80, 0xB0, 0x12, 0x00, 0x40}, 2, 5, {15, 18, 29, 39, 48}, {15, 18, 29, 39, 48}},
    {19, 50, {0x00, 0x00, 0x06, 0x02, 0xC0, 0x48, 0x40}, 3, 4, {24, 32, 35, 48}, {24, 32, 35, 48}},
    {29, 66, {0x00, 0x00, 0x00, 0x01, 0x80, 0xB0, 0x12, 0x00, 0x40}, 4, 5, {31, 34, 45, 55, 64}, {31, 34, 45, 55, 64}},
};
static const Row rows_tchw[] = {
    {0, 42, {0xA8, 0x18, 0x50, 0x00, 0x30, 0xC0}, 1, 5, {5, 16, 20, 20, 40}, {5, 16, 20, 20, 40}},
    {3, 42, {0x15, 0x03, 0x50, 0x00, 0x30, 0xC0}, 1, 5, {8, 16, 20, 20, 40}, {8, 16, 20, 20, 40}},
    {5, 66, {0x05, 0x41, 0x40, 0x00, 0x50, 0x00, 0x30, 0x00, 0xC0}, 1, 8, {5, 10, 18, 32, 36, 36, 52, 64}, {5, 10, 18, 32, 36, 36, 52, 64}},
    {11, 58, {0x00, 0x15, 0x04, 0x00, 0x50, 0x00, 0x30, 0xC0}, 2, 6, {16, 24, 32, 36, 36, 56}, {16, 24, 32, 36, 36, 56}},
    {13, 66, {0x00, 0x05, 0x41, 0x00, 0x50, 0x00, 0x30, 0x00, 0xC0}, 2, 7, {13, 18, 32, 36, 36, 52, 64}, {13, 18, 32, 36, 36, 52, 64}},
    {19, 58, {0x00, 0x00, 0x15, 0x03, 0x50, 0x00, 0x30, 0xC0}, 3, 5, {24, 32, 36, 36, 56}, {24, 32, 36, 36, 56}},
    {29, 82, {0x00, 0x00, 0x00, 0x05, 0x41, 0x00, 0x50, 0x00, 0x30, 0x00, 0xC0}, 4, 7, {29, 34, 48, 52, 52, 68, 80}, {29, 34, 48, 52, 52, 68, 80}},
};
static const Row rows_tchbit[] = {
    {0, 42, {0xA8, 0xA2, 0x80, 0x01, 0x80, 0xC0}, 1, 5, {5, 14, 17, 31, 40}, {5, 14, 17, 31, 40}},
    {3, 42, {0x15, 0x14, 0x50, 0x00, 0x30, 0xC0}, 1, 5, {8, 16, 20, 20, 40}, {8, 16, 20, 20, 40}},
    {5, 42, {0x05, 0x45, 0x14, 0x00, 0x0C, 0xC0}, 1, 5, {5, 10, 22, 22, 40}, {5, 10, 22, 22, 40}},
    {11, 50, {0x00, 0x15, 0x14, 0x50, 0x00, 0x30, 0xC0}, 2, 5, {16, 24, 28, 28, 48}, {16, 24, 28, 28, 48}},
    {13, 50, {0x00, 0x05, 0x45, 0x14, 0x00, 0x0C, 0xC0}, 2, 5, {13, 18, 30, 30, 48}, {13, 18, 30, 30, 48}},
    {19, 58, {0x00, 0x00, 0x15, 0x14, 0x50, 0x00, 0x30, 0xC0}, 3, 5, {24, 32, 36, 36, 56}, {24, 32, 36, 36, 56}},
    {29, 66, {0x00, 0x00, 0x00, 0x05, 0x45, 0x14, 0x00, 0x0C, 0xC0}, 4, 5, {29, 34, 46, 46, 64}, {29, 34, 46, 46, 64}},
};
static const Row rows_tp[] = {
    {0, 42, {0xAC, 0x07, 0x40, 0x00, 0x50, 0xC0}, 1, 5, {7, 15, 18, 31, 40}, {7, 15, 18, 31, 40}},
    {3, 50, {0x15, 0x80, 0xE8, 0x00, 0x0A, 0x00, 0xC0}, 1, 6, {8, 10, 21, 21, 40, 48}, {8, 10, 21, 21, 40, 48}},
    {5, 50, {0x05, 0x60, 0x3A, 0x00, 0x02, 0x80, 0xC0}, 1, 6, {5, 12, 23, 23, 40, 48}, {5, 12, 23, 23, 40, 48}},
    {11, 58, {0x00, 0x15, 0x80, 0xE8, 0x00, 0x0A, 0x00, 0xC0}, 2, 6, {16, 18, 29, 29, 48, 56}, {16, 18, 29, 29, 48, 56}},
    {13, 58, {0x00, 0x05, 0x60, 0x3A, 0x00, 0x02, 0x80, 0xC0}, 2, 6, {13, 20, 31, 31, 48, 56}, {13, 20, 31, 31, 48, 56}},
    {19, 66, {0x00, 0x00, 0x15, 0x80, 0xE8, 0x00, 0x0A, 0x00, 0xC0}, 3, 6, {24, 26, 37, 37, 56, 64}, {24, 26, 37, 37, 56, 64}},
    {29, 74, {0x00, 0x00, 0x00, 0x05, 0x60, 0x3A, 0x00, 0x02, 0x80, 0xC0}, 4, 6, {29, 36, 47, 47, 64, 72}, {29, 36, 47, 47, 64, 72}},
};
static const Row rows_tpb[] = {
    {0, 42, {0xAC, 0x2D, 0x40, 0x00, 0x50, 0xC0}, 1, 5, {7, 15, 18, 31, 40}, {7, 15, 18, 31, 40}},
    {3, 42, {0x15, 0x85, 0xA8, 0x00, 0x0A, 0xC0}, 1, 5, {8, 10, 21, 21, 40}, {8, 10, 21, 21, 40}},
    {5, 50, {0x05, 0x61, 0x6A, 0x00, 0x02, 0x80, 0xC0}, 1, 6, {5, 12, 23, 23, 40, 48}, {5, 12, 23, 23, 40, 48}},
    {11, 50, {0x00, 0x15, 0x85, 0xA8, 0x00, 0x0A, 0xC0}, 2, 5, {16, 18, 29, 29, 48}, {16, 18, 29, 29, 48}},
    {13, 58, {0x00, 0x05, 0x61, 0x6A, 0x00, 0x02, 0x80, 0xC0}, 2, 6, {13, 20, 31, 31, 48, 56}, {13, 20, 31, 31, 48, 56}},
    {19, 58, {0x00, 0x00, 0x15, 0x85, 0xA8, 0x00, 0x0A, 0xC0}, 3, 5, {24, 26, 37, 37, 56}, {24, 26, 37, 37, 56}},
    {29, 74, {0x00, 0x00, 0x00, 0x05, 0x61, 0x6A, 0x00, 0x02, 0x80, 0xC0}, 4, 6, {29, 36, 47, 47, 64, 72}, {29, 36, 47, 47, 64, 72}},
};
static const Row rows_tsp[] = {
    {0, 31, {0xB6, 0x00, 0x03, 0x04}, 1, 3, {8, 8, 24}, {8, 8, 24}},
    {3, 34, {0x16, 0xC0, 0x00, 0x60, 0x80}, 1, 4, {8, 11, 24, 32}, {8, 11, 24, 32}},
    {5, 36, {0x05, 0xB0, 0x00, 0x18, 0x20}, 1, 4, {8, 13, 13, 29}, {8, 13, 13, 29}},
    {11, 42, {0x00, 0x16, 0xC0, 0x00, 0x60, 0x80}, 2, 4, {16, 19, 32, 40}, {16, 19, 32, 40}},
    {13, 44, {0x00, 0x05, 0xB0, 0x00, 0x18, 0x20}, 2, 4, {16, 21, 21, 37}, {16, 21, 21, 37}},
    {19, 50, {0x00, 0x00, 0x16, 0xC0, 0x00, 0x60, 0x80}, 3, 4, {24, 27, 40, 48}, {24, 27, 40, 48}},
    {29, 60, {0x00, 0x00, 0x00, 0x05, 0xB0, 0x00, 0x18, 0x20}, 4, 4, {32, 37, 37, 53}, {32, 37, 37, 53}},
};
static const Row rows_tq[] = {
    {0, 42, {0xAA, 0x07, 0x72, 0x00, 0xC0, 0x40}, 1, 5, {7, 15, 23, 32, 40}, {7, 15, 23, 32, 40}},
    {3, 50, {0x15, 0x40, 0xEE, 0x40, 0x18, 0x00, 0x40}, 1, 6, {8, 10, 24, 26, 37, 48}, {8, 10, 24, 26, 37, 48}},
    {5, 50, {0x05, 0x50, 0x3B, 0x90, 0x06, 0x00, 0x40}, 1, 6, {5, 12, 24, 28, 39, 48}, {5, 12, 24, 28, 39, 48}},
    {11, 58, {0x00, 0x15, 0x40, 0xEE, 0x40, 0x18, 0x00, 0x40}, 2, 6, {16, 18, 32, 34, 45, 56}, {16, 18, 32, 34, 45, 56}},
    {13, 58, {0x00, 0x05, 0x50, 0x3B, 0x90, 0x06, 0x00, 0x40}, 2, 6, {13, 20, 32, 36, 47, 56}, {13, 20, 32, 36, 47, 56}},
    {19, 66, {0x00, 0x00, 0x15, 0x40, 0xEE, 0x40, 0x18, 0x00, 0x40}, 3, 6, {24, 26, 40, 42, 53, 64}, {24, 26, 40, 42, 53, 64}},
    {29, 74, {0x00, 0x00, 0x00, 0x05, 0x50, 0x3B, 0x90, 0x06, 0x00, 0x40}, 4, 6, {29, 36, 48, 52, 63, 72}, {29, 36, 48, 52, 63, 72}},
};
#endif

static void set_ta(TA* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->payload.c = 3; v->payload.x = 6; v->z = 2;
}
static void set_ta2(TA2* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->payload.c = 3; v->payload.x = 6; v->z = 2;
}
static void set_tw(TW* v)
{
    memset(v, 0, sizeof *v);
    v->h.arr[0] = 0xFF; v->h.arr[1] = 0x00; v->payload.c = 0xFF; v->payload.x = 0xFF; v->z = 0xFF;
}
static void set_td(TD* v)
{
    memset(v, 0, sizeof *v);
    v->b = 12345678; v->payload.c = 5; v->payload.x = 6; v->z = 1;
}
static void set_tbe(TBE* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->payload.c = 3; v->payload.x = 6; v->z = 2;
}
static void set_tbx(TBX* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->payload.c = 3; v->payload.x = 6; v->z = 2;
}
static void set_tn(TN* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->payload.d = 6; v->payload.inner.c = 3; v->payload.inner.x = 5; v->payload.e = 1; v->z = 2;
}
static void set_tz(TZ* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->payload.c = 3; v->payload.x = 6; v->z = 2;
}
static void set_da(DA* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->payload.c = 6; v->payload.w.l.nCount = 3; v->payload.w.l.arr[0] = 1; v->payload.w.l.arr[1] = 7; v->payload.w.l.arr[2] = 2; v->z = 2;
}
static void set_da2(DA2* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->payload.c = 6; v->payload.w.l.nCount = 3; v->payload.w.l.arr[0] = 1; v->payload.w.l.arr[1] = 7; v->payload.w.l.arr[2] = 2; v->z = 2;
}
static void set_tf(TF* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->payload.c = TRUE; v->z = 2;
}
static void set_t0(T0* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->payload.c = 3; v->payload.x = 6; v->z = 2;
}
static void set_ts(TS* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->items.nCount = 2; v->items.arr[0].c = 3; v->items.arr[0].x = 6; v->items.arr[1].c = 1; v->items.arr[1].x = 2; v->z = 2;
}
#ifdef WIRE_ACNV2
static void set_tch(TCH* v)
{
    memset(v, 0, sizeof *v);
    v->b = 21; v->ch.kind = Sel_a_PRESENT; v->ch.u.a.c = 5; v->ch.u.a.x = 3; v->z = 3;
}
static void set_tchb(TCH* v)
{
    memset(v, 0, sizeof *v);
    v->b = 6; v->ch.kind = Sel_b_PRESENT; v->ch.u.b.d = 2; v->ch.u.b.y = 9; v->z = 1;
}
static void set_tchp(TCHP* v)
{
    memset(v, 0, sizeof *v);
    v->b = 21; v->ch.kind = SelP_a_PRESENT; v->ch.u.a.c = 5; v->ch.u.a.x = 3; v->z = 3;
}
static void set_tcha(TCHA* v)
{
    memset(v, 0, sizeof *v);
    v->b = 21; v->ch.kind = SelA_a_PRESENT; v->ch.u.a.c = 5; v->ch.u.a.x = 3; v->z = 3;
}
static void set_tchab(TCHA* v)
{
    memset(v, 0, sizeof *v);
    v->b = 6; v->ch.kind = SelA_b_PRESENT; v->ch.u.b.d = 2; v->ch.u.b.y = 9; v->z = 1;
}
static void set_tchw(TCHW* v)
{
    memset(v, 0, sizeof *v);
    v->b = 21; v->ch.kind = SelW_a_PRESENT; v->ch.u.a.c = 5; v->ch.u.a.x = 3; v->z = 3;
}
static void set_tchbit(TCHB* v)
{
    memset(v, 0, sizeof *v);
    v->b = 21; v->ch.kind = SelB_a_PRESENT; v->ch.u.a.c = 5; v->ch.u.a.x = 3; v->z = 3;
}
static void set_tp(TP* v)
{
    memset(v, 0, sizeof *v);
    v->b = 21; v->payload.c = 5; v->payload.w.nCount = 2; v->payload.w.arr[0] = 1; v->payload.w.arr[1] = 2; v->z = 3;
}
static void set_tpb(TPB* v)
{
    memset(v, 0, sizeof *v);
    v->b = 21; v->payload.c = 5; v->payload.w.nCount = 2; v->payload.w.arr[0] = 1; v->payload.w.arr[1] = 2; v->z = 3;
}
static void set_tsp(TSP* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->payload.c = 6; v->payload.x = 3; v->z = 2;
}
static void set_tq(TQ* v)
{
    memset(v, 0, sizeof *v);
    v->b = 21; v->payload.c = 5; v->payload.w1.exist.x = 1; v->payload.w1.x = 2; v->payload.exist.o = 1; v->payload.o = 1; v->payload.w.nCount = 1; v->payload.w.arr[0] = 3; v->z = 1;
}
#endif

#define CHECK_VALUE(T, name)                                                              \
    do {                                                                                  \
        static T v_;                                                                      \
        set_##name(&v_);                                                                  \
        check_##T(#name, &v_, rows_##name, (int)(sizeof rows_##name / sizeof rows_##name[0])); \
    } while (0)

#if defined(ASN1SCC_STREAMING)
/* no push / fetch callback is attached (every stream here holds the whole encoding): the runtime must not call them */
void pushData(BitStream* pBitStrm, void* param)
{
    (void)pBitStrm;
    (void)param;
    abort();
}
void fetchData(BitStream* pBitStrm, void* param)
{
    (void)pBitStrm;
    (void)param;
    abort();
}
#endif

static int bitAt(const byte* b, long i)
{
    return (b[i / 8] >> (7 - i % 8)) & 1;
}

/* A region whose length says one octet less than its contents take (TA: the 1-bit embedded length 2 -> 1 octet; TA2:
   the external size 2 -> 1): the view of the region ends with the padding before x, which is aligned to the next byte
   from the start of the contents. The decoder must fail with an error code (the read of x is past the view, or the
   contents read past the region), from every start bit. */
static void check_short_region(void)
{
    cur_name = "short region";
    for (int off = 0; off < 8; off++) {
        static TA v, d;
        static TA2 v2, d2;
        byte buf[8];
        BitStream s;
        int e = 0;
        cur_off = off;
        memset(&v, 0, sizeof v);
        v.b = 5; v.payload.c = 3; v.payload.x = 6; v.z = 2;
        BitStream_Init(&s, buf, sizeof buf);
        s.currentBit = off;
        CHECK(TA_ACN_Encode(&v, &s, &e, TRUE));
        CHECK(bitAt(buf, off + 3) == 1);
        buf[(off + 3) / 8] = (byte)(buf[(off + 3) / 8] & ~(0x80 >> ((off + 3) % 8)));
        BitStream_AttachBuffer(&s, buf, sizeof buf);
        s.currentBit = off;
        e = 0;
        CHECK(!TA_ACN_Decode(&d, &s, &e));
        CHECK(e != 0);
        CHECK(s.alignOrigin == 0);
        memset(&v2, 0, sizeof v2);
        v2.b = 5; v2.payload.c = 3; v2.payload.x = 6; v2.z = 2;
        BitStream_Init(&s, buf, sizeof buf);
        s.currentBit = off;
        CHECK(TA2_ACN_Encode(&v2, &s, &e, TRUE));
        /* the 8-bit external size after b: 2 -> 1 (bit 6 of the field) */
        CHECK(bitAt(buf, off + 3 + 6) == 1 && bitAt(buf, off + 3 + 7) == 0);
        buf[(off + 9) / 8] = (byte)(buf[(off + 9) / 8] & ~(0x80 >> ((off + 9) % 8)));
        buf[(off + 10) / 8] = (byte)(buf[(off + 10) / 8] | (0x80 >> ((off + 10) % 8)));
        BitStream_AttachBuffer(&s, buf, sizeof buf);
        s.currentBit = off;
        e = 0;
        CHECK(!TA2_ACN_Decode(&d2, &s, &e));
        CHECK(e != 0);
        CHECK(s.alignOrigin == 0);
    }
}

#ifdef WIRE_ACNV2
/* The contents of a CHOICE region (Ka, alternative a) equal Ka encoded alone, from the first bit after the CHOICE's
   own index / after the region start (present-when, no index): the origin is the start of the contents. */
static void check_contents_alone(void)
{
    static byte kb[8], tb[16];
    static TCH vc;
    static TCHP vp;
    static TCHB vb;
    BitStream s;
    int e = 0;
    long nk;
    cur_name = "contents alone";
    memset(&vc, 0, sizeof vc);
    vc.b = 21; vc.ch.kind = Sel_a_PRESENT; vc.ch.u.a.c = 5; vc.ch.u.a.x = 3; vc.z = 3;
    memset(&vp, 0, sizeof vp);
    vp.b = 21; vp.ch.kind = SelP_a_PRESENT; vp.ch.u.a.c = 5; vp.ch.u.a.x = 3; vp.z = 3;
    memset(&vb, 0, sizeof vb);
    vb.b = 21; vb.ch.kind = SelB_a_PRESENT; vb.ch.u.a.c = 5; vb.ch.u.a.x = 3; vb.z = 3;
    BitStream_Init(&s, kb, sizeof kb);
    CHECK(Ka_ACN_Encode(&vc.ch.u.a, &s, &e, TRUE));
    nk = s.currentByte * 8 + s.currentBit;
    CHECK(nk == 19);
    for (int off = 0; off < 32; off++) {
        long st;
        cur_off = off;
        /* TCH: b (5 bits), len (8 bits), index (1 bit), then the contents */
        BitStream_Init(&s, tb, sizeof tb);
        s.currentByte = off / 8; s.currentBit = off % 8;
        CHECK(TCH_ACN_Encode(&vc, &s, &e, TRUE));
        st = off + 5 + 8 + 1;
        for (long i = 0; i < nk; i++) CHECK(bitAt(tb, st + i) == bitAt(kb, i));
        /* TCHP: b (5 bits), sel (2 bits), len (8 bits), then the contents (present-when: no index) */
        BitStream_Init(&s, tb, sizeof tb);
        s.currentByte = off / 8; s.currentBit = off % 8;
        CHECK(TCHP_ACN_Encode(&vp, &s, &e, TRUE));
        st = off + 5 + 2 + 8;
        for (long i = 0; i < nk; i++) CHECK(bitAt(tb, st + i) == bitAt(kb, i));
        /* TCHB: a BIT STRING region, as TCH */
        BitStream_Init(&s, tb, sizeof tb);
        s.currentByte = off / 8; s.currentBit = off % 8;
        CHECK(TCHB_ACN_Encode(&vb, &s, &e, TRUE));
        st = off + 5 + 8 + 1;
        for (long i = 0; i < nk; i++) CHECK(bitAt(tb, st + i) == bitAt(kb, i));
    }
}

/* TQ: w1 makes the ACN field m TRUE (its x is present), the absent o makes it FALSE; m and its two consumers are
   inside the contents of the region (contents with an ACN parameter, run inline in TQ_payload_Containing_ACN_Encode),
   whose PatchDet of m fails and returns early. The encode fails with the consistency error, not an overflow, and
   leaves the stream's alignment origin 0: the same stream, rewound by hand (no Init / Attach), then encodes a value
   exactly as a fresh stream. */
static void check_failed_encode(void)
{
    static TQ v;
    static TCH c;
    static byte buf[16], fresh[16];
    BitStream s, f;
    int e = 0;
    cur_name = "failed encode";
    memset(&v, 0, sizeof v);
    v.b = 21; v.payload.c = 5; v.payload.w1.exist.x = 1; v.payload.w1.x = 2; v.payload.exist.o = 0;
    v.payload.w.nCount = 1; v.payload.w.arr[0] = 3; v.z = 1;
    memset(&c, 0, sizeof c);
    c.b = 21; c.ch.kind = Sel_a_PRESENT; c.ch.u.a.c = 5; c.ch.u.a.x = 3; c.z = 3;
    for (int off = 0; off < 32; off++) {
        cur_off = off;
        BitStream_Init(&s, buf, sizeof buf);
        s.currentByte = off / 8; s.currentBit = off % 8;
        e = 0;
        CHECK(!TQ_ACN_Encode(&v, &s, &e, TRUE));
        CHECK(e == ERR_ACN_DET_CONSISTENCY_MISMATCH);
        CHECK(!s.overflow);
        CHECK(s.alignOrigin == 0);
        memset(buf, 0, sizeof buf);
        s.currentByte = 0; s.currentBit = 3;
        CHECK(TCH_ACN_Encode(&c, &s, &e, TRUE));
        BitStream_Init(&f, fresh, sizeof fresh);
        f.currentBit = 3;
        CHECK(TCH_ACN_Encode(&c, &f, &e, TRUE));
        CHECK(s.currentByte == f.currentByte && s.currentBit == f.currentBit);
        CHECK(memcmp(buf, fresh, sizeof buf) == 0);
    }
}
#endif

int main(void)
{
    CHECK_VALUE(TA, ta);
    CHECK_VALUE(TA2, ta2);
    CHECK_VALUE(TW, tw);
    CHECK_VALUE(TD, td);
    CHECK_VALUE(TBE, tbe);
    CHECK_VALUE(TBX, tbx);
    CHECK_VALUE(TN, tn);
    CHECK_VALUE(TZ, tz);
    CHECK_VALUE(DA, da);
    CHECK_VALUE(DA2, da2);
    CHECK_VALUE(TF, tf);
    CHECK_VALUE(T0, t0);
    CHECK_VALUE(TS, ts);
#ifdef WIRE_ACNV2
    CHECK_VALUE(TCH, tch);
    CHECK_VALUE(TCH, tchb);
    CHECK_VALUE(TCHP, tchp);
    CHECK_VALUE(TCHA, tcha);
    CHECK_VALUE(TCHA, tchab);
    CHECK_VALUE(TCHW, tchw);
    CHECK_VALUE(TCHB, tchbit);
    CHECK_VALUE(TP, tp);
    CHECK_VALUE(TPB, tpb);
    CHECK_VALUE(TSP, tsp);
    CHECK_VALUE(TQ, tq);
#endif
    check_short_region();
#ifdef WIRE_ACNV2
    check_contents_alone();
    check_failed_encode();
#endif
    printf("028: all rows OK\n");
    return 0;
}
