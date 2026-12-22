/* Checks of 029.asn1 / 029.acn (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2, built with -DNDEBUG
   and ASan / UBSan; Issue 310): an ACN inserted field of an ENUMERATED / IA5String / INTEGER type assignment whose ACN
   spec has align-to-next, written with an empty property list (`k En2 []`), takes the type assignment's alignment, as
   the same field written with the alignment at the site (029_explicit.acn) and as an ASN.1 component of that type.
   Before, the ENUMERATED / IA5String fields counted the padding in their sizes but their codecs did not align, and the
   INTEGER fields ignored it in both (REQUIRED_BITS 11 instead of 26 for TI). Shapes: a field passed to a
   parameterised CHOICE (--acn-v2 defers it: InitDet / PatchDet), the same two levels down (TD), an alias of the
   ENUMERATED (TEalias), an IA5String present-when selector (TS), an INTEGER CHOICE selector (TI), a size determinant
   at the same level (TZ) and deferred through a parameter (TZD), a field inside OCTET STRING CONTAINING contents with
   an embedded length (TC), a field with properties of its own (TEown, TIown: since cycle ch1, Issue 471, it takes the
   alignment of its type too; before, none); controls: BOOLEAN / NULL fields already inherited (TB, TN: unchanged). The expected bytes are
   master's for the explicit grammar (legacy == --acn-v2). Each value is encoded from start bits 0, 3, 5, 11, 13, 19
   and 29 into a heap buffer of exactly (start + REQUIRED_BITS + 7) / 8 octets: TRUE, error code 0, end bit position
   and bytes pinned (the octets after the end stay zero), then decoded from the written octets only (Equal, end
   position); the same success into every buffer from exactly the octets used up to the full size; every shorter
   buffer that holds the start bit: FALSE, ERR_BITSTREAM_OVERFLOW (-1), the overflow member set, the stream position
   pinned (per mode) and inside the buffer; the stream's alignment origin is 0 after every encode / decode. CHECK, not assert: NDEBUG removes assert. The Ada twin 029_wire_test.adb
   checks the full rows; runWireTests.sh also compares the generated code of 029.acn with that of 029_explicit.acn. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "029.h"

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
    byte bytes[8];      /* the (end + 7) / 8 octets written */
    int firstShort;     /* the shortest buffer (octets) that holds the start bit */
    int nShort;         /* buffers firstShort .. firstShort + nShort - 1 = one octet short of the encoding */
    int shortPos[5];    /* stream position after the refused write, per short buffer (--acn-v2) */
    int shortPosLeg[5]; /* the same in legacy (legacy refuses at other positions where it writes a field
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

DEFINE_CHECK(TE)
DEFINE_CHECK(TEown)
DEFINE_CHECK(TEalias)
DEFINE_CHECK(TI)
DEFINE_CHECK(TIown)
DEFINE_CHECK(TS)
DEFINE_CHECK(TB)
DEFINE_CHECK(TN)
DEFINE_CHECK(TD)
DEFINE_CHECK(TZ)
DEFINE_CHECK(TZD)
DEFINE_CHECK(TC)

/* start bit, end bit, bytes, short buffers (first, count, positions --acn-v2, positions legacy) */
static const Row rows_te[] = {
    {0, 21, {0xA0, 0x00, 0xF0}, 1, 2, {3, 16}, {3, 16}},
    {3, 21, {0x14, 0x00, 0xF0}, 1, 2, {6, 16}, {6, 16}},
    {5, 21, {0x05, 0x00, 0xF0}, 1, 2, {8, 16}, {8, 16}},
    {11, 21, {0x00, 0x14, 0xF0}, 2, 1, {16}, {16}},
    {13, 21, {0x00, 0x05, 0xF0}, 2, 1, {16}, {16}},
    {19, 37, {0x00, 0x00, 0x14, 0x00, 0xF0}, 3, 2, {22, 32}, {22, 32}},
    {29, 37, {0x00, 0x00, 0x00, 0x05, 0xF0}, 4, 1, {32}, {32}},
};
static const Row rows_tea[] = {
    {0, 19, {0x20, 0x00, 0x60}, 1, 2, {3, 16}, {3, 16}},
    {3, 19, {0x04, 0x00, 0x60}, 1, 2, {6, 16}, {6, 16}},
    {5, 19, {0x01, 0x00, 0x60}, 1, 2, {8, 16}, {8, 16}},
    {11, 19, {0x00, 0x04, 0x60}, 2, 1, {16}, {16}},
    {13, 19, {0x00, 0x01, 0x60}, 2, 1, {16}, {16}},
    {19, 35, {0x00, 0x00, 0x04, 0x00, 0x60}, 3, 2, {22, 32}, {22, 32}},
    {29, 35, {0x00, 0x00, 0x00, 0x01, 0x60}, 4, 1, {32}, {32}},
};
static const Row rows_teown[] = {
    {0, 28, {0xA0, 0x00, 0x01, 0xE0}, 1, 3, {3, 16, 24}, {3, 16, 24}},
    {3, 28, {0x14, 0x00, 0x01, 0xE0}, 1, 3, {6, 16, 24}, {6, 16, 24}},
    {5, 28, {0x05, 0x00, 0x01, 0xE0}, 1, 3, {8, 16, 24}, {8, 16, 24}},
    {11, 28, {0x00, 0x14, 0x01, 0xE0}, 2, 2, {16, 24}, {16, 24}},
    {13, 28, {0x00, 0x05, 0x01, 0xE0}, 2, 2, {16, 24}, {16, 24}},
    {19, 44, {0x00, 0x00, 0x14, 0x00, 0x01, 0xE0}, 3, 3, {22, 32, 40}, {22, 32, 40}},
    {29, 44, {0x00, 0x00, 0x00, 0x05, 0x01, 0xE0}, 4, 2, {32, 40}, {32, 40}},
};
static const Row rows_tealias[] = {
    {0, 21, {0xC0, 0x00, 0xC8}, 1, 2, {3, 16}, {3, 16}},
    {3, 21, {0x18, 0x00, 0xC8}, 1, 2, {6, 16}, {6, 16}},
    {5, 21, {0x06, 0x00, 0xC8}, 1, 2, {8, 16}, {8, 16}},
    {11, 21, {0x00, 0x18, 0xC8}, 2, 1, {16}, {16}},
    {13, 21, {0x00, 0x06, 0xC8}, 2, 1, {16}, {16}},
    {19, 37, {0x00, 0x00, 0x18, 0x00, 0xC8}, 3, 2, {22, 32}, {22, 32}},
    {29, 37, {0x00, 0x00, 0x00, 0x06, 0xC8}, 4, 1, {32}, {32}},
};
static const Row rows_ti[] = {
    {0, 24, {0xA0, 0x00, 0x1E}, 1, 2, {3, 16}, {3, 16}},
    {3, 24, {0x14, 0x00, 0x1E}, 1, 2, {6, 16}, {6, 16}},
    {5, 24, {0x05, 0x00, 0x1E}, 1, 2, {8, 16}, {8, 16}},
    {11, 24, {0x00, 0x14, 0x1E}, 2, 1, {16}, {16}},
    {13, 24, {0x00, 0x05, 0x1E}, 2, 1, {16}, {16}},
    {19, 40, {0x00, 0x00, 0x14, 0x00, 0x1E}, 3, 2, {22, 32}, {22, 32}},
    {29, 40, {0x00, 0x00, 0x00, 0x05, 0x1E}, 4, 1, {32}, {32}},
};
static const Row rows_tia[] = {
    {0, 22, {0x40, 0x00, 0x00}, 1, 2, {3, 16}, {3, 16}},
    {3, 22, {0x08, 0x00, 0x00}, 1, 2, {6, 16}, {6, 16}},
    {5, 22, {0x02, 0x00, 0x00}, 1, 2, {8, 16}, {8, 16}},
    {11, 22, {0x00, 0x08, 0x00}, 2, 1, {16}, {16}},
    {13, 22, {0x00, 0x02, 0x00}, 2, 1, {16}, {16}},
    {19, 38, {0x00, 0x00, 0x08, 0x00, 0x00}, 3, 2, {22, 32}, {22, 32}},
    {29, 38, {0x00, 0x00, 0x00, 0x02, 0x00}, 4, 1, {32}, {32}},
};
static const Row rows_tiown[] = {
    {0, 24, {0xA0, 0x00, 0x1E}, 1, 2, {3, 16}, {3, 16}},
    {3, 24, {0x14, 0x00, 0x1E}, 1, 2, {6, 16}, {6, 16}},
    {5, 24, {0x05, 0x00, 0x1E}, 1, 2, {8, 16}, {8, 16}},
    {11, 24, {0x00, 0x14, 0x1E}, 2, 1, {16}, {16}},
    {13, 24, {0x00, 0x05, 0x1E}, 2, 1, {16}, {16}},
    {19, 40, {0x00, 0x00, 0x14, 0x00, 0x1E}, 3, 2, {22, 32}, {22, 32}},
    {29, 40, {0x00, 0x00, 0x00, 0x05, 0x1E}, 4, 1, {32}, {32}},
};
static const Row rows_ts[] = {
    {0, 34, {0xA0, 0x00, 0xC7, 0x93, 0x80}, 1, 4, {3, 16, 24, 32}, {3, 16, 23, 32}},
    {3, 34, {0x14, 0x00, 0xC7, 0x93, 0x80}, 1, 4, {6, 16, 24, 32}, {6, 16, 23, 32}},
    {5, 34, {0x05, 0x00, 0xC7, 0x93, 0x80}, 1, 4, {8, 16, 24, 32}, {8, 16, 23, 32}},
    {11, 34, {0x00, 0x14, 0xC7, 0x93, 0x80}, 2, 3, {16, 24, 32}, {16, 23, 32}},
    {13, 34, {0x00, 0x05, 0xC7, 0x93, 0x80}, 2, 3, {16, 24, 32}, {16, 23, 32}},
    {19, 50, {0x00, 0x00, 0x14, 0x00, 0xC7, 0x93, 0x80}, 3, 4, {22, 32, 40, 48}, {22, 32, 39, 48}},
    {29, 50, {0x00, 0x00, 0x00, 0x05, 0xC7, 0x93, 0x80}, 4, 3, {32, 40, 48}, {32, 39, 48}},
};
static const Row rows_tb[] = {
    {0, 13, {0xA0, 0xF0}, 1, 1, {8}, {8}},
    {3, 13, {0x14, 0xF0}, 1, 1, {8}, {8}},
    {5, 13, {0x05, 0xF0}, 1, 1, {8}, {8}},
    {11, 21, {0x00, 0x14, 0xF0}, 2, 1, {16}, {16}},
    {13, 21, {0x00, 0x05, 0xF0}, 2, 1, {16}, {16}},
    {19, 29, {0x00, 0x00, 0x14, 0xF0}, 3, 1, {24}, {24}},
    {29, 37, {0x00, 0x00, 0x00, 0x05, 0xF0}, 4, 1, {32}, {32}},
};
static const Row rows_tbabs[] = {
    {0, 11, {0xC0, 0x20}, 1, 1, {8}, {8}},
    {3, 11, {0x18, 0x20}, 1, 1, {8}, {8}},
    {5, 11, {0x06, 0x20}, 1, 1, {8}, {8}},
    {11, 19, {0x00, 0x18, 0x20}, 2, 1, {16}, {16}},
    {13, 19, {0x00, 0x06, 0x20}, 2, 1, {16}, {16}},
    {19, 27, {0x00, 0x00, 0x18, 0x20}, 3, 1, {24}, {24}},
    {29, 35, {0x00, 0x00, 0x00, 0x06, 0x20}, 4, 1, {32}, {32}},
};
static const Row rows_tn[] = {
    {0, 13, {0xA0, 0xB0}, 1, 1, {8}, {8}},
    {3, 13, {0x14, 0xB0}, 1, 1, {8}, {8}},
    {5, 13, {0x05, 0xB0}, 1, 1, {8}, {8}},
    {11, 21, {0x00, 0x14, 0xB0}, 2, 1, {16}, {16}},
    {13, 21, {0x00, 0x05, 0xB0}, 2, 1, {16}, {16}},
    {19, 29, {0x00, 0x00, 0x14, 0xB0}, 3, 1, {24}, {24}},
    {29, 37, {0x00, 0x00, 0x00, 0x05, 0xB0}, 4, 1, {32}, {32}},
};
static const Row rows_td[] = {
    {0, 21, {0xA0, 0x00, 0xB8}, 1, 2, {3, 16}, {3, 16}},
    {3, 21, {0x14, 0x00, 0xB8}, 1, 2, {6, 16}, {6, 16}},
    {5, 21, {0x05, 0x00, 0xB8}, 1, 2, {8, 16}, {8, 16}},
    {11, 21, {0x00, 0x14, 0xB8}, 2, 1, {16}, {16}},
    {13, 21, {0x00, 0x05, 0xB8}, 2, 1, {16}, {16}},
    {19, 37, {0x00, 0x00, 0x14, 0x00, 0xB8}, 3, 2, {22, 32}, {22, 32}},
    {29, 37, {0x00, 0x00, 0x00, 0x05, 0xB8}, 4, 1, {32}, {32}},
};
static const Row rows_tz[] = {
    {0, 38, {0xA0, 0x00, 0x2A, 0xBC, 0xD8}, 1, 4, {3, 16, 20, 20}, {3, 16, 20, 20}},
    {3, 38, {0x14, 0x00, 0x2A, 0xBC, 0xD8}, 1, 4, {6, 16, 20, 20}, {6, 16, 20, 20}},
    {5, 38, {0x05, 0x00, 0x2A, 0xBC, 0xD8}, 1, 4, {8, 16, 20, 20}, {8, 16, 20, 20}},
    {11, 38, {0x00, 0x14, 0x2A, 0xBC, 0xD8}, 2, 3, {16, 20, 20}, {16, 20, 20}},
    {13, 38, {0x00, 0x05, 0x2A, 0xBC, 0xD8}, 2, 3, {16, 20, 20}, {16, 20, 20}},
    {19, 54, {0x00, 0x00, 0x14, 0x00, 0x2A, 0xBC, 0xD8}, 3, 4, {22, 32, 36, 36}, {22, 32, 36, 36}},
    {29, 54, {0x00, 0x00, 0x00, 0x05, 0x2A, 0xBC, 0xD8}, 4, 3, {32, 36, 36}, {32, 36, 36}},
};
static const Row rows_tzd[] = {
    {0, 46, {0xA0, 0x00, 0x30, 0x10, 0x20, 0x34}, 1, 5, {3, 16, 20, 20, 20}, {3, 16, 20, 20, 20}},
    {3, 46, {0x14, 0x00, 0x30, 0x10, 0x20, 0x34}, 1, 5, {6, 16, 20, 20, 20}, {6, 16, 20, 20, 20}},
    {5, 46, {0x05, 0x00, 0x30, 0x10, 0x20, 0x34}, 1, 5, {8, 16, 20, 20, 20}, {8, 16, 20, 20, 20}},
    {11, 46, {0x00, 0x14, 0x30, 0x10, 0x20, 0x34}, 2, 4, {16, 20, 20, 20}, {16, 20, 20, 20}},
    {13, 46, {0x00, 0x05, 0x30, 0x10, 0x20, 0x34}, 2, 4, {16, 20, 20, 20}, {16, 20, 20, 20}},
    {19, 62, {0x00, 0x00, 0x14, 0x00, 0x30, 0x10, 0x20, 0x34}, 3, 5, {22, 32, 36, 36, 36}, {22, 32, 36, 36, 36}},
    {29, 62, {0x00, 0x00, 0x00, 0x05, 0x30, 0x10, 0x20, 0x34}, 4, 4, {32, 36, 36, 36}, {32, 36, 36, 36}},
};
static const Row rows_tc[] = {
    {0, 31, {0xB6, 0x00, 0x00, 0xC4}, 1, 3, {8, 8, 21}, {5, 5, 5}},
    {3, 34, {0x16, 0xC0, 0x00, 0x18, 0x80}, 1, 4, {8, 11, 24, 32}, {8, 8, 8, 32}},
    {5, 36, {0x05, 0xB0, 0x00, 0x06, 0x20}, 1, 4, {8, 13, 13, 32}, {8, 10, 10, 10}},
    {11, 42, {0x00, 0x16, 0xC0, 0x00, 0x18, 0x80}, 2, 4, {16, 19, 32, 40}, {16, 16, 16, 40}},
    {13, 44, {0x00, 0x05, 0xB0, 0x00, 0x06, 0x20}, 2, 4, {16, 21, 21, 40}, {16, 18, 18, 18}},
    {19, 50, {0x00, 0x00, 0x16, 0xC0, 0x00, 0x18, 0x80}, 3, 4, {24, 27, 40, 48}, {24, 24, 24, 48}},
    {29, 60, {0x00, 0x00, 0x00, 0x05, 0xB0, 0x00, 0x06, 0x20}, 4, 4, {32, 37, 37, 56}, {32, 34, 34, 34}},
};

static void set_te(TE* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->ch.kind = ChE_b_PRESENT; v->ch.u.b = 3; v->z = 2;
}
static void set_tea(TE* v)
{
    memset(v, 0, sizeof *v);
    v->b = 1; v->ch.kind = ChE_a_PRESENT; v->z = 3;
}
static void set_teown(TEown* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->ch.kind = ChE_b_PRESENT; v->ch.u.b = 3; v->z = 2;
}
static void set_tealias(TEalias* v)
{
    memset(v, 0, sizeof *v);
    v->b = 6; v->ch.kind = ChE_b_PRESENT; v->ch.u.b = 2; v->z = 1;
}
static void set_ti(TI* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->ch.kind = ChI_b_PRESENT; v->ch.u.b = 3; v->z = 2;
}
static void set_tia(TI* v)
{
    memset(v, 0, sizeof *v);
    v->b = 2; v->ch.kind = ChI_a_PRESENT; v->z = 0;
}
static void set_tiown(TIown* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->ch.kind = ChI_b_PRESENT; v->ch.u.b = 3; v->z = 2;
}
static void set_ts(TS* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->cs.kind = s2_PRESENT; v->cs.u.s2 = 3; v->z = 2;
}
static void set_tb(TB* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->exist.o = 1; v->o = 3; v->z = 2;
}
static void set_tbabs(TB* v)
{
    memset(v, 0, sizeof *v);
    v->b = 6; v->exist.o = 0; v->z = 1;
}
static void set_tn(TN* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->z = 2;
}
static void set_td(TD* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->h.ch.kind = ChE_b_PRESENT; v->h.ch.u.b = 1; v->z = 3;
}
static void set_tz(TZ* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->o.nCount = 2; v->o.arr[0] = 0xAB; v->o.arr[1] = 0xCD; v->z = 2;
}
static void set_tzd(TZD* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->w.o.nCount = 3; v->w.o.arr[0] = 1; v->w.o.arr[1] = 2; v->w.o.arr[2] = 3; v->z = 1;
}
static void set_tc(TC* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->payload.c = 6; v->payload.ch.kind = ChI_b_PRESENT; v->payload.ch.u.b = 2; v->z = 2;
}

#define CHECK_VALUE(T, name)                                                              \
    do {                                                                                  \
        static T v_;                                                                      \
        set_##name(&v_);                                                                  \
        check_##T(#name, &v_, rows_##name, (int)(sizeof rows_##name / sizeof rows_##name[0])); \
    } while (0)



int main(void)
{
    CHECK_VALUE(TE, te);
    CHECK_VALUE(TE, tea);
    CHECK_VALUE(TEown, teown);
    CHECK_VALUE(TEalias, tealias);
    CHECK_VALUE(TI, ti);
    CHECK_VALUE(TI, tia);
    CHECK_VALUE(TIown, tiown);
    CHECK_VALUE(TS, ts);
    CHECK_VALUE(TB, tb);
    CHECK_VALUE(TB, tbabs);
    CHECK_VALUE(TN, tn);
    CHECK_VALUE(TD, td);
    CHECK_VALUE(TZ, tz);
    CHECK_VALUE(TZD, tzd);
    CHECK_VALUE(TC, tc);

    printf("029: all rows OK\n");
    return 0;
}
