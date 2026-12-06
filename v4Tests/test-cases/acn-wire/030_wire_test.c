/* Checks of 030.asn1 / 030.acn (run by v4Tests/scripts/runWireTests.sh, --acn-v2 only: legacy rejects a field that
   determines a component outside its type; built with -DNDEBUG and ASan / UBSan; Issue 309). An ACN field of a
   referenced component (`head Hd`, Hd [] { a [], p ... }) exposed upward and consumed outside it: when every consumer
   is absent the encoder must write the field's default (a BOOLEAN pattern's false value '01'B, ENUMERATED a(1),
   INTEGER (2..10) 2), not InitDet's zero placeholder, which the decoder rejects or decodes as another value. Shapes: the
   producer one / two references down (TopN, Top2), inside an inline component (Top3: no patch at all before, also with
   the consumer present), that component OPTIONAL (Top3o), a field passed on to a sibling CHOICE reference (Top4), a
   size field (Top5), the holder OPTIONAL (Top9: nothing is written for a field that is not in the stream), two
   consumers outside the producer's inline component (Top12), producer and consumer inside an OPTIONAL inline component
   (Top5w: the fallback inside it), inside SEQUENCE OF elements (TopL: one fallback per element), a direct consumer
   beside the producer inside an inline component (Top14: patched in that component's epilogue, which printed the
   consumer from the wrong root and did not compile), and the field aligned to a word (TopA). Each row: encoded from
   start bits 0 and 3 (TopA: 0, the alignment counts from the origin) into a buffer of exactly (start + REQUIRED_BITS + 7) / 8 octets: TRUE, error code 0, end bit and
   bytes pinned, nothing after the end; then decoded from the written octets only (TRUE, Equal, end bit). Rejection
   rows (holder absent, consumer present): FALSE, the consumer's error code, the stream position. The Ada twin
   030_wire_test.adb checks the same rows. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "030.h"

static const char* cur_name = "";
static int cur_off = -1;

static int n_failed = 0;

/* -DWIRE_CONTINUE (evidence runs on other compilers, with ASAN_OPTIONS=detect_leaks=0): report every failing row */
#ifdef WIRE_CONTINUE
#define FAIL_ROW() do { n_failed++; return; } while (0)
#else
#define FAIL_ROW() abort()
#endif

#define CHECK(c)                                                                          \
    do {                                                                                  \
        if (!(c)) {                                                                       \
            fprintf(stderr, "%s:%d: %s from bit %d: check failed: %s\n", __FILE__,        \
                    __LINE__, cur_name, cur_off, #c);                                     \
            FAIL_ROW();                                                                   \
        }                                                                                 \
    } while (0)

/* the expected bytes from bit 0; from bit 3 the same bits shifted right by 3 */
static void shifted(const byte* in, int nBits, int off, byte* out, int nOut)
{
    memset(out, 0, (size_t)nOut);
    for (int i = 0; i < nBits; i++) {
        if (in[i / 8] & (0x80 >> (i % 8))) {
            const int j = i + off;
            out[j / 8] |= (byte)(0x80 >> (j % 8));
        }
    }
}

#define DEFINE_CHECK(T)                                                                   \
    static void check_##T(const char* name, const T* v, const byte* bytes, int nBits, int nOffs) \
    {                                                                                     \
        static T dec;                                                                     \
        static const int offs[2] = {0, 3};                                                \
        cur_name = name;                                                                  \
        for (int r = 0; r < nOffs; r++) {                                                 \
            const int off = offs[r];                                                      \
            const int size = (off + T##_REQUIRED_BITS_FOR_ACN_ENCODING + 7) / 8;          \
            const int end = off + nBits;                                                  \
            const int used = (end + 7) / 8;                                               \
            byte exp[32];                                                                 \
            byte* buf = calloc((size_t)size, 1);                                          \
            BitStream s;                                                                  \
            int e = 77;                                                                   \
            cur_off = off;                                                                \
            CHECK(buf != NULL);                                                           \
            CHECK(used <= size && used <= (int)sizeof exp);                               \
            shifted(bytes, nBits, off, exp, used);                                        \
            BitStream_Init(&s, buf, size);                                                \
            s.currentByte = off / 8;                                                      \
            s.currentBit = off % 8;                                                       \
            CHECK(T##_ACN_Encode(v, &s, &e, TRUE));                                       \
            CHECK(e == 0);                                                                \
            CHECK(s.currentByte * 8 + s.currentBit == end);                               \
            CHECK(memcmp(buf, exp, (size_t)used) == 0);                                   \
            for (int k = used; k < size; k++) {                                           \
                CHECK(buf[k] == 0); /* nothing written after the end position */          \
            }                                                                             \
            BitStream_AttachBuffer(&s, buf, used);                                        \
            s.currentByte = off / 8;                                                      \
            s.currentBit = off % 8;                                                       \
            memset(&dec, 0, sizeof dec);                                                  \
            e = 77;                                                                       \
            CHECK(T##_ACN_Decode(&dec, &s, &e));                                          \
            CHECK(e == 0);                                                                \
            CHECK(T##_Equal(v, &dec));                                                    \
            CHECK(s.currentByte * 8 + s.currentBit == end);                               \
            free(buf);                                                                    \
        }                                                                                 \
    }

#define DEFINE_REJECT(T)                                                                  \
    static void reject_##T(const char* name, const T* v, int errCode, int pos, byte first) \
    {                                                                                     \
        byte buf[T##_REQUIRED_BYTES_FOR_ACN_ENCODING + 1];                                \
        BitStream s;                                                                      \
        int e = 0;                                                                        \
        cur_name = name;                                                                  \
        cur_off = 0;                                                                      \
        memset(buf, 0, sizeof buf);                                                       \
        BitStream_Init(&s, buf, (long)sizeof buf);                                        \
        CHECK(!T##_ACN_Encode(v, &s, &e, TRUE));                                          \
        CHECK(e == errCode);                                                              \
        CHECK(s.currentByte * 8 + s.currentBit == pos);                                   \
        CHECK(buf[0] == first); /* the presence bits only */                              \
        for (size_t k = 1; k < sizeof buf; k++) {                                         \
            CHECK(buf[k] == 0);                                                           \
        }                                                                                 \
    }

DEFINE_CHECK(TopN)
DEFINE_CHECK(TopA)
DEFINE_CHECK(Top2)
DEFINE_CHECK(Top3)
DEFINE_CHECK(Top3o)
DEFINE_CHECK(Top4)
DEFINE_CHECK(Top4k)
DEFINE_CHECK(Top5)
DEFINE_CHECK(Top9)
DEFINE_CHECK(Top12)
DEFINE_REJECT(Top3o)
DEFINE_REJECT(Top9)
DEFINE_CHECK(Top5w)
DEFINE_CHECK(TopL)
#ifndef WIRE_NO_TOP14 /* master: Top14 does not compile (evidence runs only) */
DEFINE_CHECK(Top14)
#endif

int main(void)
{
    /* TopN: payload bit, a, p; '54' = 0 101 01 (master '50': p = 00, which the decoder rejects) */
    {
        static TopN v;
        memset(&v, 0, sizeof v);
        v.head.a = 5;
        check_TopN("TopN payload absent", &v, (const byte[]){0x54}, 6, 2);
        v.exist.payload = 1;
        check_TopN("TopN x absent", &v, (const byte[]){0xD4}, 6, 2);
        v.payload.exist.x = 1;
        v.payload.x = 2;
        check_TopN("TopN x present", &v, (const byte[]){0xDA}, 8, 2);
    }
    /* TopA: p aligned to a word (16 bits from the origin): '50 00 40' */
    {
        static TopA v;
        memset(&v, 0, sizeof v);
        v.head.a = 5;
        check_TopA("TopA payload absent", &v, (const byte[]){0x50, 0x00, 0x40}, 18, 1);
        v.exist.payload = 1;
        v.payload.exist.x = 1;
        v.payload.x = 2;
        check_TopA("TopA x present", &v, (const byte[]){0xD0, 0x00, 0xA0}, 20, 1);
    }
    /* Top2: payload bit, a, p, q (master: p = 00) */
    {
        static Top2 v;
        memset(&v, 0, sizeof v);
        v.m.h.a = 5;
        v.m.q = 3;
        check_Top2("Top2 payload absent", &v, (const byte[]){0x57}, 8, 2);
        v.exist.payload = 1;
        v.payload.exist.x = 1;
        v.payload.x = 1;
        check_Top2("Top2 x present", &v, (const byte[]){0xDB, 0x40}, 10, 2);
    }
    /* Top3: payload bit, a, p, k (master: no patch at all, also with x present: 'D3 40') */
    {
        static Top3 v;
        memset(&v, 0, sizeof v);
        v.w.head.a = 5;
        v.w.k = 3;
        check_Top3("Top3 payload absent", &v, (const byte[]){0x57}, 8, 2);
        v.exist.payload = 1;
        v.payload.exist.x = 1;
        v.payload.x = 1;
        check_Top3("Top3 x present", &v, (const byte[]){0xDB, 0x40}, 10, 2);
    }
    /* Top3o: w bit, payload bit, a, p, k; w absent: nothing but the presence bits */
    {
        static Top3o v;
        memset(&v, 0, sizeof v);
        v.exist.w = 1;
        v.w.head.a = 5;
        v.w.k = 3;
        check_Top3o("Top3o payload absent", &v, (const byte[]){0xAB, 0x80}, 9, 2);
        v.exist.w = 0;
        check_Top3o("Top3o w absent", &v, (const byte[]){0x00}, 2, 2);
        v.exist.payload = 1;
        check_Top3o("Top3o w absent, x absent", &v, (const byte[]){0x40}, 2, 2);
        v.payload.exist.x = 1;
        v.payload.x = 1;
        /* holder absent, consumer present: rejected before x (rule R4), after the two presence bits */
        reject_Top3o("Top3o w absent, x present", &v, ERR_ACN_ENCODE_TOP3O_PAYLOAD_X, 2, 0x40);
    }
    /* Top4: payload bit, a, k (8 bits, encode-values a(1) b(2)), ChE b (2 bits); absent: k = a(1), not 0 */
    {
        static Top4 v;
        memset(&v, 0, sizeof v);
        v.head.a = 5;
        check_Top4("Top4 payload absent", &v, (const byte[]){0x50, 0x10}, 12, 2);
        v.exist.payload = 1;
        v.payload.kind = b_PRESENT;
        v.payload.u.b = 2;
        check_Top4("Top4 payload b", &v, (const byte[]){0xD0, 0x28}, 14, 2);
        v.payload.kind = a_PRESENT;
        check_Top4("Top4 payload a", &v, (const byte[]){0xD0, 0x10}, 12, 2);
    }
    /* Top4k: as Top4, the first item named like the field's ref local (`head_k`): the fallback is the number 1 */
    {
        static Top4k v;
        memset(&v, 0, sizeof v);
        v.head.a = 5;
        check_Top4k("Top4k payload absent", &v, (const byte[]){0x50, 0x10}, 12, 2);
        v.exist.payload = 1;
        v.payload.kind = other_PRESENT;
        v.payload.u.other = 2;
        check_Top4k("Top4k payload other", &v, (const byte[]){0xD0, 0x28}, 14, 2);
    }
    /* Top5: payload bit, a, n (8 bits, INTEGER (2..10)); absent: n = 2 */
    {
        static Top5 v;
        memset(&v, 0, sizeof v);
        v.head.a = 5;
        check_Top5("Top5 payload absent", &v, (const byte[]){0x50, 0x20}, 12, 2);
        v.exist.payload = 1;
        v.payload.d.nCount = 2;
        v.payload.d.arr[0] = 0xAB;
        v.payload.d.arr[1] = 0xCD;
        check_Top5("Top5 payload present", &v, (const byte[]){0xD0, 0x2A, 0xBC, 0xD0}, 28, 2);
    }
    /* Top9: head bit, payload bit, a, p; head absent: nothing written for p (not in the stream) */
    {
        static Top9 v;
        memset(&v, 0, sizeof v);
        v.exist.head = 1;
        v.head.a = 5;
        check_Top9("Top9 payload absent", &v, (const byte[]){0xAA}, 7, 2);
        v.exist.head = 0;
        check_Top9("Top9 head absent", &v, (const byte[]){0x00}, 2, 2);
        v.exist.payload = 1;
        v.payload.exist.x = 1;
        v.payload.x = 3;
        reject_Top9("Top9 head absent, x present", &v, ERR_ACN_ENCODE_TOP9_PAYLOAD_X, 2, 0x40);
    }
    /* Top12: u bit, payload bit, a, p, k, x, y */
    {
        static Top12 v;
        memset(&v, 0, sizeof v);
        v.w.head.a = 5;
        v.w.k = 3;
        check_Top12("Top12 both absent", &v, (const byte[]){0x2B, 0x80}, 9, 2);
        v.exist.payload = 1;
        check_Top12("Top12 y absent", &v, (const byte[]){0x6B, 0x80}, 9, 2);
        v.exist.u = 1;
        v.u.exist.x = 1;
        v.u.x = 1;
        v.payload.exist.y = 1;
        v.payload.y = 1;
        check_Top12("Top12 both present", &v, (const byte[]){0xED, 0xA8}, 13, 2);
    }
    /* Top5w: w bit, (pay bit, a, p, x), z */
    {
        static Top5w v;
        memset(&v, 0, sizeof v);
        v.z = 3;
        check_Top5w("Top5w w absent", &v, (const byte[]){0x60}, 3, 2);
        v.exist.w = 1;
        v.w.head.a = 5;
        check_Top5w("Top5w pay absent", &v, (const byte[]){0xAB, 0x80}, 9, 2);
        v.w.exist.pay = 1;
        v.w.pay.exist.x = 1;
        v.w.pay.x = 2;
        check_Top5w("Top5w x present", &v, (const byte[]){0xED, 0x60}, 11, 2);
    }
    /* TopL: length (2 bits), per element: pay bit, a, p, x; the second element's p = '01' (its own fallback) */
    {
        static TopL v;
        memset(&v, 0, sizeof v);
        v.list.nCount = 2;
        v.list.arr[0].head.a = 1;
        v.list.arr[0].exist.pay = 1;
        v.list.arr[0].pay.exist.x = 1;
        v.list.arr[0].pay.x = 3;
        v.list.arr[1].head.a = 2;
        check_TopL("TopL second pay absent", &v, (const byte[]){0xA6, 0xC9}, 16, 2);
        /* the first element without consumer: its own fallback, before the second element's InitDet */
        v.list.arr[0].exist.pay = 0;
        v.list.arr[1].exist.pay = 1;
        v.list.arr[1].pay.exist.x = 1;
        v.list.arr[1].pay.x = 3;
        check_TopL("TopL first pay absent", &v, (const byte[]){0x85, 0xAB}, 16, 2);
    }
#ifndef WIRE_NO_TOP14
    /* Top14: a, p, x, z (the consumer beside the producer: patched in w's epilogue, no fallback) */
    {
        static Top14 v;
        memset(&v, 0, sizeof v);
        v.w.head.a = 5;
        v.z = 3;
        check_Top14("Top14 x absent", &v, (const byte[]){0xAE}, 7, 2);
        v.w.exist.x = 1;
        v.w.x = 2;
        check_Top14("Top14 x present", &v, (const byte[]){0xB5, 0x80}, 9, 2);
    }
#endif
    if (n_failed != 0) {
        printf("acn-wire 030: %d rows failed\n", n_failed);
        return 1;
    }
    printf("acn-wire 030: all rows passed\n");
    return 0;
}
