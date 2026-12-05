/* Checks of 027.asn1 / 027.acn (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2, built with -DNDEBUG
   and ASan / UBSan; Issue 302): an ACN inserted field with align-to-next (byte / word / dword) that --acn-v2 defers
   (InitDet now, PatchDet later): a field passed to a reference, a size / CHOICE determinant / present-when flag whose
   consumer is in a referenced type, a CONTAINING external size (the field is outside the contents), a field in an
   OPTIONAL holder, a field in a SEQUENCE OF element; with -DWIRE_ACNV2 also a field exposed upward from a referenced
   type (027up.asn1, which legacy rejects). Before the fix the --acn-v2 encoder dropped the field's alignment while the
   decoder kept it: the encoding was shorter and did not decode. Fields of at least 1 bit for every alignment kind, so
   padding written after InitDet (the patch then lands before the padding) fails too. PrmW / PwD / SibB: an aligned
   field of an INTEGER type (uPER-like, a 3-bit size, a 2-bit present-when selector with offset 1) was not deferred at
   all (its fixed width was compared with a maximum that counts the padding) and its encoder always failed.
   Each value is encoded from start bits 0, 3, 11 and 19 (the padding depends on the start; 11 and 19 have a byte part
   for word / dword) into a heap buffer of exactly (start + REQUIRED_BITS + 7) / 8 octets: TRUE, error code 0, end bit
   position and bytes pinned (legacy's bytes; the octets after the end stay zero), then decoded from the written octets
   only (Equal, end position); the same success into every buffer from exactly the octets used up to the full size (an
   encoder that refuses a buffer large enough for the actual encoding fails). Every shorter buffer that holds the start
   bit (from one octet short down to the octet of the start bit; among them the buffer that ends exactly at the
   alignment boundary, where only the field after the padding does not fit): FALSE, ERR_BITSTREAM_OVERFLOW (-1), the
   overflow member set, the stream position pinned (the first refused write: the padding or a field) and inside the
   buffer. CHECK, not assert: NDEBUG removes assert. The Ada twins 027_wire_test.adb / 027up_wire_test.adb check the
   full rows. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "027.h"
#ifdef WIRE_ACNV2
#include "027up.h"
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
    byte bytes[8];      /* the (end + 7) / 8 octets written */
    int firstShort;     /* the shortest buffer (octets) that holds the start bit */
    int nShort;         /* buffers firstShort .. firstShort + nShort - 1 = one octet short of the encoding */
    int shortPos[6];    /* stream position after the refused write, per short buffer */
} Row;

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
            for (int k = 0; k < w->nShort; k++) {                                         \
                const int n = w->firstShort + k;                                          \
                byte* sb = calloc((size_t)n, 1);                                          \
                int se = 77;                                                              \
                CHECK(sb != NULL);                                                        \
                BitStream_Init(&s, sb, n);                                                \
                s.currentByte = w->off / 8;                                               \
                s.currentBit = w->off % 8;                                                \
                CHECK(!T##_ACN_Encode(v, &s, &se, TRUE));                                 \
                CHECK(se == ERR_BITSTREAM_OVERFLOW);                                      \
                CHECK(s.overflow);                                                        \
                CHECK(s.currentByte * 8 + s.currentBit == w->shortPos[k]);                \
                CHECK(w->shortPos[k] <= n * 8);                                           \
                free(sb);                                                                 \
            }                                                                             \
        }                                                                                 \
    }

DEFINE_CHECK(T1)
DEFINE_CHECK(T2)
DEFINE_CHECK(T4)
DEFINE_CHECK(T6)
DEFINE_CHECK(Prm)
DEFINE_CHECK(Le)
DEFINE_CHECK(Opt)
DEFINE_CHECK(Els)
DEFINE_CHECK(PrmW)
DEFINE_CHECK(PwD)
DEFINE_CHECK(SibB)
#ifdef WIRE_ACNV2
DEFINE_CHECK(Chain)
DEFINE_CHECK(ChainW)
DEFINE_CHECK(OptX)
#endif

/* start bit, end bit, bytes, short buffers (first, count, positions) */
static const Row rows_t1[] = {
    {0, 10, {0xA0, 0x80}, 1, 1, {8}},
    {3, 10, {0x14, 0x80}, 1, 1, {8}},
    {11, 18, {0x00, 0x14, 0x80}, 2, 1, {16}},
    {19, 26, {0x00, 0x00, 0x14, 0x80}, 3, 1, {24}},
};
static const Row rows_t2[] = {
    {0, 21, {0xA0, 0x00, 0xF0}, 1, 2, {3, 16}},
    {3, 21, {0x14, 0x00, 0xF0}, 1, 2, {6, 16}},
    {11, 21, {0x00, 0x14, 0xF0}, 2, 1, {16}},
    {19, 37, {0x00, 0x00, 0x14, 0x00, 0xF0}, 3, 2, {22, 32}},
};
static const Row rows_t2a[] = {
    {0, 19, {0x20, 0x00, 0x60}, 1, 2, {3, 16}},
    {3, 19, {0x04, 0x00, 0x60}, 1, 2, {6, 16}},
    {11, 19, {0x00, 0x04, 0x60}, 2, 1, {16}},
    {19, 35, {0x00, 0x00, 0x04, 0x00, 0x60}, 3, 2, {22, 32}},
};
static const Row rows_t4[] = {
    {0, 37, {0xA0, 0x00, 0x00, 0x00, 0xF0}, 1, 4, {3, 3, 3, 32}},
    {3, 37, {0x14, 0x00, 0x00, 0x00, 0xF0}, 1, 4, {6, 6, 6, 32}},
    {11, 37, {0x00, 0x14, 0x00, 0x00, 0xF0}, 2, 3, {14, 14, 32}},
    {19, 37, {0x00, 0x00, 0x14, 0x00, 0xF0}, 3, 2, {22, 32}},
};
static const Row rows_t4abs[] = {
    {0, 35, {0xC0, 0x00, 0x00, 0x00, 0x20}, 1, 4, {3, 3, 3, 32}},
    {3, 35, {0x18, 0x00, 0x00, 0x00, 0x20}, 1, 4, {6, 6, 6, 32}},
    {11, 35, {0x00, 0x18, 0x00, 0x00, 0x20}, 2, 3, {14, 14, 32}},
    {19, 35, {0x00, 0x00, 0x18, 0x00, 0x20}, 3, 2, {22, 32}},
};
static const Row rows_t6[] = {
    {0, 23, {0xA0, 0x0D, 0x2C}, 1, 2, {8, 13}},
    {3, 23, {0x14, 0x0D, 0x2C}, 1, 2, {8, 13}},
    {11, 31, {0x00, 0x14, 0x0D, 0x2C}, 2, 2, {16, 21}},
    {19, 39, {0x00, 0x00, 0x14, 0x0D, 0x2C}, 3, 2, {24, 29}},
};
static const Row rows_prm[] = {
    {0, 22, {0xA0, 0x67, 0xA8}, 1, 2, {8, 14}},
    {3, 22, {0x14, 0x67, 0xA8}, 1, 2, {8, 14}},
    {11, 30, {0x00, 0x14, 0x67, 0xA8}, 2, 2, {16, 22}},
    {19, 38, {0x00, 0x00, 0x14, 0x67, 0xA8}, 3, 2, {24, 30}},
};
static const Row rows_le[] = {
    {0, 40, {0xC0, 0x00, 0x02, 0x00, 0x71}, 1, 4, {3, 16, 24, 32}},
    {3, 40, {0x18, 0x00, 0x02, 0x00, 0x71}, 1, 4, {6, 16, 24, 32}},
    {11, 40, {0x00, 0x18, 0x02, 0x00, 0x71}, 2, 3, {16, 24, 32}},
    {19, 56, {0x00, 0x00, 0x18, 0x00, 0x02, 0x00, 0x71}, 3, 4, {22, 32, 40, 48}},
};
static const Row rows_opt[] = {
    {0, 16, {0xD0, 0x3B}, 1, 1, {8}},
    {3, 16, {0x1A, 0x3B}, 1, 1, {8}},
    {11, 24, {0x00, 0x1A, 0x3B}, 2, 1, {16}},
    {19, 32, {0x00, 0x00, 0x1A, 0x3B}, 3, 1, {24}},
};
static const Row rows_optabs[] = {
    {0, 6, {0x5C}, 1, 0, {0}},
    {3, 9, {0x0B, 0x80}, 1, 1, {7}},
    {11, 17, {0x00, 0x0B, 0x80}, 2, 1, {15}},
    {19, 25, {0x00, 0x00, 0x0B, 0x80}, 3, 1, {23}},
};
static const Row rows_els[] = {
    {0, 30, {0xA8, 0x45, 0x00, 0x3C}, 1, 3, {8, 15, 24}},
    {3, 30, {0x15, 0x45, 0x00, 0x3C}, 1, 3, {8, 15, 24}},
    {11, 38, {0x00, 0x15, 0x45, 0x00, 0x3C}, 2, 3, {16, 23, 32}},
    {19, 46, {0x00, 0x00, 0x15, 0x45, 0x00, 0x3C}, 3, 3, {24, 31, 40}},
};
static const Row rows_prmw[] = {
    {0, 30, {0xA0, 0x00, 0x67, 0xA8}, 1, 3, {3, 16, 22}},
    {3, 30, {0x14, 0x00, 0x67, 0xA8}, 1, 3, {6, 16, 22}},
    {11, 30, {0x00, 0x14, 0x67, 0xA8}, 2, 2, {16, 22}},
    {19, 46, {0x00, 0x00, 0x14, 0x00, 0x67, 0xA8}, 3, 3, {22, 32, 38}},
};
static const Row rows_pwd[] = {
    {0, 38, {0xA0, 0x00, 0x00, 0x00, 0x78}, 1, 4, {3, 3, 3, 32}},
    {3, 38, {0x14, 0x00, 0x00, 0x00, 0x78}, 1, 4, {6, 6, 6, 32}},
    {11, 38, {0x00, 0x14, 0x00, 0x00, 0x78}, 2, 3, {14, 14, 32}},
    {19, 38, {0x00, 0x00, 0x14, 0x00, 0x78}, 3, 2, {22, 32}},
};
static const Row rows_pwda[] = {
    {0, 36, {0xC0, 0x00, 0x00, 0x00, 0x10}, 1, 4, {3, 3, 3, 32}},
    {3, 36, {0x18, 0x00, 0x00, 0x00, 0x10}, 1, 4, {6, 6, 6, 32}},
    {11, 36, {0x00, 0x18, 0x00, 0x00, 0x10}, 2, 3, {14, 14, 32}},
    {19, 36, {0x00, 0x00, 0x18, 0x00, 0x10}, 3, 2, {22, 32}},
};
static const Row rows_sibb[] = {
    {0, 19, {0xA0, 0x4E, 0x20}, 1, 2, {8, 14}},
    {3, 19, {0x14, 0x4E, 0x20}, 1, 2, {8, 14}},
    {11, 27, {0x00, 0x14, 0x4E, 0x20}, 2, 2, {16, 22}},
    {19, 35, {0x00, 0x00, 0x14, 0x4E, 0x20}, 3, 2, {24, 30}},
};
#ifdef WIRE_ACNV2
static const Row rows_chain[] = {
    {0, 16, {0xAC, 0xD5}, 1, 1, {8}},
    {3, 24, {0x15, 0x80, 0xD5}, 1, 2, {7, 16}},
    {11, 32, {0x00, 0x15, 0x80, 0xD5}, 2, 2, {15, 24}},
    {19, 40, {0x00, 0x00, 0x15, 0x80, 0xD5}, 3, 2, {23, 32}},
};
static const Row rows_chainabs[] = {
    {0, 9, {0x58, 0x00}, 1, 1, {8}},
    {3, 17, {0x0B, 0x00, 0x00}, 1, 2, {6, 16}},
    {11, 25, {0x00, 0x0B, 0x00, 0x00}, 2, 2, {14, 24}},
    {19, 33, {0x00, 0x00, 0x0B, 0x00, 0x00}, 3, 2, {22, 32}},
};
static const Row rows_chainw[] = {
    {0, 25, {0xA8, 0x00, 0x47, 0x80}, 1, 3, {6, 16, 22}},
    {3, 25, {0x15, 0x00, 0x47, 0x80}, 1, 3, {7, 16, 22}},
    {11, 41, {0x00, 0x15, 0x00, 0x00, 0x47, 0x80}, 2, 4, {15, 17, 32, 38}},
    {19, 41, {0x00, 0x00, 0x15, 0x00, 0x47, 0x80}, 3, 3, {23, 32, 38}},
};
static const Row rows_optx[] = {
    {0, 24, {0xD4, 0x00, 0x3B}, 1, 2, {7, 16}},
    {3, 24, {0x1A, 0x80, 0x3B}, 1, 2, {8, 16}},
    {11, 40, {0x00, 0x1A, 0x80, 0x00, 0x3B}, 2, 3, {16, 18, 32}},
    {19, 40, {0x00, 0x00, 0x1A, 0x80, 0x3B}, 3, 2, {24, 32}},
};
static const Row rows_optxabs[] = {
    {0, 6, {0x44}, 1, 0, {0}},
    {3, 9, {0x08, 0x80}, 1, 1, {8}},
    {11, 17, {0x00, 0x08, 0x80}, 2, 1, {16}},
    {19, 25, {0x00, 0x00, 0x08, 0x80}, 3, 1, {24}},
};
#endif

static void set_t1(T1* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->h.ch.kind = only_PRESENT; v->z = 2;
}
static void set_t2(T2* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->ch.kind = b_PRESENT; v->ch.u.b = 3; v->z = 2;
}
static void set_t2a(T2* v)
{
    memset(v, 0, sizeof *v);
    v->b = 1; v->ch.kind = a_PRESENT; v->z = 3;
}
static void set_t4(T4* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->o.exist.v = 1; v->o.v = 3; v->z = 2;
}
static void set_t4abs(T4* v)
{
    memset(v, 0, sizeof *v);
    v->b = 6; v->o.exist.v = 0; v->z = 1;
}
static void set_t6(T6* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->c.a = 0xA5; v->z = 2;
}
static void set_prm(Prm* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->p.l.nCount = 3; v->p.l.arr[0] = 1; v->p.l.arr[1] = 7; v->p.l.arr[2] = 2; v->z = 2;
}
static void set_le(Le* v)
{
    memset(v, 0, sizeof *v);
    v->b = 6; v->p.l.nCount = 2; v->p.l.arr[0] = 3; v->p.l.arr[1] = 4; v->z = 1;
}
static void set_opt(Opt* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->exist.h = 1; v->h.w.l.nCount = 1; v->h.w.l.arr[0] = 6; v->z = 3;
}
static void set_optabs(Opt* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->exist.h = 0; v->z = 3;
}
static void set_els(Els* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->items.nCount = 2; v->items.arr[0].w.l.nCount = 2; v->items.arr[0].w.l.arr[0] = 1; v->items.arr[0].w.l.arr[1] = 2;
    v->items.arr[1].w.l.nCount = 1; v->items.arr[1].w.l.arr[0] = 7;
}
static void set_prmw(PrmW* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->p.l.nCount = 3; v->p.l.arr[0] = 1; v->p.l.arr[1] = 7; v->p.l.arr[2] = 2; v->z = 2;
}
static void set_pwd(PwD* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->o.kind = ib_PRESENT; v->o.u.ib = 3; v->z = 2;
}
static void set_pwda(PwD* v)
{
    memset(v, 0, sizeof *v);
    v->b = 6; v->o.kind = ia_PRESENT; v->z = 1;
}
static void set_sibb(SibB* v)
{
    memset(v, 0, sizeof *v);
    v->b = 5; v->l.nCount = 2; v->l.arr[0] = 3; v->l.arr[1] = 4; v->z = 1;
}
#ifdef WIRE_ACNV2
static void set_chain(Chain* v)
{
    memset(v, 0, sizeof *v);
    v->pre = 5; v->first.bits = 3; v->exist.second = 1; v->second.bits = 0x55;
}
static void set_chainabs(Chain* v)
{
    memset(v, 0, sizeof *v);
    v->pre = 2; v->first.bits = 6; v->exist.second = 0;
}
static void set_chainw(ChainW* v)
{
    memset(v, 0, sizeof *v);
    v->pre = 5; v->hd.a = 2; v->l.nCount = 2; v->l.arr[0] = 1; v->l.arr[1] = 7;
}
static void set_optx(OptX* v)
{
    memset(v, 0, sizeof *v);
    v->pre = 5; v->exist.g = 1; v->g.hd.a = 2; v->g.l.nCount = 1; v->g.l.arr[0] = 6; v->z = 3;
}
static void set_optxabs(OptX* v)
{
    memset(v, 0, sizeof *v);
    v->pre = 4; v->exist.g = 0; v->z = 1;
}
#endif

#define CHECK_VALUE(T, name)                                                              \
    do {                                                                                  \
        static T v_;                                                                      \
        set_##name(&v_);                                                                  \
        check_##T(#name, &v_, rows_##name, (int)(sizeof rows_##name / sizeof rows_##name[0])); \
    } while (0)

int main(void)
{
    CHECK_VALUE(T1, t1);
    CHECK_VALUE(T2, t2);
    CHECK_VALUE(T2, t2a);
    CHECK_VALUE(T4, t4);
    CHECK_VALUE(T4, t4abs);
    CHECK_VALUE(T6, t6);
    CHECK_VALUE(Prm, prm);
    CHECK_VALUE(Le, le);
    CHECK_VALUE(Opt, opt);
    CHECK_VALUE(Opt, optabs);
    CHECK_VALUE(Els, els);
    CHECK_VALUE(PrmW, prmw);
    CHECK_VALUE(PwD, pwd);
    CHECK_VALUE(PwD, pwda);
    CHECK_VALUE(SibB, sibb);
#ifdef WIRE_ACNV2
    CHECK_VALUE(Chain, chain);
    CHECK_VALUE(Chain, chainabs);
    CHECK_VALUE(ChainW, chainw);
    CHECK_VALUE(OptX, optx);
    CHECK_VALUE(OptX, optxabs);
#endif
    printf("027: all rows OK\n");
    return 0;
}
