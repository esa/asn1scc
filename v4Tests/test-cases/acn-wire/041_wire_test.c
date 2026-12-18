/* Checks of 041.asn1 / 041.acn (run by v4Tests/scripts/runWireTests.sh, --acn-v2 only; built with -DNDEBUG and ASan /
   UBSan; Issues 398 / 325). An ACN field of a referenced type consumed inside that type and outside it (Top1: `kind`
   sizes HdrT.buf and, as an argument, One.p; Top3: a BOOLEAN selects y inside Hd and x outside; Top4: `kind` sizes
   HdrT.buf, Mid.mb and One.p, three levels; TopX14: `kind` sizes an OCTET STRING CONTAINING InnerX14, b2 and One.p:
   the CONTAINING wrapper patches the field during HdrX14's body, so b2's patch must stay checked). Before Issue 398 the inside consumer read the producer's
   AcnInsertedFieldRef formal as the value and nothing patched the field for it: the C encoder wrote `kind` = the
   outside consumer's length whatever buf held (Top1 did not compile with -Werror, Top4 not at all). Each referenced
   form has an inline twin (Top1i, Top3i, Top4i: the same component names, the field local to the PDU's function as
   master always handled it); every value is checked against the same bytes for both, which are also the legacy
   compiler's (master 4.9.235.0) for the twins. Rows: encoded from start bits 0 and 3 into a buffer of exactly
   (start + REQUIRED_BITS + 7) / 8 octets: TRUE, error code 0, end bit and bytes pinned, nothing after the end; then
   decoded from the written octets only (TRUE, Equal, end bit). Rejection rows (consumers that want other values of
   the field): FALSE, the error code (203 = ERR_ACN_DET_CONSISTENCY_MISMATCH, the patch that disagrees) and the stream
   position where the encoder stops. The Ada twin 041_wire_test.adb checks the same rows. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "041.h"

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
    static void check_##T(const char* name, const T* v, const byte* bytes, int nBits)     \
    {                                                                                     \
        static T dec;                                                                     \
        static const int offs[2] = {0, 3};                                                \
        cur_name = name;                                                                  \
        for (int r = 0; r < 2; r++) {                                                     \
            const int off = offs[r];                                                      \
            const int size = (off + T##_REQUIRED_BITS_FOR_ACN_ENCODING + 7) / 8;          \
            const int end = off + nBits;                                                  \
            const int used = (end + 7) / 8;                                               \
            byte exp[40];                                                                 \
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
    static void reject_##T(const char* name, const T* v, int errCode, int pos)            \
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
    }

/* the same values for a referenced form and its inline twin (same component names) */
#define DEFINE_FILL1(T)                                                                   \
    static const T* fill_##T(int nb, int np)                                              \
    {                                                                                     \
        static T v;                                                                       \
        memset(&v, 0, sizeof v);                                                          \
        v.hdr.v = 5;                                                                      \
        v.hdr.buf.nCount = nb;                                                            \
        for (int i = 0; i < nb; i++) v.hdr.buf.arr[i] = (byte)(0xA0 + i);                 \
        v.data.p.nCount = np;                                                             \
        for (int i = 0; i < np; i++) v.data.p.arr[i] = (byte)(0xB0 + i);                  \
        return &v;                                                                        \
    }
#define DEFINE_FILL3(T)                                                                   \
    static const T* fill_##T(int y, int x)                                                \
    {                                                                                     \
        static T v;                                                                       \
        memset(&v, 0, sizeof v);                                                          \
        v.head.a = 5;                                                                     \
        v.head.exist.y = y;                                                               \
        v.head.y = 0x5A;                                                                  \
        v.exist.x = x;                                                                    \
        v.x = 0x3C;                                                                       \
        return &v;                                                                        \
    }
#define DEFINE_FILL4(T)                                                                   \
    static const T* fill_##T(int nb, int nm, int np)                                      \
    {                                                                                     \
        static T v;                                                                       \
        memset(&v, 0, sizeof v);                                                          \
        v.m.hdr.v = 3;                                                                    \
        v.m.hdr.buf.nCount = nb;                                                          \
        for (int i = 0; i < nb; i++) v.m.hdr.buf.arr[i] = (byte)(0xA0 + i);               \
        v.m.mb.nCount = nm;                                                               \
        for (int i = 0; i < nm; i++) v.m.mb.arr[i] = (byte)(0xC0 + i);                    \
        v.data.p.nCount = np;                                                             \
        for (int i = 0; i < np; i++) v.data.p.arr[i] = (byte)(0xB0 + i);                  \
        return &v;                                                                        \
    }

DEFINE_CHECK(Top1)
DEFINE_CHECK(Top1i)
DEFINE_REJECT(Top1)
DEFINE_REJECT(Top1i)
DEFINE_FILL1(Top1)
DEFINE_FILL1(Top1i)
DEFINE_CHECK(Top3)
DEFINE_CHECK(Top3i)
DEFINE_REJECT(Top3)
DEFINE_REJECT(Top3i)
DEFINE_FILL3(Top3)
DEFINE_FILL3(Top3i)
DEFINE_CHECK(Top4)
DEFINE_CHECK(Top4i)
DEFINE_REJECT(Top4)
DEFINE_REJECT(Top4i)
DEFINE_FILL4(Top4)
DEFINE_FILL4(Top4i)
#define DEFINE_FILLX(T)                                                                   \
    static const T* fill_##T(int ns, int nb2, int np)                                     \
    {                                                                                     \
        static T v;                                                                       \
        memset(&v, 0, sizeof v);                                                          \
        v.hdr.v = 5;                                                                      \
        v.hdr.buf.a = 0x81;                                                               \
        v.hdr.buf.s.nCount = ns;                                                          \
        for (int i = 0; i < ns; i++) v.hdr.buf.s.arr[i] = (asn1SccUint)(0x11 * (i + 1));  \
        v.hdr.b2.nCount = nb2;                                                            \
        for (int i = 0; i < nb2; i++) v.hdr.b2.arr[i] = (byte)(0xC0 + i);                 \
        v.data.p.nCount = np;                                                             \
        for (int i = 0; i < np; i++) v.data.p.arr[i] = (byte)(0xB0 + i);                  \
        return &v;                                                                        \
    }
DEFINE_CHECK(TopX14)
DEFINE_CHECK(TopX14i)
DEFINE_REJECT(TopX14)
DEFINE_REJECT(TopX14i)
DEFINE_FILLX(TopX14)
DEFINE_FILLX(TopX14i)

#define ROW1(name, nb, np, bytes, nBits)                                                  \
    do {                                                                                  \
        check_Top1(name, fill_Top1(nb, np), bytes, nBits);                                \
        check_Top1i(name " (inline twin)", fill_Top1i(nb, np), bytes, nBits);             \
    } while (0)
#define ROW3(name, y, x, bytes, nBits)                                                    \
    do {                                                                                  \
        check_Top3(name, fill_Top3(y, x), bytes, nBits);                                  \
        check_Top3i(name " (inline twin)", fill_Top3i(y, x), bytes, nBits);               \
    } while (0)
#define ROWX(name, ns, nb2, np, bytes, nBits)                                            \
    do {                                                                                  \
        check_TopX14(name, fill_TopX14(ns, nb2, np), bytes, nBits);                       \
        check_TopX14i(name " (inline twin)", fill_TopX14i(ns, nb2, np), bytes, nBits);    \
    } while (0)
#define ROW4(name, nb, nm, np, bytes, nBits)                                              \
    do {                                                                                  \
        check_Top4(name, fill_Top4(nb, nm, np), bytes, nBits);                            \
        check_Top4i(name " (inline twin)", fill_Top4i(nb, nm, np), bytes, nBits);         \
    } while (0)

int main(void)
{
    /* Top1: kind (8 bits), v (3), buf (kind octets), p (kind octets); master wrote kind = p's length */
    ROW1("Top1 3/3", 3, 3, ((const byte[]){0x03, 0xB4, 0x14, 0x34, 0x56, 0x16, 0x36, 0x40}), 59);
    ROW1("Top1 0/0", 0, 0, ((const byte[]){0x00, 0xA0}), 11);
    ROW1("Top1 1/1", 1, 1, ((const byte[]){0x01, 0xB4, 0x16, 0x00}), 27);
    ROW1("Top1 10/10", 10, 10,
         ((const byte[]){0x0A, 0xB4, 0x14, 0x34, 0x54, 0x74, 0x94, 0xB4, 0xD4, 0xF5, 0x15,
                         0x36, 0x16, 0x36, 0x56, 0x76, 0x96, 0xB6, 0xD6, 0xF7, 0x17, 0x20}), 171);
    /* buf and p of other lengths: p's patch (after One) disagrees with buf's (at the end of HdrT) */
    reject_Top1("Top1 3/2", fill_Top1(3, 2), ERR_ACN_DET_CONSISTENCY_MISMATCH, 51);
    reject_Top1("Top1 2/3", fill_Top1(2, 3), ERR_ACN_DET_CONSISTENCY_MISMATCH, 51);
    reject_Top1("Top1 0/1", fill_Top1(0, 1), ERR_ACN_DET_CONSISTENCY_MISMATCH, 19);
    reject_Top1i("Top1i 3/2", fill_Top1i(3, 2), ERR_ACN_DET_CONSISTENCY_MISMATCH, 51);
    reject_Top1i("Top1i 2/3", fill_Top1i(2, 3), ERR_ACN_DET_CONSISTENCY_MISMATCH, 51);
    reject_Top1i("Top1i 0/1", fill_Top1i(0, 1), ERR_ACN_DET_CONSISTENCY_MISMATCH, 19);

    /* Top3: p (1 bit), a (3), [y (8)], [x (8)] */
    ROW3("Top3 y and x absent", 0, 0, ((const byte[]){0x50}), 4);
    ROW3("Top3 y and x present", 1, 1, ((const byte[]){0xD5, 0xA3, 0xC0}), 20);
    reject_Top3("Top3 y absent, x present", fill_Top3(0, 1), ERR_ACN_DET_CONSISTENCY_MISMATCH, 12);
    reject_Top3("Top3 y present, x absent", fill_Top3(1, 0), ERR_ACN_DET_CONSISTENCY_MISMATCH, 12);
    /* the twin computes p before encoding (master's local-field update), rejecting at once */
    reject_Top3i("Top3i y absent, x present", fill_Top3i(0, 1), ERR_ACN_ENCODE_UPDATE_TOP3I_HEAD_P, 0);
    reject_Top3i("Top3i y present, x absent", fill_Top3i(1, 0), ERR_ACN_ENCODE_UPDATE_TOP3I_HEAD_P, 0);

    /* Top4: kind (8 bits), v (3), buf, mb, p (kind octets each) */
    ROW4("Top4 3/3/3", 3, 3, 3,
         ((const byte[]){0x03, 0x74, 0x14, 0x34, 0x58, 0x18, 0x38, 0x56, 0x16, 0x36, 0x40}), 83);
    ROW4("Top4 0/0/0", 0, 0, 0, ((const byte[]){0x00, 0x60}), 11);
    ROW4("Top4 1/1/1", 1, 1, 1, ((const byte[]){0x01, 0x74, 0x18, 0x16, 0x00}), 35);
    ROW4("Top4 10/10/10", 10, 10, 10,
         ((const byte[]){0x0A, 0x74, 0x14, 0x34, 0x54, 0x74, 0x94, 0xB4, 0xD4, 0xF5, 0x15, 0x38, 0x18, 0x38, 0x58, 0x78,
                         0x98, 0xB8, 0xD8, 0xF9, 0x19, 0x36, 0x16, 0x36, 0x56, 0x76, 0x96, 0xB6, 0xD6, 0xF7, 0x17, 0x20}),
         251);
    /* inner (buf) != middle (mb): Mid's patch for mb, after mb, disagrees (Top4 stops inside Mid) */
    reject_Top4("Top4 2/3/3", fill_Top4(2, 3, 3), ERR_ACN_DET_CONSISTENCY_MISMATCH, 51);
    reject_Top4("Top4 3/2/3", fill_Top4(3, 2, 3), ERR_ACN_DET_CONSISTENCY_MISMATCH, 51);
    reject_Top4("Top4 3/2/2", fill_Top4(3, 2, 2), ERR_ACN_DET_CONSISTENCY_MISMATCH, 51);
    /* inner == middle != outer (p): Top4's patch for p, after One */
    reject_Top4("Top4 3/3/2", fill_Top4(3, 3, 2), ERR_ACN_DET_CONSISTENCY_MISMATCH, 75);
    reject_Top4("Top4 2/2/3", fill_Top4(2, 2, 3), ERR_ACN_DET_CONSISTENCY_MISMATCH, 67);
    /* the twin patches every consumer at the end of Top4i */
    reject_Top4i("Top4i 2/3/3", fill_Top4i(2, 3, 3), ERR_ACN_DET_CONSISTENCY_MISMATCH, 75);
    reject_Top4i("Top4i 3/2/3", fill_Top4i(3, 2, 3), ERR_ACN_DET_CONSISTENCY_MISMATCH, 75);
    reject_Top4i("Top4i 3/2/2", fill_Top4i(3, 2, 2), ERR_ACN_DET_CONSISTENCY_MISMATCH, 67);
    reject_Top4i("Top4i 3/3/2", fill_Top4i(3, 3, 2), ERR_ACN_DET_CONSISTENCY_MISMATCH, 75);
    reject_Top4i("Top4i 2/2/3", fill_Top4i(2, 2, 3), ERR_ACN_DET_CONSISTENCY_MISMATCH, 67);

    /* TopX14: kind (8 bits), v (3), buf (kind octets: a, s length (3 bits), s items, padding), b2, p (kind octets) */
    ROWX("TopX14 0/2/2", 0, 2, 2, ((const byte[]){0x02, 0xB0, 0x20, 0x18, 0x18, 0x36, 0x16, 0x20}), 59);
    ROWX("TopX14 1/3/3", 1, 3, 3,
         ((const byte[]){0x03, 0xB0, 0x24, 0x44, 0x18, 0x18, 0x38, 0x56, 0x16, 0x36, 0x40}), 83);
    ROWX("TopX14 4/6/6", 4, 6, 6,
         ((const byte[]){0x06, 0xB0, 0x30, 0x44, 0x88, 0xCD, 0x10, 0x18, 0x18, 0x38, 0x58, 0x78, 0x98, 0xB6, 0x16, 0x36,
                         0x56, 0x76, 0x96, 0xA0}), 155);
    /* b2 disagrees with the contents' length (3 octets): b2's patch, inside HdrX14 after b2, rejects */
    reject_TopX14("TopX14 1/2/3", fill_TopX14(1, 2, 3), ERR_ACN_DET_CONSISTENCY_MISMATCH, 51);
    reject_TopX14("TopX14 1/2/2", fill_TopX14(1, 2, 2), ERR_ACN_DET_CONSISTENCY_MISMATCH, 51);
    reject_TopX14("TopX14 0/3/2", fill_TopX14(0, 3, 2), ERR_ACN_DET_CONSISTENCY_MISMATCH, 51);
    /* contents = b2 != p: TopX14's patch for p, after One */
    reject_TopX14("TopX14 1/3/2", fill_TopX14(1, 3, 2), ERR_ACN_DET_CONSISTENCY_MISMATCH, 75);
    /* the twin patches every consumer at the end of TopX14i */
    reject_TopX14i("TopX14i 1/2/3", fill_TopX14i(1, 2, 3), ERR_ACN_DET_CONSISTENCY_MISMATCH, 75);
    reject_TopX14i("TopX14i 1/2/2", fill_TopX14i(1, 2, 2), ERR_ACN_DET_CONSISTENCY_MISMATCH, 67);
    reject_TopX14i("TopX14i 0/3/2", fill_TopX14i(0, 3, 2), ERR_ACN_DET_CONSISTENCY_MISMATCH, 67);
    reject_TopX14i("TopX14i 1/3/2", fill_TopX14i(1, 3, 2), ERR_ACN_DET_CONSISTENCY_MISMATCH, 75);

    printf("acn-wire 041: all rows passed\n");
    return 0;
}
