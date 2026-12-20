/* Checks of 017.asn1 (run by v4Tests/scripts/runWireTests.sh, generated without and with -eee 1: the same rows hold for
   both builds; ASan / UBSan; Issues 461 / 462): uPER ENUMERATED items are written as their enumeration index, X.691
   13.1, cross-checked with asn1tools 0.169 (constraints removed: no constraint on an ENUMERATED is PER-visible).
   - OK rows: encoded bytes and number of bits pinned, decoded back from the written octets (same value and position).
     Before, B / N / K / F / S / CH / SO were written with the declaration position of the item (e.g. B b1 00, expected
     80), and with -eee C / G were written with the position among the valid items (G g2 00, expected 40): the values
     array of a constrained new type held only the valid items while its count and the index bound counted every item.
   - ENC rows: a value the constraints exclude is rejected by the encoder with the validator's code, nothing written.
   - DEC rows: a one-octet stream decoded from bit 0: the value and the position after it, or FALSE with the error code
     and the position after the decoder. Every index of the constrained types A, D, C, G, F, D2, F2 is decoded (an item
     the constraint excludes: the validator's code of the type that excludes it; index 3 of a 3-item type: the decoder's
     code); before, with -eee, the values array / count / index bound of A did not match, and the index of A / D
     counted only the valid items. */
#include <stdio.h>
#include <string.h>

#include "017.h"

static int failures = 0;

#define CHECK(c)                                                                          \
    do {                                                                                  \
        if (!(c)) {                                                                       \
            fprintf(stderr, "%s:%d: check failed: %s\n", __FILE__, __LINE__, #c);         \
            failures++;                                                                   \
        }                                                                                 \
    } while (0)

#define POS(s) ((s).currentByte * 8 + (s).currentBit)

/* every encoding of 017 fits in one octet (O: no bits, REQUIRED_BYTES 0) */
#define BUF_LEN(T) (T##_REQUIRED_BYTES_FOR_ENCODING > 0 ? T##_REQUIRED_BYTES_FOR_ENCODING : 1)

/* encode v (constraints checked): nBits bits, the octet b0; decoded back from the written octets: v, position nBits */
#define OK(T, v, nBits, b0)                                                               \
    do {                                                                                  \
        byte buf_[1] = {0};                                                               \
        T val_ = v;                                                                       \
        T dec_;                                                                           \
        BitStream s_;                                                                     \
        int e_ = -1;                                                                      \
        CHECK(T##_REQUIRED_BITS_FOR_ENCODING >= (nBits));                                 \
        CHECK(BUF_LEN(T) == 1);                                                           \
        BitStream_Init(&s_, buf_, 1);                                                     \
        CHECK(T##_Encode(&val_, &s_, &e_, TRUE));                                         \
        CHECK(e_ == 0);                                                                   \
        CHECK(POS(s_) == (nBits));                                                        \
        CHECK(buf_[0] == (b0));                                                           \
        BitStream_AttachBuffer(&s_, buf_, 1);                                             \
        memset(&dec_, 0, sizeof dec_);                                                    \
        e_ = -1;                                                                          \
        CHECK(T##_Decode(&dec_, &s_, &e_));                                               \
        CHECK(e_ == 0);                                                                   \
        CHECK(T##_Equal(&val_, &dec_));                                                   \
        CHECK(POS(s_) == (nBits));                                                        \
    } while (0)

/* encode v (constraints checked): FALSE with the code ERR, nothing written */
#define ENC(T, v, ERR)                                                                    \
    do {                                                                                  \
        byte buf_[1] = {0};                                                               \
        T val_ = v;                                                                       \
        BitStream s_;                                                                     \
        int e_ = 0;                                                                       \
        BitStream_Init(&s_, buf_, 1);                                                     \
        CHECK(!T##_Encode(&val_, &s_, &e_, TRUE));                                        \
        CHECK(e_ == (ERR));                                                               \
        CHECK(POS(s_) == 0);                                                              \
        CHECK(buf_[0] == 0);                                                              \
    } while (0)

/* decode the octet b0: the value v at position nPos */
#define DEC_OK(T, b0, v, nPos)                                                            \
    do {                                                                                  \
        byte buf_[1] = {(b0)};                                                            \
        T exp_ = v;                                                                       \
        T dec_;                                                                           \
        BitStream s_;                                                                     \
        int e_ = -1;                                                                      \
        BitStream_AttachBuffer(&s_, buf_, 1);                                             \
        memset(&dec_, 0, sizeof dec_);                                                    \
        CHECK(T##_Decode(&dec_, &s_, &e_));                                               \
        CHECK(e_ == 0);                                                                   \
        CHECK(T##_Equal(&exp_, &dec_));                                                   \
        CHECK(POS(s_) == (nPos));                                                         \
    } while (0)

/* decode the octet b0: FALSE with the code ERR at position nPos */
#define DEC_REJ(T, b0, ERR, nPos)                                                         \
    do {                                                                                  \
        byte buf_[1] = {(b0)};                                                            \
        T dec_;                                                                           \
        BitStream s_;                                                                     \
        int e_ = 0;                                                                       \
        BitStream_AttachBuffer(&s_, buf_, 1);                                             \
        memset(&dec_, 0, sizeof dec_);                                                    \
        CHECK(!T##_Decode(&dec_, &s_, &e_));                                              \
        CHECK(e_ == (ERR));                                                               \
        CHECK(POS(s_) == (nPos));                                                         \
    } while (0)

#define SV(f, x_, y_, z_) ((S){.flag = (f), .x = (x_), .y = (y_), .z = (z_)})
#define S2V(x_, z_, y_, v_) ((S2){.x = (x_), .z = (z_), .y = (y_), .v = (v_)})
#define CHB(b_) ((CH){.kind = cb_PRESENT, .u = {.cb = (b_)}})
#define CHN(n_) ((CH){.kind = cn_PRESENT, .u = {.cn = (n_)}})

int main(void)
{
    SO so1 = {1, {n1, n1, n1}};
    SO so3 = {3, {n2, n3, n4}};
    SO so2 = {2, {n4, n1, n1}};

    /* values out of declaration order: index = position after sorting by value (B: b2(1) 0, b3(3) 1, b1(5) 2) */
    OK(B, b1, 2, 0x80);
    OK(B, b2, 2, 0x00);
    OK(B, b3, 2, 0x40);
    DEC_REJ(B, 0xc0, ERR_UPER_DECODE_B, 2);
    /* a negative value (n2(-5) 0, n4(0) 1, n3(7) 2, n1(100) 3; every 2-bit index is an item) */
    OK(N, n1, 2, 0xc0);
    OK(N, n2, 2, 0x00);
    OK(N, n3, 2, 0x80);
    OK(N, n4, 2, 0x40);
    /* automatic numbering: k1 0, k3 1, k2(10) */
    OK(K, k1, 2, 0x00);
    OK(K, k2, 2, 0x80);
    OK(K, k3, 2, 0x40);
    DEC_REJ(K, 0xc0, ERR_UPER_DECODE_K, 2);

    /* constrained new types: the index counts every item (A: a3 excluded, still index 2) */
    OK(A, a1, 2, 0x00);
    OK(A, a2, 2, 0x40);
    ENC(A, a3, ERR_A);
    DEC_OK(A, 0x00, a1, 2);
    DEC_OK(A, 0x40, a2, 2);
    DEC_REJ(A, 0x80, ERR_A, 2);
    DEC_REJ(A, 0xc0, ERR_UPER_DECODE_A, 2);
    OK(D, a1, 2, 0x00);
    OK(D, a2, 2, 0x40);
    ENC(D, a3, ERR_A);
    DEC_OK(D, 0x00, a1, 2);
    DEC_OK(D, 0x40, a2, 2);
    DEC_REJ(D, 0x80, ERR_A, 2);
    DEC_REJ(D, 0xc0, ERR_UPER_DECODE_A, 2);
    OK(G, g2, 2, 0x40);
    OK(G, g3, 2, 0x80);
    ENC(G, g1, ERR_G);
    ENC(G, g4, ERR_G);
    DEC_REJ(G, 0x00, ERR_G, 2);
    DEC_OK(G, 0x40, g2, 2);
    DEC_OK(G, 0x80, g3, 2);
    DEC_REJ(G, 0xc0, ERR_G, 2);
    /* C: c4(0) 0, c2(1) 1, c3(3) 2, c1(5) 3; valid c1, c3 */
    OK(C, c1, 2, 0xc0);
    OK(C, c3, 2, 0x80);
    ENC(C, c2, ERR_C);
    ENC(C, c4, ERR_C);
    DEC_REJ(C, 0x00, ERR_C, 2);
    DEC_REJ(C, 0x40, ERR_C, 2);
    DEC_OK(C, 0x80, c3, 2);
    DEC_OK(C, 0xc0, c1, 2);

    /* subtypes: F ::= B (b1 | b2), F2 ::= F (b1), D2 ::= A (a1); an item is rejected with the code of the type whose
       constraint excludes it (the subtype's own check runs after its parent's) */
    OK(F, b1, 2, 0x80);
    OK(F, b2, 2, 0x00);
    ENC(F, b3, ERR_F_2);
    DEC_OK(F, 0x00, b2, 2);
    DEC_REJ(F, 0x40, ERR_F_2, 2);
    DEC_OK(F, 0x80, b1, 2);
    DEC_REJ(F, 0xc0, ERR_UPER_DECODE_F, 2);
    OK(F2, b1, 2, 0x80);
    ENC(F2, b2, ERR_F2_2_2);
    ENC(F2, b3, ERR_F_2);
    DEC_REJ(F2, 0x00, ERR_F2_2_2, 2);
    DEC_REJ(F2, 0x40, ERR_F_2, 2);
    DEC_OK(F2, 0x80, b1, 2);
    DEC_REJ(F2, 0xc0, ERR_UPER_DECODE_F2, 2);
    OK(D2, a1, 2, 0x00);
    ENC(D2, a2, ERR_D2_2);
    ENC(D2, a3, ERR_A);
    DEC_OK(D2, 0x00, a1, 2);
    DEC_REJ(D2, 0x40, ERR_D2_2, 2);
    DEC_REJ(D2, 0x80, ERR_A, 2);
    DEC_REJ(D2, 0xc0, ERR_UPER_DECODE_D2, 2);

    /* one item: no bits */
    OK(O, o1, 0, 0x00);
    DEC_OK(O, 0xff, o1, 0);

    /* components */
    OK(S, SV(TRUE, b1, n1, k2), 7, 0xdc);
    OK(S, SV(FALSE, b2, n2, k3), 7, 0x02);
    OK(S, SV(TRUE, b3, n4, k1), 7, 0xa8);
    /* S2: x A (a1), z ENUMERATED { zp(3), zq(1), zr(2) } (zp | zq) (zq 0, zr 1, zp 2), y D, v A */
    OK(S2, S2V(a1, zp, a2, a1), 8, 0x24);
    OK(S2, S2V(a1, zq, a1, a2), 8, 0x01);
    ENC(S2, S2V(a2, zp, a1, a1), ERR_S2_X_2);
    ENC(S2, S2V(a1, zr, a1, a1), ERR_S2_Z);
    ENC(S2, S2V(a1, zp, a3, a1), ERR_A);
    ENC(S2, S2V(a1, zp, a1, a3), ERR_A);
    DEC_REJ(S2, 0x40, ERR_S2_X_2, 8);
    DEC_REJ(S2, 0x10, ERR_S2_Z, 8);
    DEC_REJ(S2, 0x30, ERR_UPER_DECODE_S2_Z, 4);
    DEC_REJ(S2, 0x08, ERR_A, 6);
    DEC_REJ(S2, 0x02, ERR_A, 8);
    OK(CH, CHB(b1), 3, 0x40);
    OK(CH, CHB(b3), 3, 0x20);
    OK(CH, CHN(n1), 3, 0xe0);
    OK(CH, CHN(n2), 3, 0x80);
    DEC_REJ(CH, 0x60, ERR_UPER_DECODE_B, 3);
    OK(SO, so1, 4, 0x30);
    OK(SO, so3, 8, 0x89);
    OK(SO, so2, 6, 0x5c);

    if (failures != 0) {
        fprintf(stderr, "uper-wire 017: %d checks failed\n", failures);
        return 1;
    }
    printf("uper-wire 017: all checks passed\n");
    return 0;
}
