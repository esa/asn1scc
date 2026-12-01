/* Checks of 025.asn1 / 025.acn (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2, built with -DNDEBUG and
   ASan / UBSan; Issue 246, ACN wire change): a WITH COMPONENTS that reaches a CHOICE through an outer WITH COMPONENT(S)
   now applies to the CHOICE's ACN encoding, as the same constraint on an alias (ChAbs) and a nested SEQUENCE mark did:
   an ALWAYS ABSENT alternative has no index value and no arm, a SIZE pushed into an alternative fixes its length. Each
   value is encoded with ACN from bit 0 into a heap buffer of exactly REQUIRED_BYTES and from bit 3 into one of exactly
   (3 + REQUIRED_BITS + 7) / 8 octets: result, error code, end bit position and bytes pinned (from bit 3 the bit-0
   bytes shifted by 3; the octets after the end stay zero), REQUIRED_BITS pinned; then decoded from the written octets
   only (Equal, end position). Rejected rows (i108b rule: code and position): a value that selects an ABSENT
   alternative, encoded checked (the validator's code, nothing written) and unchecked (the CHOICE's error code, the
   position after what precedes the CHOICE). Master (4.9.181.0) kept the index over all alternatives: W1 {c y:TRUE, k 5}
   was 6 bits D4, WS {c o:'ABCD'H, k 5} 23 bits 35 79 AA (index + 2-bit length), REQUIRED_BITS W1 8, WS 39, W3L 9,
   WCC 5, WL 9, WR 8, WU 8, WB 170, Pdu 182, WD 9, WP 10, WZ 41, WQ 9, WF 40 (W2P 10 on both). Decode rejections (WD / WP / WZ / WQ): a stream
   whose determinant / index / size field selects an ABSENT alternative or a size outside the pushed SIZE, the CHOICE's
   code (WD: ERR_INVALID_ENUM_VALUE) and the position right after that field. CHECK, not assert: NDEBUG removes assert. The Ada twin 025_wire_test.adb
   checks the same rows (byte equality of C and Ada). */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "025.h"

#define CHECK(c)                                                                          \
    do {                                                                                  \
        if (!(c)) {                                                                       \
            fprintf(stderr, "%s:%d: check failed: %s\n", __FILE__, __LINE__, #c);         \
            abort();                                                                      \
        }                                                                                 \
    } while (0)

/* src (nBits bits) shifted right by off bits into dst ((off + nBits + 7) / 8 octets, the rest zero) */
static void shifted(const byte* src, int nBits, int off, byte* dst)
{
    int n = (off + nBits + 7) / 8;
    memset(dst, 0, (size_t)n);
    for (int i = 0; i < nBits; i++) {
        if (src[i / 8] & (0x80 >> (i % 8))) {
            dst[(off + i) / 8] |= (byte)(0x80 >> ((off + i) % 8));
        }
    }
}

/* encode v from bit OFF into exactly the octets REQUIRED_BITS needs from there: nBits bits, the bytes `expected`
   shifted by OFF; decode from the written octets only */
#define ROUND_TRIP(T, OFF, v, reqBits, expected, nBits)                                   \
    do {                                                                                  \
        const int size_ = ((OFF) + T##_REQUIRED_BITS_FOR_ACN_ENCODING + 7) / 8;           \
        const int used_ = ((OFF) + (nBits) + 7) / 8;                                      \
        byte* buf_ = calloc((size_t)size_, 1);                                            \
        byte exp_[16];                                                                    \
        static T dec_;                                                                    \
        BitStream s_;                                                                     \
        int e_ = 0;                                                                       \
        CHECK(buf_ != NULL);                                                              \
        CHECK(T##_REQUIRED_BITS_FOR_ACN_ENCODING == (reqBits));                           \
        CHECK((OFF) != 0 || size_ == T##_REQUIRED_BYTES_FOR_ACN_ENCODING);                \
        CHECK((nBits) <= (reqBits));                                                      \
        CHECK(sizeof(expected) == ((nBits) + 7) / 8);                                     \
        CHECK(used_ <= (int)sizeof exp_);                                                 \
        shifted((expected), (nBits), (OFF), exp_);                                        \
        BitStream_Init(&s_, buf_, size_);                                                 \
        s_.currentBit = (OFF);                                                            \
        CHECK(T##_ACN_Encode(&(v), &s_, &e_, TRUE));                                      \
        CHECK(e_ == 0);                                                                   \
        CHECK(s_.currentByte * 8 + s_.currentBit == (OFF) + (nBits));                     \
        CHECK(memcmp(buf_, exp_, (size_t)used_) == 0);                                    \
        for (int k_ = used_; k_ < size_; k_++) {                                          \
            CHECK(buf_[k_] == 0); /* nothing written after the end position */            \
        }                                                                                 \
        BitStream_AttachBuffer(&s_, buf_, used_);                                         \
        s_.currentBit = (OFF);                                                            \
        memset(&dec_, 0, sizeof dec_);                                                    \
        CHECK(T##_ACN_Decode(&dec_, &s_, &e_));                                           \
        CHECK(e_ == 0);                                                                   \
        CHECK(T##_Equal(&(v), &dec_));                                                    \
        CHECK(s_.currentByte * 8 + s_.currentBit == (OFF) + (nBits));                     \
        free(buf_);                                                                       \
    } while (0)

#define ROW(T, v, reqBits, expected, nBits)                                               \
    do {                                                                                  \
        ROUND_TRIP(T, 0, v, reqBits, expected, nBits);                                    \
        ROUND_TRIP(T, 3, v, reqBits, expected, nBits);                                    \
    } while (0)

/* encode v (checked or not) into exactly REQUIRED_BYTES: FALSE, error code err, end bit position pos */
#define ENC_REJECT(T, v, check, err, pos)                                                 \
    do {                                                                                  \
        byte* buf_ = calloc(T##_REQUIRED_BYTES_FOR_ACN_ENCODING, 1);                      \
        BitStream s_;                                                                     \
        int e_ = 0;                                                                       \
        CHECK(buf_ != NULL);                                                              \
        BitStream_Init(&s_, buf_, T##_REQUIRED_BYTES_FOR_ACN_ENCODING);                   \
        CHECK(!T##_ACN_Encode(&(v), &s_, &e_, (check)));                                  \
        CHECK(e_ == (err));                                                               \
        CHECK(s_.currentByte * 8 + s_.currentBit == (pos));                               \
        free(buf_);                                                                       \
    } while (0)

/* decode src (zero-padded to exactly REQUIRED_BYTES): FALSE, error code err, end bit position pos */
#define DEC_REJECT(T, src, err, pos)                                                      \
    do {                                                                                  \
        byte* buf_ = calloc(T##_REQUIRED_BYTES_FOR_ACN_ENCODING, 1);                      \
        static T dec_;                                                                    \
        BitStream s_;                                                                     \
        int e_ = 0;                                                                       \
        CHECK(buf_ != NULL);                                                              \
        CHECK(sizeof(src) <= T##_REQUIRED_BYTES_FOR_ACN_ENCODING);                        \
        memcpy(buf_, (src), sizeof(src));                                                 \
        BitStream_AttachBuffer(&s_, buf_, T##_REQUIRED_BYTES_FOR_ACN_ENCODING);           \
        CHECK(!T##_ACN_Decode(&dec_, &s_, &e_));                                          \
        CHECK(e_ == (err));                                                               \
        CHECK(s_.currentByte * 8 + s_.currentBit == (pos));                               \
        free(buf_);                                                                       \
    } while (0)

/* The CHOICE's error codes of WP / WZ: legacy names; --acn-v2 (-DWIRE_ACNV2) declares them in 025.c (specialised
   functions), so the numbers are pinned. */
#ifdef WIRE_ACNV2
#define WP_DEC_C 700
#define WP_ENC_C 699
#define WZ_DEC_C_O 776
#else
#define WP_DEC_C ERR_ACN_DECODE_WP_C
#define WP_ENC_C ERR_ACN_ENCODE_WP_C
#define WZ_DEC_C_O ERR_ACN_DECODE_WZ_C_O
#endif

int main(void)
{
    /* W1: c (WITH COMPONENTS {x ABSENT}) through the outer WITH COMPONENTS: c has one possible alternative, no index;
       = the alias form InA (c ChAbs) */
    static W1 w1;
    static InA ina;
    static const byte w1a[] = {0xA8};
    w1.c.kind = Ch_y_PRESENT;
    w1.c.u.y = TRUE;
    w1.k = 5;
    ROW(W1, w1, 5, w1a, 5);
    ina.c.kind = Ch_y_PRESENT;
    ina.c.u.y = TRUE;
    ina.k = 5;
    ROW(InA, ina, 5, w1a, 5);
    /* the ABSENT alternative: the validator rejects (nothing written); unchecked, the CHOICE's error code */
    w1.c.kind = Ch_x_PRESENT;
    w1.c.u.x = 3;
    ENC_REJECT(W1, w1, TRUE, ERR_W1_2, 0);
    ENC_REJECT(W1, w1, FALSE, ERR_ACN_ENCODE_W1_C, 0);

    /* WS: o (SIZE(2)) pushed into the alternative: index (1 bit), o without length (16 bits), k */
    static WS ws;
    static const byte wsa[] = {0x55, 0xE6, 0xA8};
    ws.c.kind = ChO_o_PRESENT;
    ws.c.u.o.nCount = 2;
    ws.c.u.o.arr[0] = 0xAB;
    ws.c.u.o.arr[1] = 0xCD;
    ws.k = 5;
    ROW(WS, ws, 21, wsa, 21);

    /* W3L: three levels (Mid.i.c) */
    static W3L w3l;
    static const byte w3la[] = {0x4C};
    w3l.i.c.kind = Ch_y_PRESENT;
    w3l.i.c.u.y = FALSE;
    w3l.i.k = 9;
    w3l.z = TRUE;
    ROW(W3L, w3l, 6, w3la, 6);
    w3l.i.c.kind = Ch_x_PRESENT;
    w3l.i.c.u.x = 0;
    ENC_REJECT(W3L, w3l, TRUE, ERR_W3L_2, 0);
    ENC_REJECT(W3L, w3l, FALSE, ERR_ACN_ENCODE_W3L_I_C, 0);

    /* WCC: a CHOICE in a CHOICE (u (WITH COMPONENTS {x ABSENT})): WCC keeps its own index, u has none */
    static WCC wcc;
    static const byte wcca[] = {0x40};
    static const byte wccb[] = {0xC0};
    wcc.kind = u_PRESENT;
    wcc.u.u.kind = Ch_y_PRESENT;
    wcc.u.u.u.y = TRUE;
    ROW(WCC, wcc, 3, wcca, 2);
    wcc.kind = Ch2_v_PRESENT;
    wcc.u.v = 2;
    ROW(WCC, wcc, 3, wccb, 3);

    /* WL: SEQUENCE OF element (WITH COMPONENT (WITH COMPONENTS {x ABSENT})): length (1 bit), elements without index */
    static WL wl;
    static const byte wla[] = {0xC0};
    wl.nCount = 2;
    wl.arr[0].kind = Ch_y_PRESENT;
    wl.arr[0].u.y = TRUE;
    wl.arr[1].kind = Ch_y_PRESENT;
    wl.arr[1].u.y = FALSE;
    ROW(WL, wl, 3, wla, 3);
    wl.arr[1].kind = Ch_x_PRESENT;
    wl.arr[1].u.x = 1;
    ENC_REJECT(WL, wl, TRUE, ERR_WL_2, 0);
    /* unchecked: the length and element 0 are written first */
    ENC_REJECT(WL, wl, FALSE, ERR_ACN_ENCODE_WL_ELM, 2);

    /* WR: three alternatives, x ABSENT: the surviving selectors are renumbered (y = 0, w = 1, 1 bit; were 01 / 10) */
    static WR wr;
    static const byte wra[] = {0xF8};
    static const byte wrb[] = {0x28};
    wr.h = 7;
    wr.c.kind = Ch3_w_PRESENT;
    wr.c.u.w = 2;
    ROW(WR, wr, 6, wra, 6);
    wr.h = 1;
    wr.c.kind = Ch3_y_PRESENT;
    wr.c.u.y = TRUE;
    ROW(WR, wr, 6, wrb, 5);
    wr.h = 5;
    wr.c.kind = Ch3_x_PRESENT;
    wr.c.u.x = 1;
    ENC_REJECT(WR, wr, TRUE, ERR_WR_2, 0);
    /* unchecked: h (3 bits) is written before the CHOICE rejects */
    ENC_REJECT(WR, wr, FALSE, ERR_ACN_ENCODE_WR_C, 3);

    /* WU: a union in the pushed constraint whose branches both exclude w: {x, y} remain (1-bit index) */
    static WU wu;
    static const byte wua[] = {0x58};
    static const byte wub[] = {0x0A};
    wu.h = 2;
    wu.c.kind = Ch3_y_PRESENT;
    wu.c.u.y = TRUE;
    ROW(WU, wu, 7, wua, 5);
    wu.h = 0;
    wu.c.kind = Ch3_x_PRESENT;
    wu.c.u.x = 5;
    ROW(WU, wu, 7, wub, 7);
    wu.c.kind = Ch3_w_PRESENT;
    wu.c.u.w = 3;
    ENC_REJECT(WU, wu, TRUE, ERR_WU_2, 0);
    ENC_REJECT(WU, wu, FALSE, ERR_ACN_ENCODE_WU_C, 3);

    /* WB: big OCTET STRING (SIZE(0..20)) ABSENT: the type shrinks from 170 to 7 bits; Pdu holds it in an
       OCTET STRING (CONTAINING WB): the region becomes one fixed octet (was an embedded length, 182 bits) */
    static WB wb;
    static Pdu pdu;
    static const byte wba[] = {0x86};
    wb.c.kind = ChB_x_PRESENT;
    wb.c.u.x = 4;
    wb.k = 3;
    ROW(WB, wb, 7, wba, 7);
    pdu.o = wb;
    pdu.z = TRUE;
    {
        /* legacy (temporary buffer) and --acn-v2 (padding) both give the region its whole octet */
        static const byte pdua[] = {0x86, 0x80};
        ROW(Pdu, pdu, 9, pdua, 9);
    }
    wb.c.kind = big_PRESENT;
    wb.c.u.big.nCount = 1;
    wb.c.u.big.arr[0] = 0x11;
    ENC_REJECT(WB, wb, TRUE, ERR_WB_2, 0);
    ENC_REJECT(WB, wb, FALSE, ERR_ACN_ENCODE_WB_C, 0);

    /* WD: ENUMERATED determinant tag, x ABSENT: the bytes of valid values stay (tag = item index, 2 bits), REQUIRED_BITS
       9 -> 8; a tag selecting x is rejected right after the tag (C drops the arm: the Choice_Enum_decode default,
       ERR_INVALID_ENUM_VALUE; master decoded x and its validator rejected at bit 9) */
    static WD wd;
    static const byte wda[] = {0x6A};
    static const byte wdb[] = {0xA3};
    static const byte wdx[] = {0x0A};
    wd.c.kind = ChD_y_PRESENT;
    wd.c.u.y = TRUE;
    wd.k = 5;
    ROW(WD, wd, 8, wda, 7);
    wd.c.kind = ChD_w_PRESENT;
    wd.c.u.w = 2;
    wd.k = 3;
    ROW(WD, wd, 8, wdb, 8);
    DEC_REJECT(WD, wdx, ERR_INVALID_ENUM_VALUE, 2);
    wd.c.kind = ChD_x_PRESENT;
    wd.c.u.x = 1;
    ENC_REJECT(WD, wd, TRUE, ERR_WD_2, 0);
    ENC_REJECT(WD, wd, FALSE, ERR_INVALID_ENUM_VALUE, 2);

    /* WP: present-when on the ACN field s (3 bits), x ABSENT: REQUIRED_BITS 10 -> 9; s = 1 (x) and s = 4 (none)
       rejected after s */
    static WP wp;
    static const byte wpa[] = {0x55};
    static const byte wpb[] = {0x6C, 0x80};
    static const byte wp1[] = {0x25, 0x00};
    static const byte wp4[] = {0x85, 0x00};
    wp.c.kind = ChP_y_PRESENT;
    wp.c.u.y = TRUE;
    wp.k = 5;
    ROW(WP, wp, 9, wpa, 8);
    wp.c.kind = ChP_w_PRESENT;
    wp.c.u.w = 1;
    wp.k = 9;
    ROW(WP, wp, 9, wpb, 9);
    DEC_REJECT(WP, wp1, WP_DEC_C, 3);
    DEC_REJECT(WP, wp4, WP_DEC_C, 3);
    wp.c.kind = ChP_x_PRESENT;
    wp.c.u.x = 1;
    ENC_REJECT(WP, wp, TRUE, ERR_WP_2, 0);
    ENC_REJECT(WP, wp, FALSE, WP_ENC_C, 3);

    /* WZ: size determinant n (4 bits) of the alternative o whose SIZE the push fixes to 2: REQUIRED_BITS 41 -> 25; n = 3
       with o selected rejected after n and the index */
    static WZ wz;
    static const byte wza[] = {0x25, 0x5E, 0x6A, 0x80};
    static const byte wzb[] = {0x0C, 0x80};
    static const byte wz3[] = {0x30, 0x00, 0x00, 0x00};
    wz.c.kind = ChZ_o_PRESENT;
    wz.c.u.o.nCount = 2;
    wz.c.u.o.arr[0] = 0xAB;
    wz.c.u.o.arr[1] = 0xCD;
    wz.k = 5;
    ROW(WZ, wz, 25, wza, 25);
    wz.c.kind = ChZ_y_PRESENT;
    wz.c.u.y = TRUE;
    wz.k = 2;
    ROW(WZ, wz, 25, wzb, 10);
    DEC_REJECT(WZ, wz3, WZ_DEC_C_O, 5);

    /* WQ: four alternatives, x ABSENT: y / w / v renumbered 0 / 1 / 2 (2 bits; were 01 / 10 / 11: master v k=7 = DC,
       w:3 k=0 = B0); index 3 has no alternative and is rejected after the index */
    static WQ wq;
    static const byte wqa[] = {0x9C};
    static const byte wqb[] = {0x70};
    static const byte wq3[] = {0xC0};
    wq.c.kind = Ch4_v_PRESENT;
    wq.k = 7;
    ROW(WQ, wq, 8, wqa, 6);
    wq.c.kind = Ch4_w_PRESENT;
    wq.c.u.w = 3;
    wq.k = 0;
    ROW(WQ, wq, 8, wqb, 8);
    DEC_REJECT(WQ, wq3, ERR_ACN_DECODE_WQ_C, 2);
    wq.c.kind = Ch4_x_PRESENT;
    wq.c.u.x = 1;
    ENC_REJECT(WQ, wq, TRUE, ERR_WQ_2, 0);
    ENC_REJECT(WQ, wq, FALSE, ERR_ACN_ENCODE_WQ_C, 0);

    /* WF: alternative a takes the fallback (the pushed opt PRESENT cannot apply: ACN present-when), while y ABSENT and
       o (SIZE(2)) still narrow the CHOICE: REQUIRED_BITS 21 (master 40; a fallback of the whole CHOICE would keep 40);
       index a = 0, o = 1 (1 bit) */
    static WF wf;
    static const byte wfa[] = {0xD5, 0xE6, 0xA8};
    static const byte wfb[] = {0x69, 0x80};
    wf.c.kind = ChF_o_PRESENT;
    wf.c.u.o.nCount = 2;
    wf.c.u.o.arr[0] = 0xAB;
    wf.c.u.o.arr[1] = 0xCD;
    wf.k = 5;
    ROW(WF, wf, 21, wfa, 21);
    wf.c.kind = a_PRESENT;
    wf.c.u.a.exist.opt = 1;
    wf.c.u.a.opt = 2;
    wf.c.u.a.b = TRUE;
    wf.k = 3;
    ROW(WF, wf, 21, wfb, 9);
    wf.c.kind = ChF_y_PRESENT;
    wf.c.u.y = TRUE;
    ENC_REJECT(WF, wf, TRUE, ERR_WF_2, 0);

    /* W2P: x PRESENT and y PRESENT in one clause leave no valid present value; c keeps master's encoding (REQUIRED_BITS
       10, a narrowing would give 7); the valid value has c absent */
    static W2P w2p;
    static const byte w2pa[] = {0x00};
    w2p.exist.c = 0;
    ROW(W2P, w2p, 10, w2pa, 1);
    w2p.exist.c = 1;
    w2p.c.kind = Ch2P_x_PRESENT;
    w2p.c.u.x = 3;
    ENC_REJECT(W2P, w2p, TRUE, ERR_W2P_2, 0);

    /* WDD [size deduced]: element ChD8 keeps master's merge (the narrowed element, 7 bits, is below the 8 bits 'size
       deduced' needs): {y:127} = index 1 + 127 in 7 bits = FF (8 bits), REQUIRED_BITS 27 (3 elements of at most 9
       bits); the count is deduced from the end of the stream, so the decoder gets exactly the written octet */
    {
        static WDD wdd;
        static WDD wddDec;
        byte* buf_ = calloc(WDD_REQUIRED_BYTES_FOR_ACN_ENCODING, 1);
        BitStream s_;
        int e_ = 0;
        CHECK(buf_ != NULL);
        CHECK(WDD_REQUIRED_BITS_FOR_ACN_ENCODING == 27);
        wdd.nCount = 1;
        wdd.arr[0].kind = ChD8_y_PRESENT;
        wdd.arr[0].u.y = 127;
        BitStream_Init(&s_, buf_, WDD_REQUIRED_BYTES_FOR_ACN_ENCODING);
        CHECK(WDD_ACN_Encode(&wdd, &s_, &e_, TRUE));
        CHECK(e_ == 0);
        CHECK(s_.currentByte * 8 + s_.currentBit == 8);
        CHECK(buf_[0] == 0xFF);
        BitStream_AttachBuffer(&s_, buf_, 1);
        CHECK(WDD_ACN_Decode(&wddDec, &s_, &e_));
        CHECK(e_ == 0);
        CHECK(WDD_Equal(&wdd, &wddDec));
        CHECK(s_.currentByte * 8 + s_.currentBit == 8);
        free(buf_);
    }

    printf("025 wire test passed\n");
    return 0;
}
