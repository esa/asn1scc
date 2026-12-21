/* acn-wire/051 (cycle ad1, q/issues.md Issues 460, 311, 472): reads the rows of 051_model.py (input) on stdin.
   "E <type> <case>" encodes the value number <case> of the type (the same table as 051_wire_test.adb) and prints
   "E <type> <case> <hex bytes>" or "E <type> <case> FAILED"; "D <type> <label> <hex bytes>" decodes the bytes
   (followed by zeros) and prints "D <type> <label> 1 <bit position> <value>" or "D <type> <label> 0 <code> <bit
   position>". The same source builds for word size 8 and 4, legacy and --acn-v2. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <inttypes.h>
#include "051.h"

static long pos(const BitStream *bs) { return bs->currentByte * 8L + bs->currentBit; }

/* the codes both modes define (a CHOICE without an alternative for its determinant has a code named per mode: OTHER) */
static const char *cname(int c) {
#define CODE(n) if (c == n) return #n;
    CODE(ERR_ACN_DECODE_D8_K) CODE(ERR_ACN_DECODE_P8_K) CODE(ERR_ACN_DECODE_S8_K) CODE(ERR_ACN_DECODE_F8_K)
    CODE(ERR_ACN_DECODE_P16_K) CODE(ERR_ACN_DECODE_D5_K) CODE(ERR_ACN_DECODE_P5_K) CODE(ERR_ACN_DECODE_SO_D)
    CODE(ERR_ACN_DECODE_SP_V) CODE(ERR_ACN_DECODE_S10_V) CODE(ERR_ACN_DECODE_SB_V) CODE(ERR_ACN_DECODE_S12_V)
    CODE(ERR_ACN_DECODE_S13_V) CODE(ERR_ACN_DECODE_NC_N) CODE(ERR_ACN_DECODE_NB_N) CODE(ERR_ACN_DECODE_NB_DATA)
    CODE(ERR_ACN_DECODE_U9) CODE(ERR_ACN_DECODE_T9_A_2) CODE(ERR_ACN_DECODE_TN_A) CODE(ERR_ACN_DECODE_TM_A)
#undef CODE
    return "OTHER";
}

static void hexout(const byte *b, long bits) {
    long i;
    for (i = 0; i < (bits + 7) / 8; i++) printf("%02X", b[i]);
}

static const char *c4name(C4_selection k) {
    return k == m2_PRESENT ? "m2" : k == m1_PRESENT ? "m1" : k == zr_PRESENT ? "zr" : k == p1_PRESENT ? "p1" : "?";
}
static unsigned c4val(const C4 *c) {
    return (unsigned)(c->kind == m2_PRESENT ? c->u.m2 : c->kind == m1_PRESENT ? c->u.m1 : c->kind == zr_PRESENT ? c->u.zr
                                                                                                       : c->u.p1);
}
static void c4set(C4 *c, int alt, unsigned v) {
    switch (alt) {
    case 0: c->kind = m2_PRESENT; c->u.m2 = v; break;
    case 1: c->kind = m1_PRESENT; c->u.m1 = v; break;
    case 2: c->kind = zr_PRESENT; c->u.zr = v; break;
    default: c->kind = p1_PRESENT; c->u.p1 = v; break;
    }
}
static void pc4(const C4 *c) { printf("%s:%u", c4name(c->kind), c4val(c)); }
static void pc16(const C16 *c) {
    if (c->kind == n300_PRESENT) printf("n300:%u", (unsigned)c->u.n300); else printf("f5:%u", (unsigned)c->u.f5);
}
static void pc5(const C5 *c) {
    if (c->kind == e1_PRESENT) printf("e1:%u", (unsigned)c->u.e1); else printf("e2:%u", (unsigned)c->u.e2);
}
static void pcp(const CP *c) {
    if (c->kind == pa_PRESENT) printf("pa:%u", (unsigned)c->u.pa); else printf("pb:%u", (unsigned)c->u.pb);
}

/* printers of a decoded value */
static void show_D8(const D8 *v) { pc4(&v->item); }
static void show_P8(const P8 *v) { pc4(&v->pp.item); }
static void show_S8(const S8 *v) { pc4(&v->item); printf(","); pc4(&v->item2); }
static void show_F8(const F8 *v) { if (v->exist.item) pc4(&v->item); else printf("-"); printf(",%u", (unsigned)v->z); }
static void show_P16(const P16 *v) { pc16(&v->pp.item); }
static void show_D5(const D5 *v) { pc5(&v->item); printf(",%u", (unsigned)v->z); }
static void show_P5(const P5 *v) { pc5(&v->pp.item); printf(",%u", (unsigned)v->z); }
static void show_SO(const SO *v) { printf("eo:%u,eo:%u", (unsigned)v->p.c1.u.eo, (unsigned)v->p.c2.u.eo); }
static void show_SP(const SP *v) { pcp(&v->ch); }
static void show_S10(const S10 *v) { pcp(&v->w.ch); }
static void show_SM(const SM *v) { pcp(&v->ch); }
static void show_SB(const SB *v) {
    if (v->ch.kind == ba_PRESENT) printf("ba:%u", (unsigned)v->ch.u.ba); else printf("bb:%u", (unsigned)v->ch.u.bb);
}
static void show_S12(const S12 *v) {
    if (!v->exist.ch) printf("-");
    else if (v->ch.kind == qa_PRESENT) printf("qa:%u", (unsigned)v->ch.u.qa);
    else printf("qb:%u", (unsigned)v->ch.u.qb);
}
static void show_S13(const S13 *v) {
    if (v->ch.kind == ra_PRESENT) printf("ra:%u", (unsigned)v->ch.u.ra); else printf("rb:%u", (unsigned)v->ch.u.rb);
}
static void show_NC(const NC *v) { printf("%u,%u", (unsigned)v->c.a, (unsigned)v->z); }
static void show_NB(const NB *v) {
    int i;
    printf("%d:", (int)v->data.nCount);
    for (i = 0; i < v->data.nCount; i++) printf("%02X", v->data.arr[i]);
}
static void show_T9(const T9 *v) { printf("%u,%u", (unsigned)v->a, (unsigned)v->b); }
static void show_TN(const TN *v) { printf("%" PRIuMAX ",%u", (uintmax_t)v->a, (unsigned)v->b); }
static void show_TM(const TM *v) { printf("%u,%u", (unsigned)v->a, (unsigned)v->b); }

/* the values of the encode rows (051_wire_test.adb has the same table) */
static int set_D8(D8 *v, int c) { if (c < 1 || c > 4) return 0; c4set(&v->item, c - 1, (unsigned)(c + 2)); return 1; }
static int set_P8(P8 *v, int c) { if (c < 1 || c > 4) return 0; c4set(&v->pp.item, c - 1, (unsigned)(c + 2)); return 1; }
static int set_S8(S8 *v, int c) {
    switch (c) {
    case 1: c4set(&v->item, 0, 1); c4set(&v->item2, 0, 2); return 1;
    case 2: c4set(&v->item, 1, 1); c4set(&v->item2, 1, 2); return 1;
    case 3: c4set(&v->item, 1, 1); c4set(&v->item2, 2, 2); return 1;  /* two CHOICEs that disagree */
    default: return 0;
    }
}
static int set_F8(F8 *v, int c) {
    v->z = 7;
    switch (c) {
    case 1: v->exist.item = 0; return 1;
    case 2: v->exist.item = 1; c4set(&v->item, 3, 9); return 1;
    case 3: v->exist.item = 1; c4set(&v->item, 0, 9); return 1;
    default: return 0;
    }
}
static int set_P16(P16 *v, int c) {
    switch (c) {
    case 1: v->pp.item.kind = n300_PRESENT; v->pp.item.u.n300 = 3; return 1;
    case 2: v->pp.item.kind = f5_PRESENT; v->pp.item.u.f5 = 4; return 1;
    default: return 0;
    }
}
static int set_c5(C5 *i, int c) {
    switch (c) {
    case 1: i->kind = e1_PRESENT; i->u.e1 = 3; return 1;
    case 2: i->kind = e2_PRESENT; i->u.e2 = 4; return 1;
    default: return 0;
    }
}
static int set_D5(D5 *v, int c) { v->z = (asn1SccUint)(c == 1 ? 5 : 1); return set_c5(&v->item, c); }
static int set_P5(P5 *v, int c) { v->z = (asn1SccUint)(c == 1 ? 5 : 1); return set_c5(&v->pp.item, c); }
static int set_SO(SO *v, int c) {
    if (c != 1) return 0;
    v->p.c1.kind = eo_PRESENT; v->p.c1.u.eo = 1; v->p.c2.kind = eo_PRESENT; v->p.c2.u.eo = 2;
    return 1;
}
static int set_cp(CP *i, int c) {
    switch (c) {
    case 1: i->kind = pa_PRESENT; i->u.pa = 5; return 1;
    case 2: i->kind = pb_PRESENT; i->u.pb = 6; return 1;
    default: return 0;
    }
}
static int set_SP(SP *v, int c) { return set_cp(&v->ch, c); }
static int set_S10(S10 *v, int c) { return set_cp(&v->w.ch, c); }
static int set_SM(SM *v, int c) { return set_cp(&v->ch, c); }
static int set_SB(SB *v, int c) {
    switch (c) {
    case 1: v->ch.kind = ba_PRESENT; v->ch.u.ba = 7; return 1;
    case 2: v->ch.kind = bb_PRESENT; v->ch.u.bb = 8; return 1;
    default: return 0;
    }
}
static int set_S12(S12 *v, int c) {
    switch (c) {
    case 1: v->exist.ch = 0; return 1;
    case 2: v->exist.ch = 1; v->ch.kind = qa_PRESENT; v->ch.u.qa = 5; return 1;
    case 3: v->exist.ch = 1; v->ch.kind = qb_PRESENT; v->ch.u.qb = 6; return 1;
    default: return 0;
    }
}
static int set_S13(S13 *v, int c) {
    switch (c) {
    case 1: v->ch.kind = ra_PRESENT; v->ch.u.ra = 5; return 1;
    case 2: v->ch.kind = rb_PRESENT; v->ch.u.rb = 6; return 1;
    default: return 0;
    }
}
static int set_NC(NC *v, int c) { if (c != 1) return 0; v->c.a = 0x41; v->z = 2; return 1; }
static int set_NB(NB *v, int c) {
    switch (c) {
    case 1: v->data.nCount = 2; v->data.arr[0] = 0x41; v->data.arr[1] = 0x42; return 1;
    case 2: v->data.nCount = 20; memset(v->data.arr, 0x5A, 20); return 1;
    default: return 0;
    }
}
static int set_T9(T9 *v, int c) {
    switch (c) {
    case 1: v->a = 7; v->b = 1; return 1;
    case 2: v->a = 0; v->b = 2; return 1;
    case 3: v->a = 9; v->b = 3; return 1;
    default: return 0;
    }
}
static int set_TN(TN *v, int c) {
    switch (c) {
    case 1: v->a = 4294967295U; v->b = 1; return 1;
    case 2: v->a = 12; v->b = 3; return 1;
    default: return 0;
    }
}
static int set_TM(TM *v, int c) {
    switch (c) {
    case 1: v->a = 15; v->b = 5; return 1;
    case 2: v->a = 1000; v->b = 6; return 1;
    default: return 0;
    }
}

#define CODEC(T)                                                                                                       \
    static void dec_##T(const char *label, const byte *b, size_t n) {                                                  \
        static byte buf[T##_REQUIRED_BYTES_FOR_ACN_ENCODING + 16];                                                     \
        BitStream bs; T v; int err = 0; flag ok;                                                                       \
        memset(buf, 0, sizeof buf); memcpy(buf, b, n < sizeof buf ? n : sizeof buf); memset(&v, 0, sizeof v);           \
        BitStream_AttachBuffer(&bs, buf, sizeof buf);                                                                  \
        ok = T##_ACN_Decode(&v, &bs, &err);                                                                            \
        if (ok) { printf("D " #T " %s 1 %ld ", label, pos(&bs)); show_##T(&v); printf("\n"); }                         \
        else printf("D " #T " %s 0 %s %ld\n", label, cname(err), pos(&bs));                                            \
    }                                                                                                                  \
    static void enc_##T(int c) {                                                                                       \
        static byte buf[T##_REQUIRED_BYTES_FOR_ACN_ENCODING + 16];                                                     \
        BitStream bs; T v; int err = 0;                                                                                \
        memset(buf, 0, sizeof buf); T##_Initialize(&v);                                                                \
        if (!set_##T(&v, c)) { printf("FAILED bad case %s %d\n", #T, c); return; }                                     \
        BitStream_Init(&bs, buf, sizeof buf);                                                                          \
        if (!T##_ACN_Encode(&v, &bs, &err, TRUE)) { printf("E " #T " %d FAILED\n", c); return; }                       \
        printf("E " #T " %d ", c); hexout(buf, pos(&bs)); printf("\n");                                                \
    }

CODEC(D8) CODEC(P8) CODEC(S8) CODEC(F8) CODEC(P16) CODEC(D5) CODEC(P5) CODEC(SO) CODEC(SP) CODEC(S10) CODEC(SB)
CODEC(SM) CODEC(S12) CODEC(S13) CODEC(NC) CODEC(NB) CODEC(T9) CODEC(TN) CODEC(TM)

typedef struct { const char *name; void (*dec)(const char *, const byte *, size_t); void (*enc)(int); } Codec;
#define ENTRY(T) {#T, dec_##T, enc_##T}
static const Codec codecs[] = {
    ENTRY(D8), ENTRY(P8), ENTRY(S8), ENTRY(F8), ENTRY(P16), ENTRY(D5), ENTRY(P5), ENTRY(SO), ENTRY(SP), ENTRY(S10),
    ENTRY(SB), ENTRY(SM), ENTRY(S12), ENTRY(S13), ENTRY(NC), ENTRY(NB), ENTRY(T9), ENTRY(TN), ENTRY(TM)};

int main(void) {
    char line[256], kind[4], type[8], label[32], hex[128];
    setvbuf(stdout, NULL, _IONBF, 0);
    while (fgets(line, sizeof line, stdin) != NULL) {
        int k = sscanf(line, "%3s %7s %31s %127s", kind, type, label, hex);
        size_t i, found = 0;
        for (i = 0; i < sizeof codecs / sizeof codecs[0]; i++) {
            if (strcmp(codecs[i].name, type) != 0) continue;
            found = 1;
            if (kind[0] == 'D' && k == 4) {
                byte b[64];
                size_t n = strlen(hex) / 2, j;
                for (j = 0; j < n && j < sizeof b; j++) {
                    unsigned x;
                    if (sscanf(hex + 2 * j, "%2x", &x) != 1) { printf("FAILED bad row: %s", line); return 1; }
                    b[j] = (byte)x;
                }
                codecs[i].dec(label, b, j);
            } else if (kind[0] == 'E' && k == 3) {
                codecs[i].enc(atoi(label));
            } else {
                printf("FAILED bad row: %s", line);
                return 1;
            }
        }
        if (!found) { printf("FAILED unknown type: %s", line); return 1; }
    }
    return 0;
}
