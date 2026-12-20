/* Checks of 046.asn1 / 046.acn and 046b.asn1 / 046b.acn (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2,
   ws8 and ws4, ASan / UBSan; q/issues.md Issue 469, cycle if1). An ENUMERATED determinant field encoded with BCD or
   ASCII of a fixed size, or with two's complement little-endian of 16 / 32 bits, has no InitDet / PatchDet pair of its
   own; with --acn-v2 it is now patched with a precomputed form of the item (the bits of its encoding, the number modulo
   2^N). Before, it was never patched: the encoder failed ("uninitialised") and its consumers decoded with 0.
   1. Rows (as 044_wire_test.c): encoded from start bits 0 and 3 into a buffer of exactly (start + REQUIRED_BITS + 7) / 8
      octets (TRUE, error code 0, end bit and the hand-written bytes pinned, nothing after the end), decoded from the
      written octets (TRUE, Equal, end bit). The bytes are written by hand from the encodings (BCD 42 = 42, ASCII "42" =
      34 32, "-05" = 2D 30 35, little-endian -5 = FB FF): independent of both codecs.
   2. Rejection rows (decode FALSE, the error code by name, the position) and encoder rows (two CHOICEs that disagree on
      their shared field: legacy ERR_ACN_ENCODE_UPDATE_<T>_K, --acn-v2 ERR_ACN_DET_CONSISTENCY_MISMATCH).
   3. Decode dump (argv[1]): every code of the field (8 / 12 / 16 bits; 24 / 32 bits sampled) followed by a few item
      octets, decoded from bit 0 (and 3 for 8 / 12 bits): return value, error code by name, position, the CHOICE decoded.
      runWireTests.sh compares the --acn-v2 dump with the legacy one (equal on every line). */
#include <setjmp.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "046.h"
#include "046b.h"

static const char* cur_name = "";
static int cur_off = -1;
static int failures = 0;
static jmp_buf row_end;

/* a failed check ends the current row (RUN) */
#define CHECK(c)                                                                          \
    do {                                                                                  \
        if (!(c)) {                                                                       \
            fprintf(stderr, "%s:%d: %s from bit %d: check failed: %s\n", __FILE__,        \
                    __LINE__, cur_name, cur_off, #c);                                     \
            failures++;                                                                   \
            longjmp(row_end, 1);                                                          \
        }                                                                                 \
    } while (0)

#define RUN(call)                                                                         \
    do {                                                                                  \
        if (setjmp(row_end) == 0) call;                                                   \
    } while (0)

typedef struct {
    int reqBits;
    size_t size;
    flag (*enc)(const void*, BitStream*, int*, flag);
    flag (*dec)(void*, BitStream*, int*);
    flag (*eq)(const void*, const void*);
    void (*init)(void*);
} Codec;

#define CODEC(T)                                                                                            \
    static flag T##_enc(const void* v, BitStream* s, int* e, flag c) { return T##_ACN_Encode((const T*)v, s, e, c); } \
    static flag T##_dec(void* v, BitStream* s, int* e) { return T##_ACN_Decode((T*)v, s, e); }               \
    static flag T##_eq(const void* a, const void* b) { return T##_Equal((const T*)a, (const T*)b); }         \
    static void T##_ini(void* v) { T##_Initialize((T*)v); }                                                  \
    static const Codec T##_codec = {T##_REQUIRED_BITS_FOR_ACN_ENCODING, sizeof(T), T##_enc, T##_dec, T##_eq, T##_ini};

CODEC(DB8)
CODEC(PB8)
CODEC(SB8)
CODEC(QB8)
CODEC(FB8)
CODEC(DB12)
CODEC(PB12)
CODEC(DA16)
CODEC(PA16)
CODEC(SA16)
CODEC(PO16)
CODEC(NB8)
CODEC(DS24)
CODEC(PS24)
CODEC(FS24)
CODEC(DL16)
CODEC(PL16)
CODEC(SL16)
CODEC(FL16)
CODEC(DL32)
CODEC(PL32)

/* "0101 1..." (blanks ignored) as bits from bit off of out (nOut octets, zeroed first); returns the number of bits */
static int bits(const char* str, int off, byte* out, int nOut)
{
    int n = 0;
    memset(out, 0, (size_t)nOut);
    for (; *str; str++) {
        if (*str == ' ') continue;
        CHECK(*str == '0' || *str == '1');
        CHECK((off + n) / 8 < nOut);
        if (*str == '1') out[(off + n) / 8] |= (byte)(0x80 >> ((off + n) % 8));
        n++;
    }
    return n;
}

/* "42 03" (hex octets, blanks ignored) as the bit string "01000010 00000011" (buf of n chars) */
static const char* hexbits(const char* hex, char* buf, size_t n)
{
    size_t j = 0;
    for (; *hex; hex++) {
        int d;
        if (*hex == ' ') continue;
        d = (*hex >= '0' && *hex <= '9') ? *hex - '0' : (*hex >= 'A' && *hex <= 'F') ? *hex - 'A' + 10 : -1;
        if (d < 0 || j + 4 >= n) return "x";
        for (int b = 3; b >= 0; b--) buf[j++] = (char)('0' + ((d >> b) & 1));
    }
    buf[j] = 0;
    return buf;
}

static int bit_pos(const BitStream* s) { return (int)(s->currentByte * 8 + s->currentBit); }

static void row_(const char* name, const Codec* c, const void* v, const char* expBits)
{
    static const int offs[2] = {0, 3};
    cur_name = name;
    for (int r = 0; r < 2; r++) {
        const int off = offs[r];
        const int size = (off + c->reqBits + 7) / 8;
        byte exp[64];
        const int end = off + bits(expBits, off, exp, (int)sizeof exp);
        const int used = (end + 7) / 8;
        byte* buf = calloc((size_t)size, 1);
        void* dec = malloc(c->size);
        BitStream s;
        int e = 77;
        cur_off = off;
        CHECK(buf != NULL && dec != NULL);
        CHECK(used <= size);
        BitStream_Init(&s, buf, size);
        s.currentByte = off / 8;
        s.currentBit = off % 8;
        CHECK(c->enc(v, &s, &e, TRUE));
        CHECK(e == 0);
        CHECK(bit_pos(&s) == end);
        CHECK(memcmp(buf, exp, (size_t)used) == 0);
        for (int i = used; i < size; i++) CHECK(buf[i] == 0);
        c->init(dec);
        BitStream_AttachBuffer(&s, buf, used);
        s.currentByte = off / 8;
        s.currentBit = off % 8;
        e = 77;
        CHECK(c->dec(dec, &s, &e));
        CHECK(e == 0);
        CHECK(c->eq(dec, v));
        CHECK(bit_pos(&s) == end);
        free(dec);
        free(buf);
    }
}

/* a row whose expected bits are given as bits */
static void rowb(const char* name, const Codec* c, const void* v, const char* expBits) { RUN(row_(name, c, v, expBits)); }

/* a row whose expected bits are given as hex octets */
static void row(const char* name, const Codec* c, const void* v, const char* expHex)
{
    char b[512];
    RUN(row_(name, c, v, hexbits(expHex, b, sizeof b)));
}

/* decoding the hex octets inHex fails with err, the stream at bit endBit (relative to the start) */
static void reject_(const char* name, const Codec* c, const char* inBits, int err, int endBit)
{
    static const int offs[2] = {0, 3};
    cur_name = name;
    for (int r = 0; r < 2; r++) {
        const int off = offs[r];
        const int size = (off + c->reqBits + 7) / 8;
        byte* buf = calloc((size_t)size, 1);
        void* dec = malloc(c->size);
        BitStream s;
        int e = 77;
        cur_off = off;
        CHECK(buf != NULL && dec != NULL);
        bits(inBits, off, buf, size);
        c->init(dec);
        BitStream_AttachBuffer(&s, buf, size);
        s.currentByte = off / 8;
        s.currentBit = off % 8;
        CHECK(!c->dec(dec, &s, &e));
        CHECK(e == err);
        CHECK(bit_pos(&s) == off + endBit);
        free(dec);
        free(buf);
    }
}

static void reject(const char* name, const Codec* c, const char* inHex, int err, int endBit)
{
    char b[512];
    RUN(reject_(name, c, hexbits(inHex, b, sizeof b), err, endBit));
}

/* encoding v fails with err */
static void enc_reject_(const char* name, const Codec* c, const void* v, int err)
{
    const int size = (c->reqBits + 7) / 8;
    byte* buf = calloc((size_t)size, 1);
    BitStream s;
    int e = 0;
    cur_name = name;
    cur_off = 0;
    CHECK(buf != NULL);
    BitStream_Init(&s, buf, size);
    CHECK(!c->enc(v, &s, &e, TRUE));
    CHECK(e == err);
    free(buf);
}

static void enc_reject(const char* name, const Codec* c, const void* v, int err) { RUN(enc_reject_(name, c, v, err)); }

#define ALT(v, kd, alt, val) ((v).kind = kd, (v).u.alt = (val))

/* --- decode dump --------------------------------------------------------------------------------------------------- */

#define EN(n) {n, #n},
static const struct {
    int code;
    const char* name;
} errNames[] = {
    EN(ERR_ACN_DECODE_DB8_K) EN(ERR_ACN_DECODE_PB8_K) EN(ERR_ACN_DECODE_DB12_K) EN(ERR_ACN_DECODE_PB12_K)
    EN(ERR_ACN_DECODE_DA16_K) EN(ERR_ACN_DECODE_PA16_K) EN(ERR_ACN_DECODE_PO16_K) EN(ERR_ACN_DECODE_DS24_K)
    EN(ERR_ACN_DECODE_PS24_K) EN(ERR_ACN_DECODE_DL16_K) EN(ERR_ACN_DECODE_PL16_K) EN(ERR_ACN_DECODE_DL32_K)
    EN(ERR_ACN_DECODE_PL32_K) EN(ERR_INSUFFICIENT_DATA)
};

static const char* err_name(int code, char* buf, size_t n)
{
    for (size_t i = 0; i < sizeof errNames / sizeof errNames[0]; i++)
        if (errNames[i].code == code) return errNames[i].name;
    snprintf(buf, n, "code%d", code);
    return buf;
}

/* the decoded CHOICE (kind and value) of a decoded value (every alternative has the same type: alt reads the union) */
typedef void (*Show)(const void* v, char* out, size_t n);
#define SHOW(T, CHT, path, alt)                                                                                  \
    static void T##_show(const void* p, char* out, size_t n)                                                  \
    {                                                                                                         \
        const CHT* c = &((const T*)p)->path;                                                                  \
        snprintf(out, n, "kind %d value %d", (int)c->kind, (c->kind == CHT##_NONE ? -1 : (int)c->u.alt)); \
    }
SHOW(DB8, CH, item, ea)
SHOW(PB8, CH, pp.item, ea)
SHOW(DB12, CH, item, ea)
SHOW(PB12, CH, pp.item, ea)
SHOW(DA16, CH, item, ea)
SHOW(PA16, CH, pp.item, ea)
SHOW(PO16, CO, pp.item, eo)
SHOW(DS24, CHN, item, na)
SHOW(PS24, CHN, pp.item, na)
SHOW(DL16, CHN, item, na)
SHOW(PL16, CHN, pp.item, na)
SHOW(DL32, CHN, item, na)
SHOW(PL32, CHN, pp.item, na)

static FILE* dump;

/* the outcome of decoding the kBits of code followed by the octet tail from bit off of a buffer of
   (off + REQUIRED_BITS + 7) / 8 octets, appended to out */
static void decode_outcome(const Codec* c, Show show, int kBits, unsigned long code, int tail, int off, char* out, size_t n)
{
    const int size = (off + c->reqBits + 7) / 8;
    byte* buf = calloc((size_t)size, 1);
    void* dec = malloc(c->size);
    BitStream s;
    int e = 0, nb = 0;
    flag ok;
    char eb[32], vb[64];
    const size_t len = strlen(out);
    if (buf == NULL || dec == NULL) { fprintf(stderr, "out of memory\n"); exit(2); }
    for (int i = kBits - 1; i >= 0; i--, nb++)
        if ((code >> i) & 1UL) buf[(off + nb) / 8] |= (byte)(0x80 >> ((off + nb) % 8));
    for (int i = 7; i >= 0; i--, nb++)
        if ((off + nb) / 8 < size && ((tail >> i) & 1)) buf[(off + nb) / 8] |= (byte)(0x80 >> ((off + nb) % 8));
    c->init(dec);
    BitStream_AttachBuffer(&s, buf, size);
    s.currentByte = off / 8;
    s.currentBit = off % 8;
    ok = c->dec(dec, &s, &e);
    if (ok) show(dec, vb, sizeof vb); else snprintf(vb, sizeof vb, "-");
    snprintf(out + len, n - len, "[off %d tail %02x: %s %s pos %d %s]", off, tail, ok ? "TRUE" : "FALSE",
             ok ? "0" : err_name(e, eb, sizeof eb), bit_pos(&s) - off, vb);
    free(dec);
    free(buf);
}

/* the dump holds one line per run of consecutive codes with the same outcomes (run-length: the files stay small, a
   difference in any code still splits a run) */
static char runName[16], runOut[512];
static unsigned long runFirst, runLast;
static long runLen = 0;

static void run_flush(void)
{
    if (runLen > 0) fprintf(dump, "%s %lx..%lx (%ld codes): %s\n", runName, runFirst, runLast, runLen, runOut);
    runLen = 0;
}

static void run_add(const char* name, unsigned long code, const char* out)
{
    if (runLen > 0 && strcmp(name, runName) == 0 && strcmp(out, runOut) == 0) {
        runLast = code;
        runLen++;
        return;
    }
    run_flush();
    snprintf(runName, sizeof runName, "%s", name);
    snprintf(runOut, sizeof runOut, "%s", out);
    runFirst = runLast = code;
    runLen = 1;
}

/* every tail from bit 0 (and from bit 3 when bothOffs) */
static void dump_code(const char* name, const Codec* c, Show show, int kBits, unsigned long code, const int* tails,
                      int nTails, int bothOffs)
{
    char out[512] = "";
    for (int t = 0; t < nTails; t++) {
        decode_outcome(c, show, kBits, code, tails[t], 0, out, sizeof out);
        if (bothOffs) decode_outcome(c, show, kBits, code, tails[t], 3, out, sizeof out);
    }
    run_add(name, code, out);
}

static void dump_all(const char* name, const Codec* c, Show show, int kBits, const int* tails, int nTails, int bothOffs)
{
    for (unsigned long code = 0; code < (1UL << kBits); code++) dump_code(name, c, show, kBits, code, tails, nTails, bothOffs);
    run_flush();
}

static void dump_tables(void)
{
    static const int one[] = {0x05};
    static const int five[] = {0x00, 0x01, 0x7F, 0x80, 0xFF};
    /* 8 / 12 / 16 bits: every code */
    dump_all("DB8", &DB8_codec, DB8_show, 8, five, 5, 1);
    dump_all("PB8", &PB8_codec, PB8_show, 8, five, 5, 1);
    dump_all("DB12", &DB12_codec, DB12_show, 12, five, 5, 1);
    dump_all("PB12", &PB12_codec, PB12_show, 12, one, 1, 1);
    dump_all("DA16", &DA16_codec, DA16_show, 16, five, 5, 0);
    dump_all("PA16", &PA16_codec, PA16_show, 16, five, 5, 0);
    dump_all("PO16", &PO16_codec, PO16_show, 16, five, 5, 0);
    dump_all("DL16", &DL16_codec, DL16_show, 16, five, 5, 0);
    dump_all("PL16", &PL16_codec, PL16_show, 16, five, 5, 0);
    /* 24 bits: every first octet, the second and third from the characters around the digits and signs; 32 bits:
       every low half (the first two octets), the high half 0000 / FFFF / FEFF / 0100 */
    {
        static const int chars[] = {0x00, 0x20, 0x2B, 0x2D, 0x2F, 0x30, 0x31, 0x34, 0x35, 0x39, 0x3A, 0x7F, 0xFF};
        const int nc = (int)(sizeof chars / sizeof chars[0]);
        for (int p = 0; p < 2; p++) {
            for (unsigned long a = 0; a < 256; a++)
                for (int b = 0; b < nc; b++)
                    for (int d = 0; d < nc; d++) {
                        unsigned long code = (a << 16) | ((unsigned long)chars[b] << 8) | (unsigned long)chars[d];
                        if (p == 0) dump_code("DS24", &DS24_codec, DS24_show, 24, code, five, 5, 0);
                        else dump_code("PS24", &PS24_codec, PS24_show, 24, code, five, 5, 0);
                    }
            run_flush();
        }
    }
    {
        static const unsigned long highs[] = {0x0000UL, 0xFFFFUL, 0xFEFFUL, 0x0100UL};
        for (int p = 0; p < 2; p++) {
            for (int h = 0; h < 4; h++)
                for (unsigned long lo = 0; lo < 65536UL; lo++) {
                    unsigned long code = (lo << 16) | highs[h];
                    if (p == 0) dump_code("DL32", &DL32_codec, DL32_show, 32, code, five, 5, 0);
                    else dump_code("PL32", &PL32_codec, PL32_show, 32, code, five, 5, 0);
                }
            run_flush();
        }
    }
}

int main(int argc, char** argv)
{
    /* DB8: k EB8 [encode-values, encoding BCD, size 8] { ea [42], eb [7], ec [99] }, determinant of item */
    {
        DB8 v;
        DB8_Initialize(&v);
        ALT(v.item, ea_PRESENT, ea, 3); row("DB8 ea", &DB8_codec, &v, "42 03");
        ALT(v.item, eb_PRESENT, eb, 6); row("DB8 eb", &DB8_codec, &v, "07 06");
        ALT(v.item, ec_PRESENT, ec, 255); row("DB8 ec", &DB8_codec, &v, "99 FF");
        reject("DB8 k 43 (no item)", &DB8_codec, "43 03", ERR_ACN_DECODE_DB8_K, 8);
        reject("DB8 k 4A (no BCD digit)", &DB8_codec, "4A 03", ERR_ACN_DECODE_DB8_K, 8);
    }
    /* PB8: the field passed to Inn <EB8:d> */
    {
        PB8 v;
        PB8_Initialize(&v);
        ALT(v.pp.item, ea_PRESENT, ea, 3); row("PB8 ea", &PB8_codec, &v, "42 03");
        ALT(v.pp.item, eb_PRESENT, eb, 6); row("PB8 eb", &PB8_codec, &v, "07 06");
        ALT(v.pp.item, ec_PRESENT, ec, 0); row("PB8 ec", &PB8_codec, &v, "99 00");
        reject("PB8 k 00", &PB8_codec, "00 03", ERR_ACN_DECODE_PB8_K, 8);
    }
    /* SB8: two CHOICEs sharing k; disagreeing alternatives are rejected by the encoder */
    {
        SB8 v;
        SB8_Initialize(&v);
        ALT(v.item, ec_PRESENT, ec, 1); ALT(v.item2, ec_PRESENT, ec, 2); row("SB8 ec ec", &SB8_codec, &v, "99 01 02");
        ALT(v.item, eb_PRESENT, eb, 1); ALT(v.item2, eb_PRESENT, eb, 2); row("SB8 eb eb", &SB8_codec, &v, "07 01 02");
        ALT(v.item, ea_PRESENT, ea, 1); ALT(v.item2, eb_PRESENT, eb, 2);
#ifdef ACN_V2
        enc_reject("SB8 ea eb", &SB8_codec, &v, ERR_ACN_DET_CONSISTENCY_MISMATCH);
#else
        enc_reject("SB8 ea eb", &SB8_codec, &v, ERR_ACN_ENCODE_UPDATE_SB8_K);
#endif
    }
    /* QB8: the field in a SEQUENCE OF element (length 1..3 in 2 bits) */
    {
        QB8 v;
        QB8_Initialize(&v);
        v.arr.nCount = 2;
        ALT(v.arr.arr[0].item, ea_PRESENT, ea, 1);
        ALT(v.arr.arr[1].item, ec_PRESENT, ec, 2);
        rowb("QB8 ea ec", &QB8_codec, &v, "01 01000010 00000001 10011001 00000010");
        v.arr.nCount = 3;
        ALT(v.arr.arr[2].item, eb_PRESENT, eb, 3);
        rowb("QB8 ea ec eb", &QB8_codec, &v, "10 01000010 00000001 10011001 00000010 00000111 00000011");
    }
    /* FB8: an OPTIONAL consumer; absent, the fallback writes the first declared item ea (42) */
    {
        FB8 v;
        FB8_Initialize(&v);
        v.exist.item = 0; v.z = 9;
        rowb("FB8 absent", &FB8_codec, &v, "0 01000010 00001001");
        v.exist.item = 1; ALT(v.item, eb_PRESENT, eb, 5);
        rowb("FB8 eb", &FB8_codec, &v, "1 00000111 00000101 00001001");
    }
    /* DB12 / PB12: BCD of 12 bits (three digits) { ea [142], eb [7], ec [999] } */
    {
        DB12 v;
        PB12 w;
        DB12_Initialize(&v);
        PB12_Initialize(&w);
        ALT(v.item, ea_PRESENT, ea, 3); rowb("DB12 ea", &DB12_codec, &v, "0001 0100 0010 00000011");
        ALT(v.item, eb_PRESENT, eb, 4); rowb("DB12 eb", &DB12_codec, &v, "0000 0000 0111 00000100");
        ALT(v.item, ec_PRESENT, ec, 5); rowb("DB12 ec", &DB12_codec, &v, "1001 1001 1001 00000101");
        ALT(w.pp.item, ea_PRESENT, ea, 3); rowb("PB12 ea", &PB12_codec, &w, "0001 0100 0010 00000011");
        ALT(w.pp.item, ec_PRESENT, ec, 5); rowb("PB12 ec", &PB12_codec, &w, "1001 1001 1001 00000101");
    }
    /* DA16 / PA16 / SA16: ASCII of 16 bits, unsigned (no sign character) { ea [42], eb [7], ec [0] } */
    {
        DA16 v;
        PA16 w;
        SA16 x;
        DA16_Initialize(&v);
        PA16_Initialize(&w);
        SA16_Initialize(&x);
        ALT(v.item, ea_PRESENT, ea, 3); row("DA16 ea", &DA16_codec, &v, "34 32 03");
        ALT(v.item, eb_PRESENT, eb, 4); row("DA16 eb", &DA16_codec, &v, "30 37 04");
        ALT(v.item, ec_PRESENT, ec, 5); row("DA16 ec", &DA16_codec, &v, "30 30 05");
        reject("DA16 k \"43\"", &DA16_codec, "34 33 03", ERR_ACN_DECODE_DA16_K, 16);
        ALT(w.pp.item, ea_PRESENT, ea, 3); row("PA16 ea", &PA16_codec, &w, "34 32 03");
        ALT(w.pp.item, eb_PRESENT, eb, 4); row("PA16 eb", &PA16_codec, &w, "30 37 04");
        ALT(x.item, eb_PRESENT, eb, 1); ALT(x.item2, eb_PRESENT, eb, 2); row("SA16 eb eb", &SA16_codec, &x, "30 37 01 02");
        ALT(x.item, ec_PRESENT, ec, 1); ALT(x.item2, ea_PRESENT, ea, 2);
#ifdef ACN_V2
        enc_reject("SA16 ec ea", &SA16_codec, &x, ERR_ACN_DET_CONSISTENCY_MISMATCH);
#else
        enc_reject("SA16 ec ea", &SA16_codec, &x, ERR_ACN_ENCODE_UPDATE_SA16_K);
#endif
    }
    /* PO16: one item eo [37], ASCII "37", through a parameter */
    {
        PO16 v;
        PO16_Initialize(&v);
        ALT(v.pp.item, eo_PRESENT, eo, 200); row("PO16 eo", &PO16_codec, &v, "33 37 C8");
        reject("PO16 k \"36\"", &PO16_codec, "33 36 C8", ERR_ACN_DECODE_PO16_K, 16);
    }
    /* NB8: an INTEGER BCD field consumed beside it (size of data): not deferred, accepted by --acn-v2 */
    {
        NB8 v;
        NB8_Initialize(&v);
        v.data.nCount = 2; v.data.arr[0] = 0x41; v.data.arr[1] = 0x42;
        row("NB8 2", &NB8_codec, &v, "02 41 42");
        v.data.nCount = 12; memset(v.data.arr, 0x5A, 12);
        row("NB8 12", &NB8_codec, &v, "12 5A 5A 5A 5A 5A 5A 5A 5A 5A 5A 5A 5A");
    }
    /* 046b: DS24 / PS24 / FS24: ASCII of 24 bits, signed (a sign character) { na(-5), nb(42), nc(0) } */
    {
        DS24 v;
        PS24 w;
        FS24 x;
        DS24_Initialize(&v);
        PS24_Initialize(&w);
        FS24_Initialize(&x);
        ALT(v.item, na_PRESENT, na, 3); row("DS24 na", &DS24_codec, &v, "2D 30 35 03");
        ALT(v.item, nb_PRESENT, nb, 4); row("DS24 nb", &DS24_codec, &v, "2B 34 32 04");
        ALT(v.item, nc_PRESENT, nc, 5); row("DS24 nc", &DS24_codec, &v, "2B 30 30 05");
        reject("DS24 k \"-42\"", &DS24_codec, "2D 34 32 05", ERR_ACN_DECODE_DS24_K, 24);
        ALT(w.pp.item, na_PRESENT, na, 3); row("PS24 na", &PS24_codec, &w, "2D 30 35 03");
        ALT(w.pp.item, nb_PRESENT, nb, 4); row("PS24 nb", &PS24_codec, &w, "2B 34 32 04");
        x.exist.item = 0; x.z = 7;
        rowb("FS24 absent", &FS24_codec, &x, "0 00101101 00110000 00110101 00000111");
        x.exist.item = 1; ALT(x.item, nc_PRESENT, nc, 9);
        rowb("FS24 nc", &FS24_codec, &x, "1 00101011 00110000 00110000 00001001 00000111");
    }
    /* DL16 / PL16 / SL16 / FL16: two's complement little-endian 16 bits { na(-5), nb(300), nc(1) } */
    {
        DL16 v;
        PL16 w;
        SL16 x;
        FL16 y;
        DL16_Initialize(&v);
        PL16_Initialize(&w);
        SL16_Initialize(&x);
        FL16_Initialize(&y);
        ALT(v.item, na_PRESENT, na, 3); row("DL16 na", &DL16_codec, &v, "FB FF 03");
        ALT(v.item, nb_PRESENT, nb, 4); row("DL16 nb", &DL16_codec, &v, "2C 01 04");
        ALT(v.item, nc_PRESENT, nc, 5); row("DL16 nc", &DL16_codec, &v, "01 00 05");
        reject("DL16 k FFFB", &DL16_codec, "FF FB 05", ERR_ACN_DECODE_DL16_K, 16);
        ALT(w.pp.item, na_PRESENT, na, 3); row("PL16 na", &PL16_codec, &w, "FB FF 03");
        ALT(w.pp.item, nb_PRESENT, nb, 4); row("PL16 nb", &PL16_codec, &w, "2C 01 04");
        ALT(x.item, na_PRESENT, na, 1); ALT(x.item2, na_PRESENT, na, 2); row("SL16 na na", &SL16_codec, &x, "FB FF 01 02");
        ALT(x.item, na_PRESENT, na, 1); ALT(x.item2, nc_PRESENT, nc, 2);
#ifdef ACN_V2
        enc_reject("SL16 na nc", &SL16_codec, &x, ERR_ACN_DET_CONSISTENCY_MISMATCH);
#else
        enc_reject("SL16 na nc", &SL16_codec, &x, ERR_ACN_ENCODE_UPDATE_SL16_K);
#endif
        y.exist.item = 0; y.z = 7;
        rowb("FL16 absent", &FL16_codec, &y, "0 11111011 11111111 00000111");
        y.exist.item = 1; ALT(y.item, nb_PRESENT, nb, 9);
        rowb("FL16 nb", &FL16_codec, &y, "1 00101100 00000001 00001001 00000111");
    }
    /* DL32 / PL32: two's complement little-endian 32 bits { na(-5), nb(70000), nc(-70000) } */
    {
        DL32 v;
        PL32 w;
        DL32_Initialize(&v);
        PL32_Initialize(&w);
        ALT(v.item, na_PRESENT, na, 3); row("DL32 na", &DL32_codec, &v, "FB FF FF FF 03");
        ALT(v.item, nb_PRESENT, nb, 4); row("DL32 nb", &DL32_codec, &v, "70 11 01 00 04");
        ALT(v.item, nc_PRESENT, nc, 5); row("DL32 nc", &DL32_codec, &v, "90 EE FE FF 05");
        ALT(w.pp.item, nc_PRESENT, nc, 3); row("PL32 nc", &PL32_codec, &w, "90 EE FE FF 03");
    }
    if (argc > 1) {
        dump = fopen(argv[1], "w");
        if (dump == NULL) { perror(argv[1]); return 2; }
        dump_tables();
        fclose(dump);
    }
    if (failures > 0) {
        printf("046 wire rows: %d failed\n", failures);
        return 1;
    }
    printf("046 wire rows OK\n");
    return 0;
}
