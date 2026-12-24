/* Every value of 065_values.asn1 (cycle py2) in uPER and ACN, as "<value> <encoding> <bits> <hex>" (065_expected.txt), decoded back
   and compared; then the values that the ACN encoder refuses and the messages that the ACN decoder refuses (065_wire_test.py has the
   same ones). Run by v4Tests/scripts/runWireTests.sh with -typePrefix ASN1SCC_. */
#include <stdio.h>
#include <string.h>
#include "065_values.h"

static int failures = 0;

static void row(const char *name, const char *enc, const byte *buf, const BitStream *bs, flag good) {
    long bits = bs->currentByte * 8L + bs->currentBit;
    printf("%s %s %ld ", name, enc, bits);
    for (long i = 0; i < (bits + 7) / 8; i++) printf("%02X", buf[i]);
    printf("%s\n", good ? "" : " FAILED");
    if (!good) failures++;
}

#define ENC(NAME, T, E, SIZE, ENCODE, DECODE) do { \
    static byte buf[SIZE + 1]; static ASN1SCC_##T back; BitStream w, r; int err = 0; flag good; \
    ASN1SCC_##T##_Initialize(&back); BitStream_Init(&w, buf, SIZE); good = ENCODE(&NAME, &w, &err, TRUE); \
    BitStream_AttachBuffer(&r, buf, SIZE); \
    good = good && DECODE(&back, &r, &err) && ASN1SCC_##T##_Equal(&NAME, &back) && r.currentByte == w.currentByte && r.currentBit == w.currentBit; \
    row(#NAME, E, buf, &w, good); } while (0)
#define ROW(NAME, T) \
    ENC(NAME, T, "UPER", ASN1SCC_##T##_REQUIRED_BYTES_FOR_ENCODING, ASN1SCC_##T##_Encode, ASN1SCC_##T##_Decode); \
    ENC(NAME, T, "ACN", ASN1SCC_##T##_REQUIRED_BYTES_FOR_ACN_ENCODING, ASN1SCC_##T##_ACN_Encode, ASN1SCC_##T##_ACN_Decode)

#define REFUSED(NAME, T, ...) do { \
    static byte buf[ASN1SCC_##T##_REQUIRED_BYTES_FOR_ACN_ENCODING + 1]; static const ASN1SCC_##T v = __VA_ARGS__; BitStream w; int err = 0; \
    BitStream_Init(&w, buf, ASN1SCC_##T##_REQUIRED_BYTES_FOR_ACN_ENCODING); \
    if (!ASN1SCC_##T##_IsConstraintValid(&v, &err) || ASN1SCC_##T##_ACN_Encode(&v, &w, &err, TRUE) || err == 0) { \
        printf("%s FAILED\n", NAME); failures++; } } while (0)
#define EMPTY(T) MESSAGE_OF(T, 0, 0)
#define MESSAGE(T, ...) MESSAGE_OF(T, sizeof(buf), __VA_ARGS__)
#define MESSAGE_OF(T, SIZE, ...) do { \
    static byte buf[] = {__VA_ARGS__}; static ASN1SCC_##T v; BitStream r; int err = 0; \
    ASN1SCC_##T##_Initialize(&v); BitStream_AttachBuffer(&r, buf, SIZE); \
    if (ASN1SCC_##T##_ACN_Decode(&v, &r, &err) || err == 0) { printf("message of %s FAILED\n", #T); failures++; } } while (0)
#define OS(N, ...) {.nCount = N, .arr = {__VA_ARGS__}}

int main(void) {
    ROW(aoct1, Aoct);
    ROW(aoct2, Aoct);
    ROW(amin1, Amin);
    ROW(amin2, Amin);
    ROW(abit1, Abit);
    ROW(abit2, Abit);
    ROW(aia51, Aia5);
    ROW(aia52, Aia5);
    ROW(asqo1, Asqo);
    ROW(asqo2, Asqo);
    ROW(acon1, Acon);
    ROW(acon2, Acon);
    ROW(acob1, Acob);
    ROW(acob2, Acob);
    ROW(apre1, Apre);
    ROW(apre2, Apre);
    ROW(apre3, Apre);
    ROW(anes1, Anes);
    ROW(anes2, Anes);
    ROW(anes3, Anes);
    ROW(achi1, Achi);
    ROW(achi2, Achi);
    ROW(achi3, Achi);
    ROW(achg1, Achg);
    ROW(achg2, Achg);
    ROW(achn1, Achn);
    ROW(achn2, Achn);
    ROW(achn3, Achn);
    ROW(achs1, Achs);
    ROW(boct1, Boct);
    ROW(boct2, Boct);
    ROW(boct3, Boct);
    ROW(boct4, Boct);
    ROW(bseq1, Bseq);
    ROW(bseq2, Bseq);
    ROW(bseq3, Bseq);
    ROW(bseq4, Bseq);
    ROW(bpre1, Bpre);
    ROW(bpre2, Bpre);
    ROW(bpre3, Bpre);
    ROW(bdet1, Bdet);
    ROW(bdet2, Bdet);
    ROW(bchc1, Bchc);
    ROW(bchc2, Bchc);
    ROW(bchc3, Bchc);
    ROW(bchc4, Bchc);
    ROW(bthr1, Bthr);
    ROW(bthr2, Bthr);
    ROW(bthr3, Bthr);
    ROW(bthr4, Bthr);
    ROW(bthr5, Bthr);
    ROW(mtwo1, Mtwo);
    ROW(mtwo2, Mtwo);
    ROW(mtwo3, Mtwo);
    ROW(mtwo4, Mtwo);
    ROW(mman1, Mman);
    ROW(mman2, Mman);
    ROW(mmin1, Mmin);
    ROW(mmin2, Mmin);
    ROW(malt1, Malt);
    ROW(malt2, Malt);
    ROW(malt3, Malt);
    ROW(mchc1, Mchc);
    ROW(mchc2, Mchc);
    ROW(mchc3, Mchc);
    ROW(menu1, Menu);
    ROW(menu2, Menu);
    ROW(menu3, Menu);
    ROW(mboo1, Mboo);
    ROW(mboo2, Mboo);
    ROW(mboo3, Mboo);
    ROW(mboo4, Mboo);
    ROW(mmix1, Mmix);
    ROW(mmix2, Mmix);
    ROW(mmix3, Mmix);
    ROW(mpar1, Mpar);
    ROW(mpar2, Mpar);
    ROW(mpar3, Mpar);
    ROW(mpar4, Mpar);
    ROW(mpar5, Mpar);
    ROW(dcho1, Dcho);
    ROW(dcho2, Dcho);
    ROW(doct1, Doct);
    ROW(dlib1, Dlib);
    ROW(dlib2, Dlib);
    ROW(gseq1, Gseq);
    ROW(gcho1, Gcho);
    ROW(gcho2, Gcho);
    ROW(gopt1, Gopt);
    ROW(gopt2, Gopt);
    ROW(gopt3, Gopt);
    ROW(hoct1, Hoct);
    ROW(hoct2, Hoct);
    ROW(hoct3, Hoct);
    ROW(hin1, Hin);
    ROW(hin2, Hin);
    ROW(hin3, Hin);
    ROW(hcho1, Hcho);
    ROW(hcho2, Hcho);
    ROW(hcho3, Hcho);
    ROW(henu1, Henu);
    ROW(henu2, Henu);
    ROW(hnes1, Hnes);
    ROW(hnes2, Hnes);
    ROW(hnes3, Hnes);
    ROW(hnes4, Hnes);
    ROW(hsqf1, Hsqf);
    ROW(harg1, Harg);
    ROW(harg2, Harg);
    ROW(harg3, Harg);
    ROW(hpre1, Hpre);
    ROW(hpre2, Hpre);
    ROW(hpre3, Hpre);
    ROW(htwo1, Htwo);
    ROW(htwo2, Htwo);
    ROW(htwo3, Htwo);
    ROW(htwo4, Htwo);
    ROW(toct1, Toct);
    ROW(tsqo1, Tsqo);
    ROW(tbit1, Tbit);
    ROW(tsub1, Tsub);
    ROW(tvar1, Tvar);
    ROW(tvar2, Tvar);
    ROW(tsqf1, Tsqf);
    ROW(tnul1, Tnul);
    ROW(tnul2, Tnul);
    ROW(tnu1, Tnu);
    ROW(bt1, Bt);
    ROW(btf1, Btf);
    ROW(tvo1, Tvo);
    ROW(oct31, Oct3);
    ROW(gbig1, Gbig);
    ROW(cdet1, Cdet);
    ROW(lin1, Lin);
    ROW(lin2, Lin);
    ROW(lac1, Lac);
    ROW(lac2, Lac);
    ROW(lar1, Lar);
    ROW(lar2, Lar);
    ROW(pdiv1, Pdiv);
    ROW(pdiv2, Pdiv);
    ROW(pdiv3, Pdiv);
    ROW(pdiv4, Pdiv);

    // two readers that need different values of one field
    REFUSED("Mtwo", Mtwo, {.o = OS(2, 1, 2), .p = OS(3, 1, 2, 3), .z = TRUE, .exist = {.o = 1, .p = 1}});
    REFUSED("Mman", Mman, {.o = OS(2, 1, 2), .p = OS(3, 1, 2, 3), .z = TRUE, .exist = {.o = 1}});
    REFUSED("Mpar.level1", Mpar, {.o = OS(3, 1, 2, 3), .pl = {.q = {.d = OS(2, 1, 2), .exist = {.d = 1}}}, .z = TRUE, .exist = {.o = 1}});
    REFUSED("Mpar.level2", Mpar, {.pl = {.q = {.d = OS(2, 1, 2), .e = OS(1, 1), .exist = {.d = 1, .e = 1}}}, .z = TRUE});
    REFUSED("Mchc", Mchc, {.c = {.kind = Ci_a_PRESENT, .u = {.a = 3}}, .d = {.kind = Ci_b_PRESENT, .u = {.b = TRUE}}, .z = TRUE, .exist = {.c = 1, .d = 1}});
    REFUSED("Menu", Menu, {.c = {.kind = Ce_a_PRESENT, .u = {.a = 3}}, .d = {.kind = Ce_b_PRESENT, .u = {.b = TRUE}}, .z = TRUE, .exist = {.c = 1, .d = 1}});
    // no reader of an IA5String field, which has no default value
    REFUSED("Achs", Achs, {.z = TRUE});
    // the component that holds the field is absent, its reader present
    REFUSED("Hoct.o", Hoct, {.o = OS(2, 1, 2), .z = TRUE, .exist = {.o = 1}});
    REFUSED("Hoct.b", Hoct, {.b = 3, .z = TRUE, .exist = {.b = 1}});
    REFUSED("Hin", Hin, {.g = {.o = OS(2, 1, 2)}, .z = TRUE, .exist = {.g = 1}});
    REFUSED("Hcho", Hcho, {.c = {.kind = Cs_b_PRESENT, .u = {.b = TRUE}}, .z = TRUE, .exist = {.c = 1}});
    REFUSED("Hnes.outer", Hnes, {.o = OS(2, 1, 2), .z = TRUE, .exist = {.o = 1}});
    REFUSED("Hnes.inner", Hnes, {.h = {.w = TRUE}, .o = OS(2, 1, 2), .z = TRUE, .exist = {.h = 1, .o = 1}});
    REFUSED("Harg", Harg, {.c = {.x = 1, .o = OS(2, 1, 2)}, .z = TRUE, .exist = {.c = 1}});
    REFUSED("Hsqf", Hsqf, {.l = {.nCount = 2, .arr = {{.h = {.a = 1}, .exist = {.h = 1}}, {.o = OS(1, 1), .exist = {.o = 1}}}}, .z = TRUE});

    // the same in a message
    MESSAGE(Hoct, 0x40, 0x40, 0xA0);
    MESSAGE(Hin, 0x40, 0x40, 0xA0);
    MESSAGE(Hcho, 0x60, 0x00, 0x00);
    MESSAGE(Henu, 0x40, 0x00, 0x00);
    MESSAGE(Hnes, 0x40, 0x40, 0xA0);
    MESSAGE(Hnes, 0xD0, 0x00, 0x00);
    MESSAGE(Hsqf, 0x50, 0x00, 0x00);
    MESSAGE(Harg, 0x44, 0x00, 0x00);
    MESSAGE(Hpre, 0x80, 0x00, 0x00);
    MESSAGE(Htwo, 0x20, 0x00, 0x00);
    // the termination pattern too early, too late
    MESSAGE(Tbit, 0xA0, 0xFF, 0xFF, 0x80);
    MESSAGE(Tbit, 0x00, 0x00, 0x00, 0xFF, 0xFF, 0x80);
    MESSAGE(Tvar, 0x00, 0x00, 0x00, 0xFC);
    MESSAGE(Tsub, 0xA0, 0xA0, 0xFF, 0xFF, 0x80);
    // another pattern, no pattern, no octet for it
    MESSAGE(Tnu, 0x00, 0x80);
    MESSAGE(Nu, 0x00);
    EMPTY(Nu);
    EMPTY(Bt);
    EMPTY(Btf);
    MESSAGE(Toct, 0x01, 0x02, 0x03, 0x04, 0x05, 0x06);
    MESSAGE(Tsqo, 0x01, 0x02, 0x03, 0x04, 0x05);
    MESSAGE(Oct3, 0x01, 0x02, 0x03);
    MESSAGE(Oct3, 0x01, 0x02, 0x03, 0x04);
    MESSAGE(Tvo, 0x01, 0x02, 0x03, 0x04);
    MESSAGE(Tvo, 0x01, 0x02, 0x03, 0xFE, 0x80);
    return failures != 0;
}
