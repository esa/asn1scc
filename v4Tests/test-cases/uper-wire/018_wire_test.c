/* uper-wire/018: see 018.asn1 */
#include <stdio.h>
#include "018.h"
#include "018b.h"
static int failed = 0;
#define ROW(T, expBits, expByte, INIT) do { T v; BitStream s; int e = 0; static unsigned char b[64]; T##_Initialize(&v); INIT; \
    BitStream_Init(&s, b, 32); \
    if (!T##_Encode(&v, &s, &e, TRUE) || s.currentByte * 8 + s.currentBit != (expBits) || b[0] != (expByte)) { \
        failed++; printf("%s FAILED: err %d, bits %ld, byte %02X\n", #T, e, (long)(s.currentByte * 8 + s.currentBit), b[0]); } } while (0)
#define REJECT(T, INIT) do { T v; int e = 0; T##_Initialize(&v); INIT; if (T##_IsConstraintValid(&v, &e)) { failed++; printf("%s FAILED: accepted\n", #T); } } while (0)
#define VALUE(c, expected) do { if (c != (expected)) { failed++; printf("%s FAILED\n", #c); } } while (0)
int main(void) {
    ROW(Ka, 2, 0xC0, v = 3);
    REJECT(Ka, v = 4);
    ROW(Kb, 3, 0xE0, v = 7);
    ROW(Oa, 26, 0xC0, v.nCount = 3);
    ROW(Da, 3, 0x40, (v.d = 3, v.exist.d = 0, v.e = 2));
    ROW(Xa, 4, 0x50, v.a = 5);
    ROW(NAMES_B_cap, 1, 0x80, v = 1);
    REJECT(NAMES_B_cap, v = 2);
    ROW(Eb, 1, 0x00, v = Eb_lim);
    /* defined in both modules: the module is the prefix; the rest keeps its name */
    VALUE(NAMES_A_lim, 3);
    VALUE(NAMES_B_lim, 7);
    VALUE(NAMES_A_cap, 1);
    VALUE(NAMES_B_NAMES_B_cap, 6);
    VALUE(NAMES_A_Sh_low, 1);
    VALUE(NAMES_B_Sh_low, 4);
    VALUE(only_a, 5);
    VALUE(two, 2);
    VALUE(Sw_on, 1);
    VALUE(Sw_off, 0);
    VALUE(Bw_off, 2);
    VALUE(va, 1);
    VALUE(vb, 4);
    printf("uper-wire/018: %s\n", failed ? "FAILED" : "passed");
    return failed != 0;
}
