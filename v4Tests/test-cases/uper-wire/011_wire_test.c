/* Issue 256 (cycle i256): init values of primitive types whose master candidates are all rejected (open REAL
   intervals, ALL EXCEPT / EXCEPT on INTEGER and REAL, C -fpWordSize 4 rounding, OCTET / BIT STRING sizes whose zero
   value is excluded, strings whose fills are all excluded, values reachable only under double negation). Generated
   without and with -ig (T_Initialize copies T_constant then), with -fpWordSize 4 too (FP_WORD_SIZE of asn1crt.h).
   Each init value is accepted by its validator (IntUnsat: no value exists, the value stays in the typedef's range) and
   pinned; the Ctl* types are master-valid controls whose value must not change (they catch a new candidate tried
   before master's). */
#include <stdio.h>
#include <string.h>
#include "011.h"

static int failed = 0;

#define VALID(T, v) do { int err = 0; \
        if (!T##_IsConstraintValid(&(v), &err)) { printf("FAILED %s: init value rejected (error %d)\n", #T, err); failed = 1; } \
    } while (0)
#define PIN(T, cond) do { if (!(cond)) { printf("FAILED %s: unexpected init value\n", #T); failed = 1; } } while (0)

#define CHECK_REAL(T, expected) do { T v; T##_Initialize(&v); VALID(T, v); PIN(T, v == (asn1Real)(expected)); } while (0)
#define CHECK_INT(T, expected) do { T v; T##_Initialize(&v); VALID(T, v); PIN(T, v == (expected)); } while (0)
#define CHECK_STR(T, expected) do { T v; int err = 0; T##_Initialize(v); \
        if (!T##_IsConstraintValid(v, &err)) { printf("FAILED %s: init value rejected (error %d)\n", #T, err); failed = 1; } \
        PIN(T, strcmp(v, expected) == 0); } while (0)

int main(void)
{
    CHECK_REAL(RealOpen, 1.5);
    CHECK_REAL(RealNotZero, 1.0);
#if FP_WORD_SIZE == 4
    /* the float of 0.7 is below the double bound 0.7 (Issue 244); 1.0 is exact */
    CHECK_REAL(RealRounded, 1.0);
    CHECK_REAL(RealBig, -1.0000000567641112625E+037);
    CHECK_REAL(RealTop, 3.0000000000000001214E+038);
#else
    CHECK_REAL(RealRounded, 0.7);
    CHECK_REAL(RealBig, -1.0000000000000000719E+037);
    CHECK_REAL(RealTop, 3.0000000000000004991E+038);
#endif
    /* 0.0 is below 1.0E-45 here (the msp430 Ada board rounds the bound to 0.0) */
    CHECK_REAL(RealTiny, 0.0);
    /* REAL constraints near Float subnormals / ties (the Ada Float board cases of round 2), and the acceptance checks
       of a union of WITH COMPONENTS: with -fpWordSize 4 the stored 0.9f is not 0.9, so RSeq's value fails both
       branches and the second branch is built */
#if FP_WORD_SIZE == 4
    CHECK_REAL(FltKeep, 1.0);
    CHECK_REAL(FltTieKeep, 2.0);
    CHECK_REAL(FltSub, 5.0500000000000000675E-045);
    CHECK_REAL(FltSubBig, 1.0000200000000000482E-040);
    CHECK_REAL(FltTie, 2.0);
    { RUnion v; RUnion_Initialize(&v); VALID(RUnion, v); PIN(RUnion, v.fa == (asn1Real)8.0000000000000004441E-001); }
#else
    CHECK_REAL(FltKeep, 2.9000000000000001250E-045);
    CHECK_REAL(FltTieKeep, 1.0000000596046447754E+000);
    CHECK_REAL(FltSub, 3.9999999999999999364E-045);
    CHECK_REAL(FltSubBig, 1.0000200000000000482E-040);
    CHECK_REAL(FltTie, 1.0000000596046447754E+000);
    { RUnion v; RUnion_Initialize(&v); VALID(RUnion, v); PIN(RUnion, v.fa == 9.0000000000000002220E-001); }
#endif
    CHECK_INT(IntNotZero, 1);
    CHECK_INT(IntHole, 2);
    CHECK_INT(IntNeg, -1);
    {
        /* no value satisfies (4) (ALL EXCEPT 4): the init value stays in the typedef's range (Ada declares 4 .. 4) */
        IntUnsat v; int err = 0;
        IntUnsat_Initialize(&v);
        PIN(IntUnsat, v == 4 && !IntUnsat_IsConstraintValid(&v, &err));
    }
    { OctNotZero v; OctNotZero_Initialize(&v); VALID(OctNotZero, v); PIN(OctNotZero, v.arr[0] == 0x01); }
    { BitNotZero v; BitNotZero_Initialize(&v); VALID(BitNotZero, v); PIN(BitNotZero, (v.arr[0] & 0xC0) == 0x40); }
    CHECK_STR(StrMixed, "AB");
    CHECK_STR(StrNoFill, "AB");
    CHECK_STR(StrPos, "ABA");
    CHECK_STR(StrDouble, "ACCB");
    { OidDouble v; OidDouble_Initialize(&v); VALID(OidDouble, v);
      PIN(OidDouble, v.nCount == 2 && v.values[0] == 0 && v.values[1] == 2); }

    /* scope cut: an unsigned typedef whose constraints name a negative value keeps master's 0 (the validator compares
       unsigned with the negative literal, Issue 263; a new candidate 1 was rejected) */
    CHECK_INT(JCut, 0);
    CHECK_INT(CutA, 1);
    /* a union over such a component keeps master's choice: fa absent (valid) */
    { CutU v; CutU_Initialize(&v); VALID(CutU, v); PIN(CutU, v.exist.fa == 0); }
    { CutU2 v; CutU2_Initialize(&v); VALID(CutU2, v); PIN(CutU2, v.exist.fa == 0); }

    /* controls: master's values */
    CHECK_INT(CtlInt, 0);
    CHECK_INT(CtlIntAuto, 5);
    CHECK_REAL(CtlReal, 0.0);
    { CtlOct v; CtlOct_Initialize(&v); VALID(CtlOct, v); PIN(CtlOct, v.arr[0] == 0x00); }
    { CtlBit v; CtlBit_Initialize(&v); VALID(CtlBit, v); PIN(CtlBit, (v.arr[0] & 0xC0) == 0x00); }
    CHECK_STR(CtlStr, "AA");
    { CtlOid v; CtlOid_Initialize(&v); VALID(CtlOid, v);
      PIN(CtlOid, v.nCount == 2 && v.values[0] == 0 && v.values[1] == 1); }

    if (failed) return 1;
    printf("uper-wire 011: all init values valid and pinned\n");
    return 0;
}
