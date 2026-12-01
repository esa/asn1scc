/* Issue 247 (cycle i246b): the init value of every 010.asn1 type is accepted by its validator; generated without and
   with -ig (T_Initialize copies T_constant then). Pinned keeps master's value (i 0), UDef replaces the DEFAULT 4 by a
   value of a branch (7), UAbs leaves o absent (its branch constrains it to no value). */
#include <stdio.h>
#include "010.h"

static int failed = 0;

#define CHECK(T) do { \
        T v; int err = 0; \
        T##_Initialize(&v); \
        if (!T##_IsConstraintValid(&v, &err)) { printf("FAILED %s: init value rejected (error %d)\n", #T, err); failed = 1; } \
    } while (0)

int main(void)
{
    CHECK(UInt);
    CHECK(UReal);
    CHECK(UBool);
    CHECK(UEnum);
    CHECK(UStr);
    CHECK(UStrSz);
    CHECK(UOctV);
    CHECK(UOctS);
    CHECK(UBitV);
    CHECK(UBitS);
    CHECK(UDef);
    CHECK(UMark);
    CHECK(UAbs);
    CHECK(Pinned);
    CHECK(Direct);
    CHECK(RefC);
    CHECK(Holder);
    CHECK(Titi);
    CHECK(Tata);
    CHECK(Outer);
    CHECK(Sub);
    CHECK(Narrow);
    CHECK(U1);
    CHECK(U2);
    CHECK(U3);
    CHECK(A9);
    CHECK(MySeq);
    CHECK(DefT);
    CHECK(DefA);
    CHECK(UOctUnt);
    CHECK(RepSeven);
    CHECK(Cross);
    {
        Pinned v;
        Pinned_Initialize(&v);
        if (v.i != 0) { printf("FAILED Pinned: master's valid value changed (i %ld)\n", (long)v.i); failed = 1; }
    }
    {
        UDef v;
        UDef_Initialize(&v);
        if (v.d != 7 || !v.exist.d) { printf("FAILED UDef: d %ld\n", (long)v.d); failed = 1; }
    }
    {
        UAbs v;
        UAbs_Initialize(&v);
        if (v.exist.o) { printf("FAILED UAbs: o present\n"); failed = 1; }
    }
#ifndef UNION_INIT_IG
    /* C without -ig writes the DEFAULT {x 3}: master's valid value, kept (Codex r1 #2) */
    {
        DefT v;
        DefT_Initialize(&v);
        if (!v.exist.n || v.n.x != 3) { printf("FAILED DefT: master's valid value changed\n"); failed = 1; }
    }
    {
        DefA v;
        DefA_Initialize(&v);
        if (!v.exist.n || v.n.x != 3 || v.i != 0) { printf("FAILED DefA: master's valid value changed\n"); failed = 1; }
    }
#endif
    if (failed) return 1;
    printf("uper-wire 010: every init value accepted\n");
    return 0;
}
