/* uper-wire/026: see 026.asn1 */
#include <stdio.h>
#include <string.h>
#include "026.h"

static int failed = 0;
#define VALID(T) do { static T v; int err = 0; memset(&v, 0x5A, sizeof v); T##_Initialize(&v); \
    if (!T##_IsConstraintValid(&v, &err)) { failed = 1; printf(#T ": the initial value is not valid (%d)\n", err); } } while (0)

int main(void)
{
    VALID(Num); VALID(Neg); VALID(Zer); VALID(Enu); VALID(Rea); VALID(Rec); VALID(Lst); VALID(Inl); VALID(Var);
    static const Emp emp[] = {{.nCount = 0}, {.nCount = 1, .arr = {0xAA}}, {.nCount = 1, .arr = {0xAB}}, {.nCount = 2, .arr = {0xAA}}};
    for (int i = 0; i < 4; i++) {
        int err = 0;
        if (Emp_IsConstraintValid(&emp[i], &err) != (i < 2)) { failed = 1; printf("Emp %d: wrong result\n", i); }
    }
#ifdef IG
    /* the elements above nCount too: -ig writes the whole array */
    static Var v;
    memset(&v, 0x5A, sizeof v);
    Var_Initialize(&v);
    if (v.v.arr[0] != 0 || v.v.arr[69999] != 0 || v.w.arr[2].arr[2] != 3) { failed = 1; printf("Var: wrong elements\n"); }
#endif
    printf("uper-wire/026: %s\n", failed ? "FAILED" : "passed");
    return failed;
}
