/* Issue 256 (cycle i256 round 3): -slim init values judged as the declared typedef stores them (012.acn: RS32Top and
   RS32 float, RS64 double), and a string candidate without a trigraph (Tri: "??/" would be "\" in C). */
#include <stdio.h>
#include <string.h>
#include "012.h"

static int failed = 0;

#define VALID(T, v) do { int err = 0; \
        if (!T##_IsConstraintValid(&(v), &err)) { printf("FAILED %s: init value rejected (error %d)\n", #T, err); failed = 1; } \
    } while (0)
#define PIN(T, cond) do { if (!(cond)) { printf("FAILED %s: unexpected init value\n", #T); failed = 1; } } while (0)

int main(void)
{
    {   /* no float lies above FLT_MAX: no valid value, master's 0.0 (before round 3 a double above FLT_MAX was printed) */
        RS32Top v; int err = 0; RS32Top_Initialize(&v);
        PIN(RS32Top, v == 0.0f && !RS32Top_IsConstraintValid(&v, &err));
    }
    /* float storage: 0.7f is below the double bound 0.7 */
    { RS32 v; RS32_Initialize(&v); VALID(RS32, v); PIN(RS32, v == 1.0f); }
    /* double storage: the next double below -1.0E37 */
    { RS64 v; RS64_Initialize(&v); VALID(RS64, v); PIN(RS64, v == -1.0000000000000000719E+037); }
    { RPlain v; RPlain_Initialize(&v); VALID(RPlain, v); PIN(RPlain, v == (asn1Real)6.9999999999999995559E-001); }
    {
        Tri v; int err = 0; Tri_Initialize(v);
        if (!Tri_IsConstraintValid(v, &err)) { printf("FAILED Tri: init value rejected (error %d)\n", err); failed = 1; }
        PIN(Tri, strcmp(v, "?/?") == 0);
    }
    if (failed) return 1;
    printf("uper-wire 012: all init values valid and pinned\n");
    return 0;
}
