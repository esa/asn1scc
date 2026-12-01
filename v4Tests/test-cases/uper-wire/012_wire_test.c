/* Issue 256 (cycle i256 round 3 + scope cut): with -slim a REAL keeps master's value (012.acn: RS32Top and RS32
   float, RS64 and Box.rv double storage), and a string candidate without a trigraph (Tri: "??/" would be "\" in C). */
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
    /* scope cut: with -slim a REAL keeps master's value (judged in double, as 4.9.181.0): RS32Top / RS64 0.0 (no
       valid value / not the first candidate), RS32 0.7 (stored 0.7f is below the bound: invalid, as on master) */
    { RS32Top v; int err = 0; RS32Top_Initialize(&v); PIN(RS32Top, v == 0.0f && !RS32Top_IsConstraintValid(&v, &err)); }
    { RS32 v; RS32_Initialize(&v); PIN(RS32, v == 0.7f); }
    { RS64 v; RS64_Initialize(&v); PIN(RS64, v == 0.0); }
    { Box v; Box_Initialize(&v); PIN(Box, v.rv == 0.0); }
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
