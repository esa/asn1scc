#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "sample1.h"

/* A named bit outside the SIZE has no functions: the names are free, so they can be defined here with another type.
   Runs before main(). The test runners generate the code with -typePrefix ASN1SCC_. */

#define FREE_NAMES(T, name)                                                            \
    extern int ASN1SCC_##T##_set_##name;                                               \
    extern int ASN1SCC_##T##_has_##name;                                               \
    extern int ASN1SCC_##T##_clear_##name;                                             \
    int ASN1SCC_##T##_set_##name = 0;                                                  \
    int ASN1SCC_##T##_has_##name = 0;                                                  \
    int ASN1SCC_##T##_clear_##name = 0;

FREE_NAMES(Fix, next)
FREE_NAMES(Fix, sameByte)
FREE_NAMES(Fix, far)
FREE_NAMES(Fix, veryFar)
FREE_NAMES(Var, next)
FREE_NAMES(Odd, next)
FREE_NAMES(Part, high)

#if defined(ASN1SCC_Fix_NEXT) || defined(ASN1SCC_Fix_SAMEBYTE) || defined(ASN1SCC_Fix_FAR) || defined(ASN1SCC_Var_NEXT) \
    || defined(ASN1SCC_Odd_NEXT) || defined(ASN1SCC_Sq_b_OUT4)
#error "a named bit outside the SIZE has a constant"
#endif

#define CHECK(cond) do { if (!(cond)) { fprintf(stderr, "named bit check failed: %s (line %d)\n", #cond, __LINE__); abort(); } } while (0)

__attribute__((constructor)) static void named_bits_outside_size(void)
{
    ASN1SCC_Fix f;
    ASN1SCC_Var v;
    ASN1SCC_Base b;
    ASN1SCC_Odd o;
    memset(&f, 0, sizeof(f));
    memset(&v, 0, sizeof(v));
    memset(&b, 0, sizeof(b));
    memset(&o, 0, sizeof(o));
    ASN1SCC_Fix_set_inside(&f);
    ASN1SCC_Var_set_inside(&v);
    ASN1SCC_Base_set_high(&b);
    ASN1SCC_Odd_set_inside(&o);
    CHECK(f.arr[0] == 0x10 && ASN1SCC_Fix_has_inside(&f));
    CHECK(v.arr[0] == 0x01 && ASN1SCC_Var_has_inside(&v));
    CHECK(o.arr[1] == 0x80 && ASN1SCC_Odd_has_inside(&o));
    CHECK(b.arr[1] == 0x40 && ASN1SCC_Base_has_high(&b));
}
