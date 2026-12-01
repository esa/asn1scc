/* Links only if every function the PDUs' functions call was generated; the init value of each PDU (a branch of its
   union / intersection of WITH COMPONENTS, Issue 247) must be accepted by its validator. */
#include <stdio.h>
#include "007.h"

int main(void)
{
    int error = 0;
    int failed = 0;
    Titi t;
    A12s a;
    Hold h;
    Titi_Initialize(&t);
    A12s_Initialize(&a);
    Hold_Initialize(&h);
    if (!Titi_IsConstraintValid(&t, &error)) { printf("Titi: init value rejected (%d)\n", error); failed = 1; }
    if (!A12s_IsConstraintValid(&a, &error)) { printf("A12s: init value rejected (%d)\n", error); failed = 1; }
    if (!Hold_IsConstraintValid(&h, &error)) { printf("Hold: init value rejected (%d)\n", error); failed = 1; }
    return failed;
}
