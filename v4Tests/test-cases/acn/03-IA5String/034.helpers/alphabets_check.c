#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "sample1.h"

/* The alphabets of the types of 034.asn1: the characters that the validator accepts, and the size in uPER
   (3 bits for the length and 5 characters; 7 bits for each when the FROM is extensible or permits every character).
   Runs before main(). The test runners generate the code with -typePrefix ASN1SCC_. */

#define CHECK_ALPHABET(T, bits, characters)                                                             \
    do {                                                                                                \
        int c;                                                                                          \
        for (c = 1; c < 128; c++) {                                                                     \
            ASN1SCC_##T v;                                                                              \
            int err = 0;                                                                                \
            memset(v, 0, sizeof(v));                                                                    \
            v[0] = (char)c;                                                                             \
            if ((ASN1SCC_##T##_IsConstraintValid(v, &err) != 0) != (strchr(characters, c) != NULL)) {   \
                fprintf(stderr, "%s: wrong answer for the character %d\n", #T, c);                      \
                abort();                                                                                \
            }                                                                                           \
        }                                                                                               \
        if (ASN1SCC_##T##_REQUIRED_BITS_FOR_ENCODING != bits) {                                         \
            fprintf(stderr, "%s: %d bits\n", #T, (int)ASN1SCC_##T##_REQUIRED_BITS_FOR_ENCODING);        \
            abort();                                                                                    \
        }                                                                                               \
    } while (0)

__attribute__((constructor)) static void alphabets_check(void)
{
    char all[128];
    int i;
    for (i = 0; i < 127; i++)
        all[i] = (char)(i + 1);
    all[127] = 0;
    CHECK_ALPHABET(Un, 13, "abcd");
    CHECK_ALPHABET(Tf, 18, "abcdef");
    CHECK_ALPHABET(Tu, 23, "abcdefxyz");
    CHECK_ALPHABET(Ti, 8, "ef");
    CHECK_ALPHABET(Te, 38, "abcdef");       /* the FROM is extensible */
    CHECK_ALPHABET(Tn, 18, "abcdef");       /* the marker and the additions of K2 do not count (X.680 47.3.3) */
    CHECK_ALPHABET(Tl, 38, all);
    CHECK_ALPHABET(Ta, 38, all);
}
