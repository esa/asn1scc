#include <stdio.h>
#include <string.h>
#include "028.h"

/* For every type: the characters that the validator accepts, the size in uPER (3 bits for the length and 5 characters;
   7 bits for each when the FROM is extensible or permits every character), and the bits of a string of one character. */

static int failures = 0;

#define CHECK_ALPHABET(T, bits, characters, last, octet1, octet2)                                                   \
    do {                                                                                                            \
        int c, err = 0;                                                                                             \
        byte buf[T##_REQUIRED_BYTES_FOR_ENCODING];                                                                  \
        BitStream bs;                                                                                               \
        T v;                                                                                                        \
        for (c = 1; c < 128; c++) {                                                                                 \
            memset(v, 0, sizeof(v));                                                                                \
            v[0] = (char)c;                                                                                         \
            if ((T##_IsConstraintValid(v, &err) != 0) != (strchr(characters, c) != NULL)) {                         \
                printf("%s: wrong answer for the character %d\n", #T, c);                                           \
                failures++;                                                                                         \
            }                                                                                                       \
        }                                                                                                           \
        if (T##_REQUIRED_BITS_FOR_ENCODING != bits) {                                                               \
            printf("%s: %d bits, expected %d\n", #T, (int)T##_REQUIRED_BITS_FOR_ENCODING, bits);                    \
            failures++;                                                                                             \
        }                                                                                                           \
        memset(v, 0, sizeof(v));                                                                                    \
        v[0] = last;                                                                                                \
        BitStream_Init(&bs, buf, (long)sizeof(buf));                                                                \
        if (!T##_Encode(v, &bs, &err, TRUE) || buf[0] != (octet1) || (sizeof(buf) > 1 && buf[1] != (octet2))) {     \
            printf("%s: wrong encoding of '%c'\n", #T, last);                                                       \
            failures++;                                                                                             \
        }                                                                                                           \
    } while (0)

int main(void)
{
    char all[128];
    int i;
    for (i = 0; i < 127; i++)
        all[i] = (char)(i + 1);
    all[127] = 0;
    CHECK_ALPHABET(Un, 13, "abcd", 'd', 0x18, 0x00);        /* 000 11 */
    CHECK_ALPHABET(Tf, 18, "abcdef", 'f', 0x14, 0x00);      /* 000 101 */
    CHECK_ALPHABET(Tu, 23, "abcdefxyz", 'z', 0x10, 0x00);   /* 000 1000 */
    CHECK_ALPHABET(Ti, 8, "ef", 'f', 0x10, 0x00);           /* 000 1 */
    CHECK_ALPHABET(Te, 38, "abcdef", 'f', 0x19, 0x80);      /* the FROM is extensible: 000 1100110 */
    CHECK_ALPHABET(Tn, 18, "abcdef", 'f', 0x14, 0x00);      /* the marker and the additions of K2 do not count (X.680 47.3.3) */
    CHECK_ALPHABET(Tl, 38, all, 'f', 0x19, 0x80);
    CHECK_ALPHABET(Ta, 38, all, 'f', 0x19, 0x80);
    CHECK_ALPHABET(Ex, 18, "gh", 'h', 0x1C, 0x00);          /* X.691 9.3.19: PER ignores the EXCEPT, 000 111 */
    if (failures == 0)
        printf("uper-wire 028 OK\n");
    return failures != 0;
}
