/* acn-wire/067 in C: reads the rows of 067_model.py and prints for each the decoded value and the octets that the encoder
   writes for it, or fail (run by v4Tests/scripts/runWireTests.sh). */
#include <inttypes.h>
#include <stdio.h>
#include <string.h>

#include "067.h"

static byte buffer[200];

static void putOctets(const byte* octets, long n)
{
    long i;
    for (i = 0; i < n; i++)
        printf("%02X", octets[i]);
}

#define ROW(T, SHOW)                                                                     \
    if (strcmp(type, #T) == 0) {                                                         \
        static byte out[T##_REQUIRED_BYTES_FOR_ACN_ENCODING];                            \
        static T val;                                                                    \
        known = 1;                                                                       \
        BitStream_AttachBuffer(&in, buffer, T##_REQUIRED_BYTES_FOR_ACN_ENCODING);        \
        if (!T##_ACN_Decode(&val, &in, &code)) {                                         \
            puts(code != 0 ? "fail" : "fail without a code");                            \
        } else {                                                                         \
            printf("ok ");                                                               \
            SHOW;                                                                        \
            BitStream_Init(&bs, out, T##_REQUIRED_BYTES_FOR_ACN_ENCODING);               \
            if (T##_ACN_Encode(&val, &bs, &code, TRUE))                                  \
                putOctets(out, (long)BitStream_GetLength(&bs));                          \
            puts("");                                                                    \
        }                                                                                \
    }
#define UNSIGNED printf("%" PRIuMAX " ", (uintmax_t)val)
#define SIGNED printf("%" PRIdMAX " ", (intmax_t)val)
#define DATA                                       \
    printf("%d:", val.p.data.nCount);              \
    putOctets(val.p.data.arr, val.p.data.nCount);  \
    putchar(' ')

int main(void)
{
    static char type[50], hex[401];

    while (scanf("%49s %400s", type, hex) == 2) {
        BitStream in, bs;
        int code = 0, known = 0;
        size_t i;

        memset(buffer, 0, sizeof(buffer));
        for (i = 0; hex[i] != 0; i += 2) {
            unsigned octet;
            if (sscanf(hex + i, "%2x", &octet) != 1)
                return 2;
            buffer[i / 2] = (byte)octet;
        }
        printf("%s %s ", type, hex);
        ROW(BcdAll, UNSIGNED) ROW(BcdLow, UNSIGNED) ROW(BcdEnd, UNSIGNED) ROW(BcdEndLo, UNSIGNED)
        ROW(AscAll, UNSIGNED) ROW(AscMore, UNSIGNED) ROW(AscLow, UNSIGNED) ROW(AscSgn, SIGNED)
        ROW(AscSgnLo, SIGNED) ROW(AscEnd, UNSIGNED) ROW(AscSgnEn, SIGNED)
        ROW(DetBcd, DATA) ROW(DetAsc, DATA)
        if (!known)
            return 2;
    }
    return 0;
}
