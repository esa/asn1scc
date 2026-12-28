/* acn-wire/066 in C: encodes and decodes the values of 066.asn1 and decodes the messages of 066_model.py (rows.inc), each from a
   buffer of the exact length (run by v4Tests/scripts/runWireTests.sh). */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include GRAMMAR_H

static void putOctets(const byte* octets, long n)
{
    long i;
    for (i = 0; i < n; i++)
        printf("%02X", octets[i]);
}

/* the message in a heap buffer of its length: ASan sees a read behind it */
static byte* exact(const byte* octets, long n)
{
    byte* p = malloc((size_t)n);
    if (p == NULL)
        exit(2);
    memcpy(p, octets, (size_t)n);
    return p;
}

static long fromHex(const char* hex, byte* octets)
{
    long n;
    for (n = 0; hex[2 * n] != 0; n++) {
        unsigned octet;
        if (sscanf(hex + 2 * n, "%2x", &octet) != 1)
            exit(2);
        octets[n] = (byte)octet;
    }
    return n;
}

#define ENCODE(T, val)                                                                                      \
    memset(out, 0, sizeof(out));                                                                            \
    BitStream_Init(&bs, out, T##_REQUIRED_BYTES_FOR_ACN_ENCODING);                                          \
    encoded = T##_ACN_Encode(&(val), &bs, &code, TRUE);                                                     \
    n = (long)BitStream_GetLength(&bs)

#define VALUE(T, name, v)                                                                                   \
    {                                                                                                       \
        static byte out[T##_REQUIRED_BYTES_FOR_ACN_ENCODING];                                               \
        static T val;                                                                                       \
        printf(name " " #v " ");                                                                            \
        ENCODE(T, v);                                                                                       \
        if (!encoded) {                                                                                     \
            printf("not encoded: %d\n", code);                                                              \
        } else {                                                                                            \
            byte* message = exact(out, n);                                                                  \
            putOctets(out, n);                                                                              \
            BitStream_AttachBuffer(&bs, message, n);                                                        \
            if (!T##_ACN_Decode(&val, &bs, &code))                                                          \
                printf(" not decoded: %d\n", code);                                                         \
            else                                                                                            \
                puts(T##_Equal(&val, &(v)) ? " ok" : " another value");                                     \
            free(message);                                                                                  \
        }                                                                                                   \
    }

#define RECEIVED(T, name, hex)                                                                              \
    {                                                                                                       \
        static byte out[T##_REQUIRED_BYTES_FOR_ACN_ENCODING];                                               \
        static T val;                                                                                       \
        static byte octets[100];                                                                            \
        byte* message;                                                                                      \
        n = fromHex(hex, octets);                                                                           \
        message = exact(octets, n);                                                                         \
        printf(name " " hex " ");                                                                           \
        BitStream_AttachBuffer(&bs, message, n);                                                            \
        code = 0;                                                                                           \
        if (!T##_ACN_Decode(&val, &bs, &code)) {                                                            \
            puts(code != 0 ? "fail" : "fail without a code");                                               \
        } else {                                                                                            \
            ENCODE(T, val);                                                                                 \
            putOctets(out, encoded ? n : 0);                                                                \
            puts("");                                                                                       \
        }                                                                                                   \
        free(message);                                                                                      \
    }

int main(void)
{
    BitStream bs;
    int code = 0;
    long n;
    flag encoded;

#include "rows.inc"
    return 0;
}
