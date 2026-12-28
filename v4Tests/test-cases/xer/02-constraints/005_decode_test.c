/* Long OCTET / BIT STRINGs in XER (GitHub issue 273): every length around the old limits and the maximum of the type,
   white space between the digits, and wrong messages. The message fills its buffer up to the last octet (ASan). */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "005.h"

static int failed = 0;

static void expect(int ok, const char* type, int n, const char* what)
{
    if (!ok) {
        printf("%s, length %d: %s\n", type, n, what);
        failed++;
    }
}

/* <tag>digits</tag> in a buffer of exactly its length; every nBlank digits a line feed and a blank */
static byte* message(const char* tag, const char* digits, int nDigits, int nBlank, long* size)
{
    size_t nTag = strlen(tag);
    byte* xml = malloc(2 * nTag + 5 + 3 * (size_t)nDigits);
    long pos = sprintf((char*)xml, "<%s>", tag);
    int i;

    for (i = 0; i < nDigits; i++) {
        if (nBlank > 0 && i % nBlank == 0) {
            xml[pos++] = '\n';
            xml[pos++] = ' ';
        }
        xml[pos++] = (byte)digits[i];
    }
    memcpy(xml + pos, "</", 2);
    memcpy(xml + pos + 2, tag, nTag);
    xml[pos + 2 + (long)nTag] = '>';
    *size = pos + 3 + (long)nTag;
    return realloc(xml, (size_t)*size);
}

/* The value of T whose text is digits: decoded into *pVal, which is filled with 0xA5 before */
#define DECODE(T, pVal, nBlank, cut, ret)                                          \
    do {                                                                           \
        long size;                                                                 \
        int code = 0;                                                              \
        ByteStream in;                                                             \
        byte* xml = message(#T, digits, nDigits, nBlank, &size);                   \
        if (cut) xml = realloc(xml, (size_t)(size -= cut));                        \
        memset(pVal, 0xA5, sizeof(*pVal));                                         \
        ByteStream_AttachBuffer(&in, xml, size);                                   \
        ret = T##_XER_Decode(pVal, &in, &code);                                    \
        expect(ret ? code == 0 && in.currentByte == size : code != 0, #T, nDigits, "error code or position"); \
        free(xml);                                                                 \
    } while (0)

/* right message of n units (nPer digits each), then the wrong ones made from it */
#define CHECK(T, n, nPer, valid, SAME)                                             \
    do {                                                                           \
        static T val;                                                              \
        int nDigits = (n) * (nPer), k;                                             \
        flag ret;                                                                  \
        for (k = 0; k < 3; k++) {                                                  \
            DECODE(T, &val, k == 0 ? 0 : k == 1 ? 1 : 64, 0, ret);                 \
            expect(ret == (valid), #T, n, valid ? "refused" : "accepted");         \
            if (ret && (valid)) expect(SAME, #T, n, "another value");              \
        }                                                                          \
        for (k = 1; k < (int)sizeof(#T) + 3; k++) {                                \
            DECODE(T, &val, 0, k, ret);                                            \
            expect(!ret, #T, n, "accepted without its end");                       \
        }                                                                          \
        if (nDigits > 0) {                                                         \
            char last = digits[nDigits - 1];                                       \
            digits[nDigits - 1] = (nPer) == 2 ? 'g' : '2';                         \
            DECODE(T, &val, 0, 0, ret);                                            \
            expect(!ret, #T, n, "wrong last digit accepted");                      \
            digits[nDigits - 1] = '\0';                                            \
            DECODE(T, &val, 0, 0, ret);                                            \
            expect(!ret, #T, n, "NUL as last digit accepted");                     \
            digits[nDigits - 1] = last;                                            \
        }                                                                          \
        if ((nPer) == 2 && nDigits > 0) {                                          \
            nDigits--;                                                             \
            DECODE(T, &val, 0, 0, ret);                                            \
            expect(!ret, #T, n, "odd number of digits accepted");                  \
        }                                                                          \
    } while (0)

static char digits[20000];

static int sameOctets(const byte* arr, int n)
{
    int i;
    for (i = 0; i < n; i++) {
        char text[3];
        sprintf(text, "%02X", arr[i]);
        if (memcmp(text, digits + 2 * i, 2) != 0) return 0;
    }
    return 1;
}

static int sameBits(const byte* arr, int n)
{
    int i;
    for (i = 0; i < n; i++)
        if (((arr[i / 8] >> (7 - i % 8)) & 1) != digits[i] - '0') return 0;
    return n % 8 == 0 || (byte)(arr[n / 8] << (n % 8)) == 0;
}

int main(void)
{
    static const int octets[] = {0, 1, 2, 510, 511, 512, 513, 1023, 1024, 4999, 5000, 5001, 5002};
    static const int bits[] = {0, 1, 7, 8, 9, 2046, 2047, 2048, 2049, 8999, 9000, 9001, 9009};
    int i;

    for (i = 0; i < (int)sizeof(digits); i++)
        digits[i] = "0123456789ABCDEF"[(i * 7 + i / 16) % 16];
    for (i = 0; i < 13; i++)
        CHECK(Oct, octets[i], 2, octets[i] <= 5000, val.nCount == octets[i] && sameOctets(val.arr, octets[i]));
    CHECK(OctF, 1999, 2, 0, 1);
    CHECK(OctF, 2000, 2, 1, sameOctets(val.arr, 2000));
    CHECK(OctF, 2001, 2, 0, 1);

    for (i = 0; i < (int)sizeof(digits); i++)
        digits[i] = (char)('0' + (i % 3 == 0 || i % 7 == 1));
    for (i = 0; i < 13; i++)
        CHECK(Bit, bits[i], 1, bits[i] <= 9000, val.nCount == bits[i] && sameBits(val.arr, bits[i]));
    CHECK(BitF, 3000, 1, 0, 1);
    CHECK(BitF, 3001, 1, 1, sameBits(val.arr, 3001));
    CHECK(BitF, 3002, 1, 0, 1);

    printf("xer/005: %s\n", failed == 0 ? "passed" : "FAILED");
    return failed != 0;
}
