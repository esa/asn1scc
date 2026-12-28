/* XER decoding of right and wrong messages, 004_rows.txt (run by v4Tests/scripts/runWireTests.sh): a wrong message gives
   FALSE and an error code, a right one the value whose uPER encoding is in the row. */
#include <stdio.h>
#include <string.h>

#include "004.h"

static int failed = 0;

/* place the message in a buffer of size octets: at its start, or at its end when the row ends with '~' */
static int place(char* buf, long size, char* xml)
{
    size_t n = strlen(xml);
    int atEnd = n > 0 && xml[n - 1] == '~';

    if (atEnd)
        xml[--n] = 0;
    if ((long)n > size)
        return 0;
    memset(buf, atEnd ? ' ' : 0, (size_t)size);
    memcpy(atEnd ? buf + size - (long)n : buf, xml, n);
    return 1;
}

static void check(const char* row, const char* expected, flag ret, int code, const byte* bytes, long count)
{
    char got[300] = "fail";
    long i;

    if (ret) {
        strcpy(got, "ok ");
        for (i = 0; i < count; i++)
            sprintf(got + 3 + 2 * i, "%02x", bytes[i]);
    }
    if (strcmp(got, expected) != 0 || (!ret && code == 0)) {
        printf("%s: %s, code %d, expected %s\n", row, got, code, expected);
        failed++;
    }
}

#define ROW(T)                                                                     \
    if (strcmp(type, #T) == 0) {                                                   \
        static char xml[T##_REQUIRED_BYTES_FOR_XER_ENCODING];                      \
        static byte bits[T##_REQUIRED_BYTES_FOR_ENCODING + 1];                     \
        ByteStream in;                                                             \
        BitStream out;                                                             \
        T val;                                                                     \
        int code = 0, ignored;                                                     \
        flag ret;                                                                  \
        known = 1;                                                                 \
        if (!place(xml, (long)sizeof(xml), text)) {                                \
            printf("%s: longer than the buffer\n", row);                           \
            failed++;                                                              \
            continue;                                                              \
        }                                                                          \
        ByteStream_AttachBuffer(&in, (unsigned char*)xml, (long)sizeof(xml));      \
        T##_Initialize(&val);                                                      \
        ret = T##_XER_Decode(&val, &in, &code);                                    \
        BitStream_Init(&out, bits, T##_REQUIRED_BYTES_FOR_ENCODING);               \
        if (ret && !T##_Encode(&val, &out, &ignored, TRUE)) {                      \
            printf("%s: the decoded value is not valid\n", row);                   \
            failed++;                                                              \
        }                                                                          \
        check(row, expected, ret, code, bits, (long)BitStream_GetLength(&out));    \
    }

int main(int argc, char* argv[])
{
    static char line[2000], row[2000];
    int rows = 0;
    FILE* f = argc > 1 ? fopen(argv[1], "r") : NULL;

    if (f == NULL)
        return 2;
    while (fgets(line, (int)sizeof(line), f) != NULL) {
        char *type = line, *expected, *text;
        int known = 0;

        line[strcspn(line, "\n")] = 0;
        if (line[0] == '#')
            continue;
        strcpy(row, line);
        expected = strchr(line, '|');
        if (expected == NULL)
            return 2;
        *expected++ = 0;
        text = strchr(expected, '|');
        if (text == NULL)
            return 2;
        *text++ = 0;
        rows++;
        for (type = text; *type != 0; type++)
            if (*type == '^')
                *type = '\n';
        type = line;
        ROW(Int) ROW(Pos) ROW(Low) ROW(Neg) ROW(Gap) ROW(Num) ROW(Oid) ROW(Col) ROW(Oct3) ROW(Bit5) ROW(Flg)
        ROW(Lst) ROW(Msg) ROW(Any) ROW(Oct4) ROW(Bit4) ROW(Two)
        if (!known) {
            printf("%s: unknown type\n", row);
            failed++;
        }
    }
    fclose(f);
    printf("%d rows, %d failed\n", rows, failed);
    return failed != 0 || rows < 100;
}
