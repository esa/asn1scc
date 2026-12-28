/* Every message of 071_messages.txt (type|encoding|message) is decoded, and its value encoded into buffers of 0 octets up to the length of
   the message. Prints for every buffer the result, the error code, the position in bits and the octets of the buffer, and whether as many
   octets of the message are decoded. A buffer that is too short must give FALSE, a full one the message. A row that ends with REFUSED holds a message that is not decoded. 071_wire_test.rs prints the same with the Rust code (runWireTests.sh compares them). */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "071.h"

static int failed;

#define ROW(T) \
    if (strcmp(type, #T) == 0) { \
        static T v, cut; \
        BitStream s; \
        int err = 0, cutErr = 0; \
        memset(&v, 0, sizeof(v)); \
        BitStream_AttachBuffer(&s, message, size); \
        if (!(enc == 'A' ? T##_ACN_Decode(&v, &s, &err) : T##_Decode(&v, &s, &err))) { \
            printf("not decoded, error code %d\n", err); \
            failed |= !refused; \
            return; \
        } \
        failed |= refused; \
        for (long n = 0; n <= size; n++) { \
            byte *buf = malloc(n > 0 ? (size_t)n : 1); /* the exact size: ASan sees a write past the end */ \
            flag ok; \
            if (buf == NULL) exit(2); \
            BitStream_Init(&s, buf, n); \
            ok = enc == 'A' ? T##_ACN_Encode(&v, &s, &err, TRUE) : T##_Encode(&v, &s, &err, TRUE); \
            printf("%ld %d %d @%ld ", n, ok, err, s.currentByte * 8 + s.currentBit); \
            for (long i = 0; i < n; i++) printf("%02X", buf[i]); \
            if (n < size ? ok || err != ERR_BITSTREAM_OVERFLOW : !ok || err != 0 || memcmp(buf, message, (size_t)n) != 0) { \
                printf("%s %c: wrong result for %ld octets\n", type, enc, n); \
                failed = 1; \
            } \
            BitStream_AttachBuffer(&s, memcpy(buf, message, (size_t)n), n); \
            printf(" %d\n", enc == 'A' ? T##_ACN_Decode(&cut, &s, &cutErr) : T##_Decode(&cut, &s, &cutErr)); \
            free(buf); \
        } \
        return; \
    }

static void encode(const char *type, char enc, byte *message, long size, flag refused)
{
    ROW(Num) ROW(Octs) ROW(Bits) ROW(Str) ROW(Lst) ROW(Rl) ROW(Oid) ROW(Opt) ROW(Cont) ROW(ContO) ROW(ContB) ROW(Al) ROW(LstAl) ROW(Ints) ROW(Flt) ROW(StrA)
    ROW(NtLstF) ROW(Two) ROW(Hold) ROW(Ext) ROW(Big)
    printf("no type %s\n", type);
    exit(2);
}

/* values that are not valid, encoded without the constraint check. OVERFLOWS: the stream refuses them; inside a CONTAINING the flag of the
   temporary stream is passed on. */
#define UNCHECKED(FUNC, T, FIELD, VALUE, OVERFLOWS) { \
        static T v; \
        byte buf[100]; \
        BitStream s; \
        int err = 0; \
        flag ok; \
        v.FIELD = VALUE; \
        BitStream_Init(&s, buf, sizeof(buf)); \
        ok = FUNC(&v, &s, &err, FALSE); \
        printf(#FUNC " " #FIELD " %d %d %d\n", ok, err, s.overflow); \
        failed |= ok || err == 0 || s.overflow != OVERFLOWS; \
    }

int main(int argc, char **argv)
{
    static char line[40000];
    FILE *f = argc == 2 ? fopen(argv[1], "r") : NULL;
    if (f == NULL) return 2;
    while (fgets(line, sizeof(line), f) != NULL) {
        char *enc = strchr(line, '|');
        static byte message[20000];
        long size = 0;
        if (line[0] == '#' || enc == NULL) continue;
        fputs(line, stdout);
        *enc++ = 0;
        for (const char *p = enc + 2; p[0] > ' ' && p[0] != '|'; p += 2) {
            char digits[3] = { p[0], p[1], 0 };
            message[size++] = (byte)strtoul(digits, NULL, 16);
        }
        encode(line, *enc, message, size, strstr(enc, "REFUSED") != NULL);
    }
    fclose(f);
    UNCHECKED(Cont_Encode, Cont, b.a, 200, 1) UNCHECKED(Cont_Encode, Cont, c.a, 200, 1)
    UNCHECKED(Cont_ACN_Encode, Cont, b.a, 200, 1) UNCHECKED(Cont_ACN_Encode, Cont, c.a, 200, 1)
    UNCHECKED(ContO_ACN_Encode, ContO, b.a, 200, 1) UNCHECKED(ContB_ACN_Encode, ContB, b.a, 200, 1)
    /* a negative number of items */
    UNCHECKED(Octs_Encode, Octs, b.nCount, -1, 1) UNCHECKED(Bits_Encode, Bits, b.nCount, -1, 1) UNCHECKED(Lst_Encode, Lst, a.nCount, -5, 1)
    UNCHECKED(Lst_ACN_Encode, Lst, a.nCount, -5, 1) UNCHECKED(Cont_Encode, Cont, b.b.nCount, -1, 1)
    /* a component whose size or presence is in the component h, which is absent */
    UNCHECKED(Hold_ACN_Encode, Hold, exist.z, 1, 0) UNCHECKED(Hold_ACN_Encode, Hold, exist.o, 1, 0)
    return failed;
}
