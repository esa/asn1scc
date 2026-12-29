/* Decodes the messages of 070_messages.txt (type|encoding|message|result) and prints every row with the result of C: REFUSED, or the
   value and, for uPER and ACN, the number of bits read. Run by v4Tests/scripts/runWireTests.sh, also with 070_wire_test.py. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "070.h"

static char out[512];

static void add(const char *fmt, unsigned long long v) { snprintf(out + strlen(out), sizeof(out) - strlen(out), fmt, v); }
static void addInt(asn1SccSint v) { snprintf(out + strlen(out), sizeof(out) - strlen(out), "%lld", (long long)v); }
static void addHex(const void *p, size_t n) { for (size_t i = 0; i < n; i++) add("%02X", ((const byte *)p)[i]); }

static void addReal(double v)
{
    uint64_t bits;
    memcpy(&bits, &v, sizeof(bits));
    if (v != v) add("nan", 0); else add("%016llX", bits);
}

static byte hexByte(const char *p)
{
    char digits[3] = { p[0], p[1], 0 };
    return (byte)strtoul(digits, NULL, 16);
}

/* one type: decode with the function of the encoding and print the value */
#define ROW(T, REF, PRINT) \
    if (strcmp(type, #T) == 0) { \
        static T v; \
        ByteStream x; \
        BitStream s; \
        flag ok; \
        memset(&v, 0, sizeof(v)); \
        BitStream_AttachBuffer(&s, data, size); \
        ByteStream_AttachBuffer(&x, data, size); \
        ok = enc == 'A' ? T##_ACN_Decode(REF v, &s, &err) : enc == 'U' ? T##_Decode(REF v, &s, &err) : T##_XER_Decode(REF v, &x, &err); \
        if (ok) { PRINT; if (enc != 'X') add(" @%llu", (unsigned long long)(s.currentByte * 8 + s.currentBit)); } \
        return ok; \
    }
#define INNER(V) (addInt((V).a), add(",", 0), addHex((V).b.arr, (size_t)(V).b.nCount), add(",", 0))
#define STR_T (addHex(v.s, strlen(v.s)), add(",%llu", v.t))

static flag decode(const char *type, char enc, byte *data, long size)
{
    int err = 0;
    ROW(StrExt, &, STR_T) ROW(StrExtS, &, STR_T) ROW(StrExtC, &, STR_T) ROW(StrExt7, &, STR_T)
    ROW(StrExt64, &, STR_T) ROW(StrExtCS, &, STR_T)
    ROW(StrNt, &, STR_T) ROW(StrNt2, &, STR_T)
    ROW(NtOct, &, (addHex(v.v.arr, (size_t)v.v.nCount), add(",%llu", v.t))) ROW(NtOctF, &, (addHex(v.v.arr, 2), add(",%llu", v.t)))
    ROW(NtBitF, &, (addHex(v.v.arr, 2), add(",%llu", v.t)))
    ROW(NtLst, &, for (int i = 0; i < v.v.nCount; i++) add("%02X", v.v.arr[i]); add(",%llu", v.t))
    ROW(NtLstF, &, for (int i = 0; i < 2; i++) add("%02X", v.v.arr[i]); add(",%llu", v.t))
    ROW(BcdNt, &, add("%llu", v)) ROW(AscNt, &, add("%llu", v)) ROW(AscNt2, &, add("%llu", v)) ROW(AscNtS, &, addInt(v))
    ROW(AscNtR, &, addInt(v)) ROW(AscFxS, &, addInt(v))
    ROW(RlB32, &, addReal(v)) ROW(RlL32, &, addReal(v)) ROW(RlB64, &, addReal(v)) ROW(RlL64, &, addReal(v))
    ROW(BlTF, &, add("%llu", v)) ROW(BlTF9, &, add("%llu", v))
    ROW(OptB, &, (v.exist.x ? add("%llu", v.x) : add("-", 0), add(",%llu", v.t)))
    ROW(Cont, &, (add("%llu,", v.a), INNER(v.b), INNER(v.c), add("%llu", v.d)))
    ROW(ContO, &, (add("%llu,", v.a), INNER(v.b), add("%llu", v.c))) ROW(ContB, &, (add("%llu,", v.a), INNER(v.b), add("%llu", v.c)))
    ROW(LstAl, &, add("%llu,", v.a); for (int i = 0; i < v.b.nCount; i++) add("%02X", v.b.arr[i]))
    ROW(LstAlW, &, add("%llu,", v.a); for (int i = 0; i < v.b.nCount; i++) add("%02X", v.b.arr[i]))
    ROW(Rl, &, addReal(v)) ROW(SemiP, &, add("%llu", v)) ROW(SemiS, &, addInt(v)) ROW(Unc, &, addInt(v))
    ROW(Pos, &, add("%llu", v)) ROW(Bl, &, add("%llu", v)) ROW(Nl, &, add("null", 0)) ROW(En, &, add("%llu", (unsigned long long)v))
    ROW(Str, , addHex(v, strlen(v)))
    ROW(Oct, &, addHex(v.arr, (size_t)v.nCount)) ROW(OctF, &, addHex(v.arr, sizeof(v.arr)))
    ROW(Bit, &, (addHex(v.arr, (size_t)(v.nCount + 7) / 8), add("/%llu", (unsigned long long)v.nCount))) ROW(BitF, &, addHex(v.arr, sizeof(v.arr)))
    ROW(BitA, &, (addHex(v.arr, 1), add("/%llu", (unsigned long long)v.nCount))) ROW(BitN, &, addHex(v.arr, sizeof(v.arr)))
    ROW(Sq, &, (addInt(v.a), v.exist.b ? add(",%llu", v.b) : add(",-", 0)))
    ROW(SqBl, &, for (int i = 0; i < v.nCount; i++) add(i ? ",%llu" : "%llu", v.arr[i]))
    ROW(SqEn, &, for (int i = 0; i < v.nCount; i++) add(i ? ",%llu" : "%llu", (unsigned long long)v.arr[i]))
    ROW(SqRef, &, for (int i = 0; i < v.nCount; i++) add(i ? ",%llu" : "%llu", (unsigned long long)v.arr[i]))
    ROW(SqF, &, for (int i = 0; i < 2; i++) add(i ? ",%llu" : "%llu", v.arr[i]))
    ROW(Ch, &, if (v.kind == a_PRESENT) (add("a=", 0), addInt(v.u.a)); else add("b=%llu", v.u.b))
    printf("no type %s\n", type);
    exit(2);
}

int main(int argc, char **argv)
{
    char line[1024];
    FILE *f = argc == 2 ? fopen(argv[1], "r") : NULL;
    if (f == NULL) return 2;
    while (fgets(line, sizeof(line), f) != NULL) {
        char *enc = strchr(line, '|'), *message, *end;
        byte *data;
        long size;
        if (line[0] == '#' || enc == NULL) { fputs(line, stdout); continue; }
        *enc++ = 0;
        message = enc + 2;
        end = strrchr(message, '|');
        *end = 0;
        size = (long)(end - message) / (*enc == 'X' ? 1 : 2);
        data = malloc(size > 0 ? (size_t)size : 1);  /* the exact size: ASan sees a read past the end */
        if (data == NULL) return 2;
        for (long i = 0; i < size; i++)
            data[i] = *enc == 'X' ? (byte)message[i] : hexByte(message + 2 * i);
        out[0] = 0;
        if (!decode(line, *enc, data, size)) strcpy(out, "REFUSED");
        printf("%s|%c|%s|%s\n", line, *enc, message, out);
        free(data);
    }
    fclose(f);
    return 0;
}
