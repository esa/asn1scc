/* Truncated streams in front of a word / dword alignment (q/issues.md Issue 301, cycle 15q; run by
   v4Tests/scripts/runWireTests.sh, legacy and --acn-v2). Each type reads b (3 bits), then a part whose value is
   assigned without a read (one-item ENUMERATED, one-value INTEGER, a one-value reference aligned at its type
   assignment, an ACN inserted one-item ENUMERATED field, also as an --acn-v2 deferred determinant) after an alignment
   to the next word / dword, then a part that cannot fail (a one-value INTEGER: `ret = TRUE`, or a NULL type
   assignment's decoder). A stream that ends before the boundary must be rejected by the alignment: result FALSE,
   ERR_INSUFFICIENT_DATA, position at the boundary (the RTL moves there before it checks). Before the fix, the part
   after the alignment overwrote the failure (result TRUE, error code 0, position past the end of the stream).
   Every type is first decoded from a valid stream into the same value struct, so the truncated decode starts from a
   value that already holds the one-value components (a zeroed struct can hide a skipped assignment behind the final
   validity check). The uPER row (USub) is the same rule for a component a WITH COMPONENTS makes ABSENT. */
#include <stdio.h>
#include <string.h>
#include "026.h"

static int failures = 0;

static long position(const BitStream* bs)
{
    return bs->currentByte * 8L + bs->currentBit;
}

static void report(const char* type, const char* row, flag ok, int err, long pos)
{
    printf("%s %s: unexpected result %d / error code %d / position %ld\n", type, row, (int)ok, err, pos);
    failures++;
}

/* decode the first nValid bytes (a valid stream: expected TRUE, code 0, position validPos), then the first nShort
   bytes into the same value (expected FALSE, ERR_INSUFFICIENT_DATA, position shortPos) */
#define CHECK_TYPE(T)                                                                                       \
static void check_##T(long validPos, long nValid, long nShort, long shortPos)                              \
{                                                                                                          \
    static byte buf[T##_REQUIRED_BYTES_FOR_ACN_ENCODING + 8];                                              \
    BitStream bs;                                                                                          \
    T v;                                                                                                   \
    int err = -1;                                                                                          \
    flag ok;                                                                                               \
    memset(buf, 0, sizeof(buf));                                                                           \
    memset(&v, 0x5A, sizeof(v));                                                                           \
    BitStream_AttachBuffer(&bs, buf, nValid);                                                              \
    ok = T##_ACN_Decode(&v, &bs, &err);                                                                    \
    if (!ok || err != 0 || position(&bs) != validPos)                                                      \
        report(#T, "valid", ok, err, position(&bs));                                                       \
    memset(buf, 0xFF, sizeof(buf));                                                                        \
    err = -1;                                                                                              \
    BitStream_AttachBuffer(&bs, buf, nShort);                                                              \
    ok = T##_ACN_Decode(&v, &bs, &err);                                                                    \
    if (ok || err != ERR_INSUFFICIENT_DATA || position(&bs) != shortPos)                                   \
        report(#T, "truncated", ok, err, position(&bs));                                                   \
}

CHECK_TYPE(EnumInt)
CHECK_TYPE(EnumNull)
CHECK_TYPE(EnumWord)
CHECK_TYPE(IntInt)
CHECK_TYPE(IntNull)
CHECK_TYPE(RefInt)
CHECK_TYPE(FieldSel)
CHECK_TYPE(FieldRef)

/* uPER: USub's component a is ABSENT, but the uPER decoder reads it when its presence bit is set; a value above its
   range (15 > 10) fails that read, which must end the decoding there (error code of a, position after its 4 bits) */
static void check_usub(void)
{
    static byte usubBuf[USub_REQUIRED_BYTES_FOR_ENCODING + 8] = {0xF8, 0x00, 0x00};   /* 1 1111 00000000 ... */
    BitStream bs;
    USub v;
    int err = -1;
    flag ok;
    memset(&v, 0x5A, sizeof(v));
    BitStream_AttachBuffer(&bs, usubBuf, sizeof(usubBuf));
    ok = USub_Decode(&v, &bs, &err);
    if (ok || err != ERR_UPER_DECODE_USUB_A || position(&bs) != 5)
        report("USub", "a out of range", ok, err, position(&bs));
}

int main(void)
{
    /* dword alignment: the valid stream ends at the boundary (bit 32, 4 bytes); a 2-byte stream ends before it */
    check_EnumInt(32, 4, 2, 32);
    check_EnumNull(32, 4, 2, 32);
    check_IntInt(32, 4, 2, 32);
    check_IntNull(32, 4, 2, 32);
    check_RefInt(32, 4, 2, 32);
    check_FieldSel(32, 4, 2, 32);
    check_FieldRef(32, 4, 2, 32);
    /* also a 3-byte stream (one byte short of the boundary) */
    check_EnumInt(32, 4, 3, 32);
    check_FieldRef(32, 4, 3, 32);
    /* word alignment: boundary at bit 16, a 1-byte stream ends before it */
    check_EnumWord(16, 2, 1, 16);
    check_usub();
    if (failures == 0)
        printf("026: all rows passed\n");
    return failures == 0 ? 0 : 1;
}
