/* The largest second arc under the first arc 2, -wordSize 4 and 8 (run by v4Tests/scripts/runWireTests.sh; the grammar is
   written there): the first subidentifier is 80 + that arc (X.690 8.19.4) and must fit in an asn1SccUint. The encoder
   wrote nothing and returned TRUE when it did not fit. L is ({2 MAX_INT-79} | {1 2 3}): its initial value must be the
   second one. */
#include <stdio.h>
#include <string.h>

#include "limit.h"

int main(void)
{
    int failures = 0;
    static byte buf[O_REQUIRED_BYTES_FOR_ENCODING];
    byte expected[11];
    size_t n = 1;
    BitStream s;
    int e = 0;
    O v = {.nCount = 2, .values = {2, MAX_INT - 80}};
    O d;
    L l;

    /* MAX_INT in base 128: the length, a first octet with the bits that remain, 7F at the end */
    n += sizeof(asn1SccUint) == 8 ? 10 : 5;
    memset(expected, 0xFF, sizeof expected);
    expected[0] = (byte)(n - 1);
    expected[1] = sizeof(asn1SccUint) == 8 ? 0x81 : 0x8F;
    expected[n - 1] = 0x7F;
    BitStream_Init(&s, buf, sizeof buf);
    if (!O_Encode(&v, &s, &e, TRUE) || (size_t)BitStream_GetLength(&s) != n || memcmp(buf, expected, n) != 0) {
        printf("FAILED: the encoding of {2 MAX_INT-80}\n");
        failures++;
    }
    BitStream_AttachBuffer(&s, buf, (long)n);
    if (!O_Decode(&d, &s, &e) || !O_Equal(&v, &d)) {
        printf("FAILED: the decoding of {2 MAX_INT-80}\n");
        failures++;
    }
    for (asn1SccUint past = MAX_INT - 79; past != 0; past++) {
        v.values[1] = past;
        e = 0;
        BitStream_Init(&s, buf, sizeof buf);
        if (O_Encode(&v, &s, &e, TRUE) || e != ERR_O || BitStream_GetLength(&s) != 0) {
            printf("FAILED: {2 MAX_INT-%d} is not refused (error code %d)\n", (int)(MAX_INT - past), e);
            failures++;
        }
    }
    L_Initialize(&l);
    if (!L_IsConstraintValid(&l, &e) || l.nCount != 3) {
        printf("FAILED: the initial value of L (%d arcs)\n", (int)l.nCount);
        failures++;
    }
    if (failures == 0)
        printf("uper-wire 006 limit: all checks passed\n");
    return failures != 0;
}
