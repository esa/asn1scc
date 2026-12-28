/* acn-wire/056: rows of 056_model.py on stdin (see 056.asn1). The encoder accepts exactly the presence of the model (every
   single flip is rejected); the decoder finds it again. */
#include <inttypes.h>
#include <math.h>
#include <stdio.h>
#include "056.h"

#define N 14

static void setPresence(S* v, unsigned mask)
{
#define X(k) v->exist.x##k = (mask >> k) & 1
    X(0); X(1); X(2); X(3); X(4); X(5); X(6); X(7); X(8); X(9); X(10); X(11); X(12); X(13);
#undef X
}

static unsigned getPresence(const S* v)
{
    unsigned mask = 0;
#define X(k) mask |= (unsigned)(v->exist.x##k ? 1 : 0) << k
    X(0); X(1); X(2); X(3); X(4); X(5); X(6); X(7); X(8); X(9); X(10); X(11); X(12); X(13);
#undef X
    return mask;
}

int main(void)
{
    static S v, d;
    static unsigned char buf[S_REQUIRED_BYTES_FOR_ACN_ENCODING];
    unsigned a, mask, k;
    int64_t i, m1, m2, m3;
    uint64_t u;
    int e1, e2, e3, rows = 0, failed = 0;

    while (scanf("%u %" SCNd64 " %" SCNu64 " %" SCNd64 " %d %" SCNd64 " %d %" SCNd64 " %d %u", &a, &i, &u, &m1, &e1, &m2, &e2, &m3, &e3, &mask) == 10) {
        BitStream bs;
        int err = 0;
        rows++;
        S_Initialize(&v);
        v.a = (uint8_t)a;
        v.i = i;
        v.u = u;
        v.q = (float)ldexp((double)m1, e1);
        v.q2 = (float)ldexp((double)m2, e2);
        v.r = ldexp((double)m3, e3);
        setPresence(&v, mask);
        BitStream_Init(&bs, buf, sizeof buf);
        if (!S_ACN_Encode(&v, &bs, &err, TRUE)) {
            failed++;
            printf("row %d FAILED: encode %d\n", rows, err);
            continue;
        }
        BitStream_AttachBuffer(&bs, buf, sizeof buf);
        if (!S_ACN_Decode(&d, &bs, &err) || getPresence(&d) != mask) {
            failed++;
            printf("row %d FAILED: decode %d, presence %03x, expected %03x\n", rows, err, getPresence(&d), mask);
        }
        for (k = 0; k < N; k++) {
            setPresence(&v, mask ^ (1u << k));
            BitStream_Init(&bs, buf, sizeof buf);
            if (S_ACN_Encode(&v, &bs, &err, TRUE)) {
                failed++;
                printf("row %d FAILED: x%u flipped is accepted\n", rows, k);
            }
        }
    }
    printf("acn-wire/056: %d rows, %d failed\n", rows, failed);
    return failed != 0 || rows == 0;
}
