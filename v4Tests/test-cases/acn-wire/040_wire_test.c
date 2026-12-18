/* Present-when expressions of 040.acn (Issues 425 / 432; run by v4Tests/scripts/runWireTests.sh, ASan / UBSan, legacy
   and --acn-v2). For every value of d, kk (0..15), f, g the encoder alone decides the presence of x1 .. x17: starting
   with every component absent, the component whose PRESENT_WHEN_EXP_FAILED code the encoder returns is made present
   (a component rejected both ways fails). The accepted value is then checked: its bytes (d, u in 4 bits, f, g, one bit
   TRUE per present component; the field kk is called u here), the decode of those bytes (same value, same end bit), and each single presence flip,
   which must be rejected with that component's code and the encoder after the component. Prints
   "d u f g <x1 .. x17 presence>", compared with the output of 040_model.py. */
#include <stdio.h>
#include <string.h>
#include "040.h"

#define N 17

static int failures = 0;

static const int codes[N] = {
    ERR_ACN_ENCODE_P_X1_PRESENT_WHEN_EXP_FAILED, ERR_ACN_ENCODE_P_X2_PRESENT_WHEN_EXP_FAILED,
    ERR_ACN_ENCODE_P_X3_PRESENT_WHEN_EXP_FAILED, ERR_ACN_ENCODE_P_X4_PRESENT_WHEN_EXP_FAILED,
    ERR_ACN_ENCODE_P_X5_PRESENT_WHEN_EXP_FAILED, ERR_ACN_ENCODE_P_X6_PRESENT_WHEN_EXP_FAILED,
    ERR_ACN_ENCODE_P_X7_PRESENT_WHEN_EXP_FAILED, ERR_ACN_ENCODE_P_X8_PRESENT_WHEN_EXP_FAILED,
    ERR_ACN_ENCODE_P_X9_PRESENT_WHEN_EXP_FAILED, ERR_ACN_ENCODE_P_X10_PRESENT_WHEN_EXP_FAILED,
    ERR_ACN_ENCODE_P_X11_PRESENT_WHEN_EXP_FAILED, ERR_ACN_ENCODE_P_X12_PRESENT_WHEN_EXP_FAILED,
    ERR_ACN_ENCODE_P_X13_PRESENT_WHEN_EXP_FAILED, ERR_ACN_ENCODE_P_X14_PRESENT_WHEN_EXP_FAILED,
    ERR_ACN_ENCODE_P_X15_PRESENT_WHEN_EXP_FAILED, ERR_ACN_ENCODE_P_X16_PRESENT_WHEN_EXP_FAILED,
    ERR_ACN_ENCODE_P_X17_PRESENT_WHEN_EXP_FAILED};

/* the value with presence p[0 .. N-1]; a present component is TRUE */
static void make(P* v, int d, int u, int f, int g, const int* p)
{
    memset(v, 0, sizeof *v);
    v->d = d; v->kk = u; v->f = f; v->g = g;
#define X(k) v->exist.x##k = p[k - 1]; v->x##k = p[k - 1];
    X(1) X(2) X(3) X(4) X(5) X(6) X(7) X(8) X(9) X(10) X(11) X(12) X(13) X(14) X(15) X(16) X(17)
#undef X
}

static void presence(const P* v, int* p)
{
#define X(k) p[k - 1] = v->exist.x##k ? 1 : 0;
    X(1) X(2) X(3) X(4) X(5) X(6) X(7) X(8) X(9) X(10) X(11) X(12) X(13) X(14) X(15) X(16) X(17)
#undef X
}

/* encode; returns the error code (0 = success), the end bit in *pos */
static int encode(const P* v, byte* buf, long* pos)
{
    BitStream bs;
    int err = 0;
    flag ok;
    memset(buf, 0, P_REQUIRED_BYTES_FOR_ACN_ENCODING);
    BitStream_Init(&bs, buf, P_REQUIRED_BYTES_FOR_ACN_ENCODING);
    ok = P_ACN_Encode(v, &bs, &err, TRUE);
    *pos = (long)bs.currentByte * 8 + bs.currentBit;
    if (ok && err != 0) {
        printf("FAILED: encode returned TRUE with error code %d\n", err);
        failures++;
    }
    return ok ? 0 : (err == 0 ? -1 : err);
}

static int component_of(int err)
{
    int k;
    for (k = 0; k < N; k++)
        if (codes[k] == err)
            return k;
    return -1;
}

static void put_bit(byte* b, int i, int v)
{
    if (v)
        b[i / 8] |= (byte)(0x80 >> (i % 8));
}

static void row(int d, int u, int f, int g)
{
    int p[N] = {0}, tried[N] = {0}, q[N], k, i, err, nbits;
    long pos;
    byte buf[P_REQUIRED_BYTES_FOR_ACN_ENCODING], exp[P_REQUIRED_BYTES_FOR_ACN_ENCODING];
    P v, w;
    for (;;) {
        make(&v, d, u, f, g, p);
        err = encode(&v, buf, &pos);
        if (err == 0)
            break;
        k = component_of(err);
        if (k < 0 || tried[k]) {
            printf("FAILED: %d %d %d %d: error code %d (component x%d rejected both ways)\n", d, u, f, g, err, k + 1);
            failures++;
            return;
        }
        tried[k] = 1;
        p[k] = 1;
    }
    /* the bytes */
    memset(exp, 0, sizeof exp);
    for (i = 0; i < 4; i++) {
        put_bit(exp, i, (d >> (3 - i)) & 1);
        put_bit(exp, 4 + i, (u >> (3 - i)) & 1);
    }
    put_bit(exp, 8, f);
    put_bit(exp, 9, g);
    nbits = 10;
    for (k = 0; k < N; k++)
        if (p[k])
            put_bit(exp, nbits++, 1);
    if (pos != nbits || memcmp(buf, exp, sizeof exp) != 0) {
        printf("FAILED: %d %d %d %d: encoded %ld bits, expected %d\n", d, u, f, g, pos, nbits);
        failures++;
    }
    /* the decode of the bytes */
    {
        BitStream bs;
        int derr = 0;
        memset(&w, 0, sizeof w);
        BitStream_AttachBuffer(&bs, buf, sizeof buf);
        if (!P_ACN_Decode(&w, &bs, &derr) || derr != 0) {
            printf("FAILED: %d %d %d %d: decode error %d\n", d, u, f, g, derr);
            failures++;
        } else {
            presence(&w, q);
            pos = (long)bs.currentByte * 8 + bs.currentBit;
            if (pos != nbits || w.d != v.d || w.kk != v.kk || w.f != v.f || w.g != v.g || memcmp(p, q, sizeof p) != 0
                || !P_Equal(&v, &w)) {
                printf("FAILED: %d %d %d %d: decoded another value, end bit %ld\n", d, u, f, g, pos);
                failures++;
            }
        }
    }
    /* each flip of one presence is rejected with that component's code, the encoder after the component */
    for (k = 0; k < N; k++) {
        int before = 10;
        memcpy(q, p, sizeof q);
        q[k] = !q[k];
        for (i = 0; i <= k; i++)
            before += q[i];
        make(&w, d, u, f, g, q);
        err = encode(&w, buf, &pos);
        if (err != codes[k] || pos != before) {
            printf("FAILED: %d %d %d %d: x%d flipped: error code %d at bit %ld, expected %d at bit %d\n", d, u, f, g,
                   k + 1, err, pos, codes[k], before);
            failures++;
        }
    }
    printf("%d %d %d %d ", d, u, f, g);
    for (k = 0; k < N; k++)
        printf("%d", p[k]);
    printf("\n");
}

int main(void)
{
    int d, u, f, g;
    for (d = 0; d < 16; d++)
        for (u = 0; u < 16; u++)
            for (f = 0; f < 2; f++)
                for (g = 0; g < 2; g++)
                    row(d, u, f, g);
    return failures == 0 ? 0 : 1;
}
