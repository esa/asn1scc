/* acn-wire/068: see 068.asn1 */
#include <stdio.h>
#include <string.h>
#include "068.h"

void enc_f(const T *v, BitStream *start, T_extension_function_positions *p, BitStream *end);
flag dec_f(const T *v, BitStream *start, T_extension_function_positions *p, BitStream *end, int *pErrCode);

void enc_w(const W *v, BitStream *start, W_extension_function_positions *p, BitStream *end);
flag dec_w(const W *v, BitStream *start, W_extension_function_positions *p, BitStream *end, int *pErrCode);

static byte sum(const BitStream *from, const BitStream *to)
{
    byte s = 0;
    for (long k = from->currentByte; k < to->currentByte; k++) s = (byte)(s + from->buf[k]);
    return s;
}

void enc_f(const T *v, BitStream *start, T_extension_function_positions *p, BitStream *end)
{
    (void)v;
    p->len.buf[p->len.currentByte] = (byte)(p->sum.currentByte - p->len.currentByte - 1);
    end->buf[p->sum.currentByte] = sum(start, &p->sum);
}

flag dec_f(const T *v, BitStream *start, T_extension_function_positions *p, BitStream *end, int *pErrCode)
{
    (void)v;
    flag ok = p->len.buf[p->len.currentByte] == (byte)(p->sum.currentByte - p->len.currentByte - 1)
           && end->buf[p->sum.currentByte] == sum(start, &p->sum);
    if (!ok) *pErrCode = 6868;
    return ok;
}

void enc_w(const W *v, BitStream *start, W_extension_function_positions *p, BitStream *end)
{
    (void)start; (void)end;
    p->len.buf[p->len.currentByte] = (byte)(v->i.x + 1);
}

flag dec_w(const W *v, BitStream *start, W_extension_function_positions *p, BitStream *end, int *pErrCode)
{
    (void)start; (void)end;
    flag ok = p->len.buf[p->len.currentByte] == (byte)(v->i.x + 1);
    if (!ok) *pErrCode = 6868;
    return ok;
}

int main(void)
{
    static const byte expected[] = {0x11, 0x22, 0x04, 0x03, 0xAA, 0xBB, 0xCC, 0x6B};
    static byte buf[T_REQUIRED_BYTES_FOR_ACN_ENCODING];
    T v = {.a = 0x11, .i = {.x = 0x22}, .o = {.nCount = 3, .arr = {0xAA, 0xBB, 0xCC}}}, w;
    BitStream s;
    int err = 0, failed = 0;

    BitStream_Init(&s, buf, sizeof buf);
    if (!T_ACN_Encode(&v, &s, &err, TRUE) || s.currentByte != (long)sizeof expected || memcmp(buf, expected, sizeof expected) != 0) {
        printf("encoder FAILED (error %d):", err);
        for (long k = 0; k < s.currentByte; k++) printf(" %02X", buf[k]);
        printf("\n");
        failed = 1;
    }
    memcpy(buf, expected, sizeof expected);
    BitStream_AttachBuffer(&s, buf, sizeof expected);
    if (!T_ACN_Decode(&w, &s, &err) || !T_Equal(&v, &w)) { printf("decoder FAILED (error %d)\n", err); failed = 1; }
    /* a wrong octet in either field is refused with the code of the function */
    for (int k = 0; k < 2; k++) {
        memcpy(buf, expected, sizeof expected);
        buf[k ? 2 : 7] ^= 1;
        BitStream_AttachBuffer(&s, buf, sizeof expected);
        err = 0;
        if (T_ACN_Decode(&w, &s, &err) || err != 6868) { printf("wrong field %d accepted (error %d)\n", k, err); failed = 1; }
    }
    {
        W q = {.i = {.x = 0x10}}, r;
        BitStream_Init(&s, buf, sizeof buf);
        if (!W_ACN_Encode(&q, &s, &err, TRUE) || s.currentByte != 2 || buf[1] != 0x11) { printf("W: encoder FAILED\n"); failed = 1; }
        BitStream_AttachBuffer(&s, buf, 2);
        if (!W_ACN_Decode(&r, &s, &err) || r.i.x != 0x10) { printf("W: decoder FAILED\n"); failed = 1; }
        buf[1] = 0x12;
        BitStream_AttachBuffer(&s, buf, 2);
        if (W_ACN_Decode(&r, &s, &err) || err != 6868) { printf("W: wrong field accepted\n"); failed = 1; }
    }
    printf("acn-wire/068: %s\n", failed ? "FAILED" : "passed");
    return failed;
}
