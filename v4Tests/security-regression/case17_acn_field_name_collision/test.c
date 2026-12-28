/* Encodes a valid value of Top (two size fields of 8 and 16 bits; the 8-bit one sizes the small component, the
   16-bit one the large component), decodes the encoder's output and checks the decoded value. "opt": the holder of
   the 8-bit field is absent and the component it sizes present (the stream the encoder writes for it is what a
   sender can send). Built with -fsanitize=address; Top is on the heap. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include HEADER

int main(void)
{
    Top *v = calloc(1, sizeof(Top)), *d = calloc(1, sizeof(Top));
    Top_Initialize(v);
#if defined(G_OCT) || defined(G_TYPED) || defined(G_TWIN) || defined(G_OPT)
    v->d1.nCount = 3;  memset(v->d1.arr, 0x11, 3);
    v->d2.nCount = 300; memset(v->d2.arr, 0x22, 300);
#  ifdef G_OPT
    v->exist.a = 0; v->exist.d1 = 1;
#  endif
#elif defined(G_BITS)
    v->b1.nCount = 3;  memset(v->b1.arr, 0xE0, 1);
    v->d2.nCount = 300; memset(v->d2.arr, 0x22, 300);
#elif defined(G_ARG)
    v->r1.nCount = 3;  memset(v->r1.arr, 0x11, 3);
    v->r2.nCount = 300; memset(v->r2.arr, 0x22, 300);
#endif
    byte *buf = calloc(1, Top_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
    BitStream bs; int err = 0;
    BitStream_Init(&bs, buf, Top_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
    flag ok = Top_ACN_Encode(v, &bs, &err, TRUE);
    printf("encode ok=%d err=%d\n", ok, err);
    if (!ok) return 2;
    BitStream_AttachBuffer(&bs, buf, Top_REQUIRED_BYTES_FOR_ACN_ENCODING + 16);
    ok = Top_ACN_Decode(d, &bs, &err);
#if defined(G_BITS)
    int small = d->b1.nCount, large = d->d2.nCount;
#elif defined(G_ARG)
    int small = d->r1.nCount, large = d->r2.nCount;
#else
    int small = d->d1.nCount, large = d->d2.nCount;
#endif
    printf("decode ok=%d err=%d small=%d large=%d\n", ok, err, small, large);
#ifdef G_OPT
    /* the decoder must reject the stream (holder absent, component sized by its field present) */
    return ok ? 1 : 0;
#else
    return (ok && small == 3 && large == 300 && Top_Equal(v, d)) ? 0 : 1;
#endif
}
