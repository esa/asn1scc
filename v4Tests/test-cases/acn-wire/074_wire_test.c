/* Prints every row of 074_messages.txt (type|message|result) with the result of the C decoder. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "074.h"
#include "074_uper.h"
static char o[512];
static void add(const char*f,unsigned long long v){snprintf(o+strlen(o),sizeof(o)-strlen(o),f,v);}
static void addInt(long long v){snprintf(o+strlen(o),sizeof(o)-strlen(o),"%lld",v);}
static void addHex(const void*p,size_t n){for(size_t i=0;i<n;i++)add("%02X",((const byte*)p)[i]);}
static void addReal(double v){uint64_t b;memcpy(&b,&v,8);if(v!=v)add("nan",0);else add("%016llX",b);}
#define ROW(TYPE, REF, ...) if (strcmp(t, #TYPE) == 0) { static TYPE v; memset(&v, 0, sizeof v); if (!DEC_##TYPE(REF v, &s, &err)) return FALSE; __VA_ARGS__ add(" @%llu", (unsigned long long)(s.currentByte * 8 + s.currentBit)); return TRUE; }
#define DEC_AscU AscU_ACN_Decode
#define DEC_AscUU AscUU_Decode
#define DEC_AscS AscS_ACN_Decode
#define DEC_AscNtS AscNtS_ACN_Decode
#define DEC_Bcd Bcd_ACN_Decode
#define DEC_BcdNtM BcdNtM_ACN_Decode
#define DEC_AscM AscM_ACN_Decode
#define DEC_AscSM AscSM_ACN_Decode
#define DEC_BlTF12 BlTF12_ACN_Decode
#define DEC_StrExt7 StrExt7_ACN_Decode
#define DEC_StrNt StrNt_ACN_Decode
#define DEC_StrNt2 StrNt2_ACN_Decode
#define DEC_OctExt OctExt_ACN_Decode
#define DEC_OctU OctU_Decode
#define DEC_Oct Oct_ACN_Decode
#define DEC_OctFU OctFU_Decode
#define DEC_OctF OctF_ACN_Decode
#define DEC_BitU BitU_Decode
#define DEC_Bit Bit_ACN_Decode
#define DEC_SmallU SmallU_Decode
#define DEC_Small Small_ACN_Decode
#define DEC_NegU NegU_Decode
#define DEC_Neg Neg_ACN_Decode
#define DEC_Int16 Int16_ACN_Decode
#define DEC_Int32S Int32S_ACN_Decode
#define DEC_Int12 Int12_ACN_Decode
#define DEC_UncU UncU_Decode
#define DEC_Unc Unc_ACN_Decode
#define DEC_RlU RlU_Decode
#define DEC_Rl Rl_ACN_Decode
#define DEC_RlB32 RlB32_ACN_Decode
#define DEC_RlL32 RlL32_ACN_Decode
#define DEC_RlL64 RlL64_ACN_Decode
#define DEC_BlUU BlUU_Decode
#define DEC_BlU BlU_ACN_Decode
#define DEC_BlT BlT_ACN_Decode
#define DEC_BlTF BlTF_ACN_Decode
#define DEC_NlP NlP_ACN_Decode
#define DEC_EnU EnU_Decode
#define DEC_En En_ACN_Decode
#define DEC_EnV EnV_ACN_Decode
#define DEC_ChU ChU_Decode
#define DEC_Ch Ch_ACN_Decode
#define DEC_OptUU OptUU_Decode
#define DEC_OptU OptU_ACN_Decode
#define DEC_SqAllU SqAllU_Decode
#define DEC_SqAll SqAll_ACN_Decode
#define DEC_LstRU LstRU_Decode
#define DEC_LstR LstR_ACN_Decode
#define DEC_LstRE LstRE_ACN_Decode
#define DEC_StrTU StrTU_Decode
#define DEC_StrT StrT_ACN_Decode
#define DEC_StrTA StrTA_ACN_Decode
#define DEC_StrRN StrRN_ACN_Decode
#define DEC_StrRUU StrRUU_Decode
#define DEC_StrRU StrRU_ACN_Decode
#define DEC_StrRFU StrRFU_Decode
#define DEC_StrRF StrRF_ACN_Decode
#define DEC_ChPR ChPR_ACN_Decode
#define DEC_VarP VarP_ACN_Decode
#define DEC_NlU NlU_ACN_Decode
static flag decode(const char*t, byte*d, long n)
{
    BitStream s; int err = 0;
    BitStream_AttachBuffer(&s, d, n);
    ROW(AscU, &, add("%llu", (unsigned long long)v);)
    ROW(AscUU, &, add("%llu", (unsigned long long)v);)
    ROW(AscS, &, addInt(v);)
    ROW(AscNtS, &, addInt(v);)
    ROW(Bcd, &, add("%llu", (unsigned long long)v);)
    ROW(BcdNtM, &, add("%llu", (unsigned long long)v);)
    ROW(AscM, &, add("%llu", (unsigned long long)v);)
    ROW(AscSM, &, addInt(v);)
    ROW(BlTF12, &, add("%llu", (unsigned long long)v);)
    ROW(StrExt7, &, addHex(v.s, strlen(v.s)); add(",%llu", v.t);)
    ROW(StrNt, &, addHex(v.s, strlen(v.s)); add(",%llu", v.t);)
    ROW(StrNt2, &, addHex(v.s, strlen(v.s)); add(",%llu", v.t);)
    ROW(OctExt, &, addHex(v.v.arr, (size_t)v.v.nCount); add(",%llu", v.t);)
    ROW(OctU, &, addHex(v.arr, (size_t)v.nCount);)
    ROW(Oct, &, addHex(v.arr, (size_t)v.nCount);)
    ROW(OctFU, &, addHex(v.arr, 3);)
    ROW(OctF, &, addHex(v.arr, 3);)
    ROW(BitU, &, addHex(v.arr, (size_t)(v.nCount+7)/8); add("/%llu", (unsigned long long)v.nCount);)
    ROW(Bit, &, addHex(v.arr, (size_t)(v.nCount+7)/8); add("/%llu", (unsigned long long)v.nCount);)
    ROW(SmallU, &, add("%llu", (unsigned long long)v);)
    ROW(Small, &, add("%llu", (unsigned long long)v);)
    ROW(NegU, &, addInt(v);)
    ROW(Neg, &, addInt(v);)
    ROW(Int16, &, add("%llu", (unsigned long long)v);)
    ROW(Int32S, &, addInt(v);)
    ROW(Int12, &, add("%llu", (unsigned long long)v);)
    ROW(UncU, &, addInt(v);)
    ROW(Unc, &, addInt(v);)
    ROW(RlU, &, addReal(v);)
    ROW(Rl, &, addReal(v);)
    ROW(RlB32, &, addReal(v);)
    ROW(RlL32, &, addReal(v);)
    ROW(RlL64, &, addReal(v);)
    ROW(BlUU, &, add("%llu", (unsigned long long)v);)
    ROW(BlU, &, add("%llu", (unsigned long long)v);)
    ROW(BlT, &, add("%llu", (unsigned long long)v);)
    ROW(BlTF, &, add("%llu", (unsigned long long)v);)
    ROW(NlP, &, add("%llu", v.t);)
    ROW(EnU, &, add("%llu", (unsigned long long)v);)
    ROW(En, &, add("%llu", (unsigned long long)v);)
    ROW(EnV, &, add("%llu", (unsigned long long)v);)
    ROW(ChU, &, if (v.kind == ChU_x_PRESENT) add("x=%llu", v.u.x); else if (v.kind == ChU_y_PRESENT) add("y=%llu", v.u.y); else add("z=%llu", v.u.z);)
    ROW(Ch, &, if (v.kind == Ch_x_PRESENT) add("x=%llu", v.u.x); else if (v.kind == Ch_y_PRESENT) add("y=%llu", v.u.y); else add("z=%llu", v.u.z);)
    ROW(OptUU, &, if (v.exist.x) add("%llu", v.x); else add("-",0); add(",%llu", v.t);)
    ROW(OptU, &, if (v.exist.x) add("%llu", v.x); else add("-",0); add(",%llu", v.t);)
    ROW(SqAllU, &, add("%llu/", v.a); add("%llu/", (unsigned long long)v.b.nCount); add("%llu/", (unsigned long long)v.c.kind-1); add("%llu", (unsigned long long)v.e);)
    ROW(SqAll, &, add("%llu/", v.a); add("%llu/", (unsigned long long)v.b.nCount); add("%llu/", (unsigned long long)v.c.kind-1); add("%llu", (unsigned long long)v.e);)
    ROW(LstRU, &, for (int i = 0; i < v.nCount; i++) add("%02X", v.arr[i]);)
    ROW(LstR, &, for (int i = 0; i < v.nCount; i++) add("%02X", v.arr[i]);)
    ROW(LstRE, &, for (int i = 0; i < v.v.nCount; i++) add("%02X", v.v.arr[i]); add(",%llu", v.t);)
    ROW(StrTU, , addHex(v, strlen(v));)
    ROW(StrT, , addHex(v, strlen(v));)
    ROW(StrTA, , addHex(v, strlen(v));)
    ROW(StrRN, &, addHex(v.s, strlen(v.s)); add(",%llu", v.t);)
    ROW(StrRUU, &, addHex(v.s, strlen(v.s)); add(",%llu", v.t);)
    ROW(StrRU, &, addHex(v.s, strlen(v.s)); add(",%llu", v.t);)
    ROW(StrRFU, &, addHex(v.s, strlen(v.s)); add(",%llu", v.t);)
    ROW(StrRF, &, addHex(v.s, strlen(v.s)); add(",%llu", v.t);)
    ROW(ChPR, &, if (v.c.kind == CcChPR_x_PRESENT) add("x=%llu", v.c.u.x); else if (v.c.kind == CcChPR_y_PRESENT) add("y=%llu", v.c.u.y); else add("z=%llu", v.c.u.z);)
    ROW(VarP, &, add("%llu,", v.v); add("%llu", v.t);)
    ROW(NlU, &, add("%llu", v.a);)
    printf("no type %s\n", t); exit(2);
}
int main(int argc, char**argv)
{
    char l[1024]; FILE*f = argc == 2 ? fopen(argv[1], "r") : NULL;
    if (!f) return 2;
    while (fgets(l, sizeof l, f)) {
        char*h = strchr(l, '|'), *e; byte*d; long n;
        if (l[0] == '#' || !h) { fputs(l, stdout); continue; }
        *h++ = 0; e = strchr(h, '|'); *e = 0; n = (long)(e - h) / 2;
        d = malloc(n ? (size_t)n : 1); /* the exact size: ASan sees a read past the end */
        for (long i = 0; i < n; i++) { char x[3] = { h[2*i], h[2*i+1], 0 }; d[i] = (byte)strtoul(x, NULL, 16); }
        o[0] = 0;
        printf("%s|%s|%s\n", l, h, decode(l, d, n) ? o : "REFUSED");
        free(d);
    }
    return 0;
}
