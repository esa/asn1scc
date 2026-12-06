/* Checks of 028s.asn1 / 028s.acn (run by v4Tests/scripts/runWireTests.sh, --acn-v2, built with ASN1SCC_STREAMING and
   ASan / UBSan; Issue 307, cycle i307 review F1): an align-to-next inside the contents of a CONTAINING region (alignment
   origin not 0) in a streaming chunk buffer with a push callback. The alignment must pass the end of a chunk like the
   other alignments do: byte by byte, pushing each full chunk, so that no write lands outside the chunk buffer (the
   buffer is malloc'ed with exactly the chunk size, so ASan sees one byte past it). T: dword padding that crosses one or
   more chunk ends (contents start at bit 37); T2: byte padding that ends exactly at the end of a 2-octet chunk (contents
   start at bit 8, the padding runs from bit 11 to 16). Every chunk size from 1 to 16 octets: the encoder returns TRUE,
   the position stays inside the chunk; a chunk that holds the whole encoding gives the bytes of the same encoding into
   a plain buffer (smaller chunks give other bytes: the acn-v2 length patch and the chunk-relative alignment need the
   whole encoding in one buffer, a documented limit). */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "028s.h"

#define CHECK(c)                                                                          \
    do {                                                                                  \
        if (!(c)) {                                                                       \
            fprintf(stderr, "%s:%d: %s, chunk %ld: check failed: %s\n", __FILE__, __LINE__, \
                    cur_name, cur_chunk, #c);                                             \
            abort();                                                                      \
        }                                                                                 \
    } while (0)

static const char* cur_name = "";
static long cur_chunk = 0;
static byte pushed[256];
static long nPushed = 0;

void pushData(BitStream* pBitStrm, void* param)
{
    (void)param;
    if (nPushed + pBitStrm->count <= (long)sizeof(pushed))
        memcpy(pushed + nPushed, pBitStrm->buf, (size_t)pBitStrm->count);
    nPushed += pBitStrm->count;
    memset(pBitStrm->buf, 0, (size_t)pBitStrm->count);
}
void fetchData(BitStream* pBitStrm, void* param)
{
    (void)pBitStrm;
    (void)param;
}

typedef flag (*enc_t)(const void* v, BitStream* s, int* e);
static flag enc_T(const void* v, BitStream* s, int* e) { return T_ACN_Encode((const T*)v, s, e, TRUE); }
static flag enc_T2(const void* v, BitStream* s, int* e) { return T2_ACN_Encode((const T2*)v, s, e, TRUE); }

static void check(const char* name, enc_t f, const void* v)
{
    static byte whole[64];
    BitStream s;
    int e = 0;
    long nBytes;
    cur_name = name;
    /* the plain encoding */
    BitStream_Init(&s, whole, sizeof whole);
    CHECK(f(v, &s, &e));
    nBytes = s.currentByte + (s.currentBit != 0);
    for (long c = 1; c <= 16; c++) {
        byte* chunk = malloc((size_t)c);
        cur_chunk = c;
        CHECK(chunk != NULL);
        nPushed = 0;
        e = 0;
        BitStream_Init(&s, chunk, c);
        s.pushDataPrm = &nPushed;
        CHECK(f(v, &s, &e));
        CHECK(e == 0);
        CHECK(s.currentByte < s.count);
        CHECK(s.alignOrigin == 0);
        if (c >= nBytes) {
            /* the whole encoding stayed in the chunk (a chunk filled exactly is pushed when the position reaches its end) */
            CHECK(nPushed == 0 || nPushed == c);
            CHECK(memcmp(nPushed != 0 ? pushed : chunk, whole, (size_t)nBytes) == 0);
        }
        free(chunk);
    }
}

int main(void)
{
    static T t;
    static T2 t2;
    memset(&t, 0, sizeof t);
    t.b = 5; t.payload.c = 3; t.payload.x = TRUE; t.payload.y = 0xA5; t.z = 2;
    check("T (dword padding across chunk ends)", enc_T, &t);
    memset(&t2, 0, sizeof t2);
    t2.payload.c = 3; t2.payload.x = TRUE; t2.payload.y = 0xA5; t2.z = 2;
    check("T2 (byte padding ending at a chunk end)", enc_T2, &t2);
    printf("028s: all chunk sizes OK\n");
    return 0;
}
