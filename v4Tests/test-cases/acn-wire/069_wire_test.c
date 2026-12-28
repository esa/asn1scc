/* ACN checks of 069.asn1 / 069.acn (run by v4Tests/scripts/runWireTests.sh, legacy and --acn-v2).
   Fit: a value of the 12-bit x that does not fit, encoded without the constraint check: the encoder returns FALSE with
   ERR_BITSTREAM_OVERFLOW (it wrote more bits than the field has and returned TRUE when x was negative). -100 and 100
   encode byte by byte as before.
   Zeros, only with -DASN1SCC_STREAMING: encoded through a push callback that leaves old octets (FF) in the chunk, for every
   chunk size, with one buffer and with two in turn: the encoder clears the chunk, so the message is the one of a single
   buffer. */
#include <stdio.h>
#include <string.h>

#include "069.h"

static int failures;

static void check(int ok, const char* what, long v)
{
    if (!ok) {
        printf("FAILED %s (%ld)\n", what, v);
        failures++;
    }
}

static void f_row(int x, const char* expected)
{
    byte buf[Fit_REQUIRED_BYTES_FOR_ACN_ENCODING + 8];
    BitStream s;
    Fit v = {.x = x, .y = 5, .z = 0xA6};
    int e = 0;
    BitStream_Init(&s, buf, sizeof buf);
    flag ok = Fit_ACN_Encode(&v, &s, &e, FALSE);
    if (expected == NULL) {
        check(!ok && e == ERR_BITSTREAM_OVERFLOW, "Fit.x does not fit: not refused", x);
    } else {
        check(ok && e == 0 && BitStream_GetLength(&s) == 3 && s.currentBit == 0, "Fit: encode", x);
        check(memcmp(buf, expected, 3) == 0, "Fit: octets", x);
    }
}

#ifdef ASN1SCC_STREAMING
typedef struct {
    byte out[256];
    size_t n;
    byte* other; /* the second buffer, NULL: the callback keeps the one buffer */
} Sink;

void fetchData(BitStream* s, void* param)
{
    (void)param;
    s->count = 0;
}

void pushData(BitStream* s, void* param)
{
    Sink* k = param;
    memcpy(k->out + k->n, s->buf, (size_t)s->count);
    k->n += (size_t)s->count;
    if (k->other != NULL) {
        byte* used = s->buf;
        s->buf = k->other;
        k->other = used;
    }
    memset(s->buf, 0xFF, (size_t)s->count);
}

static void z_rows(void)
{
    static const Zeros values[] = {
        {.a = FALSE, .f = {.nCount = 0}},
        {.a = TRUE, .b = 1, .c = TRUE, .d = 256, .e = 1, .f = {.nCount = 5, .arr = {0, 0, 1, 0, 0}}, .g = 1, .h = 0, .j = TRUE},
        {.a = TRUE, .b = 0x01000001, .d = 0x10, .f = {.nCount = 1, .arr = {0x80}}, .g = -1, .h = 256, .i = TRUE},
    };
    for (size_t i = 0; i < sizeof values / sizeof values[0]; i++) {
        byte plain[Zeros_REQUIRED_BYTES_FOR_ACN_ENCODING];
        BitStream p;
        int e = 0;
        BitStream_Init(&p, plain, sizeof plain);
        check(Zeros_ACN_Encode(&values[i], &p, &e, TRUE), "Zeros: encode in one buffer", (long)i);
        size_t length = (size_t)BitStream_GetLength(&p);
        for (long chunk = 1; chunk <= (long)length + 1; chunk++) {
            for (int buffers = 1; buffers <= 2; buffers++) {
                byte b1[sizeof plain + 1], b2[sizeof plain + 1];
                Sink k = {.n = 0, .other = buffers == 2 ? b2 : NULL};
                BitStream s;
                memset(b1, 0, sizeof b1);
                memset(b2, 0xFF, sizeof b2);
                BitStream_AttachBuffer2(&s, b1, chunk, &k, NULL);
                check(Zeros_ACN_Encode(&values[i], &s, &e, TRUE), "Zeros: encode, chunk size", chunk);
                /* the last chunk is not pushed */
                size_t rest = (size_t)BitStream_GetLength(&s);
                memcpy(k.out + k.n, s.buf, rest);
                check(k.n + rest == length && s.currentBit == p.currentBit, "Zeros: length, chunk size", chunk);
                check(memcmp(k.out, plain, length) == 0, "Zeros: octets, chunk size", chunk);
            }
        }
    }
}
#endif

int main(void)
{
    f_row(-100, "\xF9\xC5\xA6");
    f_row(100, "\x06\x45\xA6");
    f_row(-20000, NULL);
    f_row(20000, NULL);
#ifdef ASN1SCC_STREAMING
    z_rows();
#endif
    if (failures == 0)
        printf("acn-wire 069: all checks passed\n");
    return failures != 0;
}
