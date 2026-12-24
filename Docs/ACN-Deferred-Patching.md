# ACN Deferred Patching (`--acn-v2`)

Deferred patching is an experimental code generation strategy for ACN encoding that eliminates temporary buffers, produces thread-safe code, and generates smaller, more readable C functions.

## The Problem

Consider a typical satellite protocol PDU where a header carries length and size fields that describe data appearing later in the bitstream:

**ASN.1 definition:**

```asn1
MyPDU ::= SEQUENCE {
   header  MyHeader,
   payload OCTET STRING (CONTAINING MyPayload)
}

MyHeader ::= SEQUENCE {}

MyPayload ::= SEQUENCE {
   a       INTEGER (0..1024),
   buffer1 OCTET STRING (SIZE(0..100))
}
```

**ACN annotations:**

```
MyPDU [] {
   header [] {
      payload-length  INTEGER [encoding pos-int, size 16],
      buffer1-length  INTEGER [encoding pos-int, size 8]
   },
   payload [size header.payload-length] {
      a       [encoding pos-int, size 32],
      buffer1 [size header.buffer1-length]
   }
}
```

The header contains two ACN-inserted determinant fields: `payload-length` (16 bits) controls the size of the entire `payload` blob, and `buffer1-length` (8 bits) controls the size of `buffer1` inside the payload. Both values must be written to the bitstream *before* the payload data, but their values are only known *after* encoding the payload.

### Legacy generated code

Without `--acn-v2`, the compiler solves this chicken-and-egg problem by encoding the payload to a temporary buffer first, measuring the result, then writing the determinant values and copying the bytes:

```c
flag MyPDU_ACN_Encode(const MyPDU* pVal, BitStream* pBitStrm,
                      int* pErrCode, flag bCheckConstraints)
{
    flag ret = TRUE;
    asn1SccUint MyPDU_header_payload_length;
    asn1SccUint MyPDU_header_buffer1_length;

    /* Problem 1: static buffer -- not thread-safe, not reentrant */
    static byte arr[MyPayload_REQUIRED_BYTES_FOR_ACN_ENCODING];
    BitStream bitStrm;

    /* Step 1: encode the ENTIRE payload to a temporary bitstream */
    BitStream_Init(&bitStrm, arr, sizeof(arr));
    BitStream* pBitStrm_save = pBitStrm;
    pBitStrm = &bitStrm;

    /* Problem 3: parent function reaches directly into child fields */
    Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_32(pBitStrm, pVal->payload.a);
    ret = BitStream_EncodeOctetString_no_length(pBitStrm,
              pVal->payload.buffer1.arr, pVal->payload.buffer1.nCount);
    pBitStrm = pBitStrm_save;

    /* Step 2: compute determinant values from the temporary encoding */
    MyPDU_header_payload_length = bitStrm.currentBit == 0
        ? bitStrm.currentByte : (bitStrm.currentByte + 1);
    MyPDU_header_buffer1_length = pVal->payload.buffer1.nCount;

    /* Step 3: write determinant values to the real stream */
    Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_16(pBitStrm,
        MyPDU_header_payload_length);
    Acn_Enc_Int_PositiveInteger_ConstSize_8(pBitStrm,
        MyPDU_header_buffer1_length);

    /* Step 4: copy the already-encoded payload bytes -- Problem 2: double encoding */
    ret = BitStream_EncodeOctetString_no_length(pBitStrm,
              arr, (int)MyPDU_header_payload_length);

    return ret;
}
```

This approach has three problems:

1. **Static buffer** (`static byte arr[...]`) -- the temporary buffer is `static`, making the function non-reentrant and not thread-safe. Using a stack buffer instead risks stack overflow for large payloads.

2. **Double encoding** -- the payload data is encoded twice: first to the temporary buffer (to learn its size), then the raw bytes are bulk-copied to the real bitstream.

3. **Monolithic function** -- the parent `MyPDU_ACN_Encode` directly accesses child type fields (`pVal->payload.a`, `pVal->payload.buffer1.arr`). No calls to `MyPayload_ACN_Encode` are generated. Everything is inlined into one large function that is hard to read and debug.


## The Solution: Deferred Patching

Instead of computing determinant values upfront, deferred patching uses a three-step approach:

1. **Reserve space** -- write placeholder bits at the determinant's position and save that position
2. **Encode data** -- encode the payload fields directly to the real bitstream (single pass)
3. **Patch** -- seek back to the saved position, write the now-known determinant value, and restore the stream position

### Runtime primitives

The C runtime provides three building blocks:

```c
/* Holds a saved bitstream position + the determinant value */
typedef struct {
    AcnBitStreamPos pos;     /* where in the stream the determinant lives */
    flag            is_set;  /* has the value been written? (for shared determinants) */
    flag            in_stream; /* is the determinant in the stream? (set by InitDet / where it is decoded) */
    asn1SccUint     value;   /* the determinant value */
} AcnInsertedFieldRef;

/* Reserve space: write 'size' zero bits, save position in 'det', set in_stream */
void Acn_InitDet_<name>(BitStream* pBitStrm, AcnInsertedFieldRef* det);

/* Patch: seek back to det->pos, write value 'v', restore stream position */
flag Acn_PatchDet_<name>(asn1SccUint v, BitStream* pBitStrm,
                         AcnInsertedFieldRef* det, int* pErrCode);
```

The `<name>` suffix matches the encoding class -- for example, `Acn_InitDet_U16_BE` / `Acn_PatchDet_U16_BE` for a 16-bit big-endian unsigned integer, or `Acn_InitDet_U8` / `Acn_PatchDet_U8` for an 8-bit unsigned.

### Generated code with `--acn-v2`

With deferred patching, the compiler produces three focused functions instead of one monolithic block:

**Parent function** -- a thin orchestrator:

```c
flag MyPDU_ACN_Encode(const MyPDU* pVal, BitStream* pBitStrm,
                      int* pErrCode, flag bCheckConstraints)
{
    flag ret = TRUE;
    AcnInsertedFieldRef buffer1_length;
    AcnInsertedFieldRef payload_length;

    /*Encode header*/
    ret = MyPDU_header_ACN_Encode(&pVal->header, pBitStrm, pErrCode, FALSE,
                                  &buffer1_length, &payload_length);
    if (ret) {
        /*Encode payload*/
        ret = MyPDU_payload_ACN_Encode(&pVal->payload, pBitStrm, pErrCode, FALSE,
                                       &buffer1_length, &payload_length);
    }
    return ret;
}
```

The parent declares `AcnInsertedFieldRef` structs on the stack and passes them by pointer to the child functions. No temporary buffers, no direct access to child type fields.

**Header encoder** -- reserves space for determinants:

```c
flag MyPDU_header_ACN_Encode(const MyHeader* pVal, BitStream* pBitStrm,
    int* pErrCode, flag bCheckConstraints,
    AcnInsertedFieldRef* MyPDU_header_buffer1_length,
    AcnInsertedFieldRef* MyPDU_header_payload_length)
{
    flag ret = TRUE;

    /* Reserve 16 bits for payload-length, save position */
    Acn_InitDet_U16_BE(pBitStrm, MyPDU_header_payload_length);
    if (ret) {
        /* Reserve 8 bits for buffer1-length, save position */
        Acn_InitDet_U8(pBitStrm, MyPDU_header_buffer1_length);
    }
    return ret;
}
```

**Payload encoder** -- encodes data, then patches determinant values:

```c
flag MyPDU_payload_ACN_Encode(const MyPayload* pVal, BitStream* pBitStrm,
    int* pErrCode, flag bCheckConstraints,
    AcnInsertedFieldRef* MyPDU_payload_buffer1_length,
    AcnInsertedFieldRef* MyPDU_payload_payload_length)
{
    flag ret = TRUE;

    {
        AcnBitStreamPos acn_data_start = Acn_BitStream_GetPos(pBitStrm);

        /*Encode a*/
        Acn_Enc_Int_PositiveInteger_ConstSize_big_endian_32(pBitStrm, pVal->a);
        if (ret) {
            /*Encode buffer1*/
            ret = BitStream_EncodeOctetString_no_length(pBitStrm,
                      pVal->buffer1.arr, pVal->buffer1.nCount);
        }

        if (ret) {
            /* Measure how many bytes were written */
            AcnBitStreamPos acn_data_end = Acn_BitStream_GetPos(pBitStrm);
            asn1SccUint acn_nCount = Acn_BitStream_DistanceInBytes(
                                         acn_data_start, acn_data_end);
            /* Patch payload-length back in the header */
            ret = Acn_PatchDet_U16_BE((asn1SccUint)acn_nCount, pBitStrm,
                                       MyPDU_payload_payload_length, pErrCode);
        }
    }

    /* Patch buffer1-length back in the header */
    ret = Acn_PatchDet_U8((asn1SccUint)pVal->buffer1.nCount, pBitStrm,
                           MyPDU_payload_buffer1_length, pErrCode);

    return ret;
}
```

The payload encoder writes field data directly to the real bitstream in a single pass. After encoding, it measures the byte distance (for `CONTAINING` size) and patches both determinant values back into their reserved positions in the header.

### Shared determinant consistency

When the same determinant is consumed by multiple fields, `Acn_PatchDet_*` performs a consistency check: if `is_set` is already true, it verifies that the new value matches the previously written one. A mismatch returns `ERR_ACN_DET_CONSISTENCY_MISMATCH`.

### Determinants in an absent component

A determinant may lie in an OPTIONAL (or ALWAYS ABSENT) component while a field outside that component uses it (for
example `header [present-when flg] { n ... }, pl <header.n> [present-when flg2]`). When the component is absent, the
determinant is not in the stream: no `Acn_InitDet_*` ran, `in_stream` stays FALSE, and every `Acn_PatchDet_*` of it
writes nothing and succeeds, so the encoding is the same as without `--acn-v2`. The decoder sets `in_stream` where it
reads such a determinant, and a field that uses it through a reference fails with its own error code when the
reference says the determinant is not in the stream. A reference declared before a SEQUENCE OF loop is reset at the
start of every element whose components may hold it.

### Determinants exported to the enclosing type

A determinant may be declared inside a referenced type and control a field of
the enclosing type:

```
Chain ::= SEQUENCE { first Byte, second Last OPTIONAL }

Byte [] { more BOOLEAN [true-value '1'B], bits [encoding pos-int, size 7] }
Chain [] { first [], second [present-when first.more] }
```

The legacy backend rejects this ("Unused ACN inserted field", since `more`
determines nothing inside `Byte`). With `--acn-v2`, `Chain` passes an
`AcnInsertedFieldRef` to the encoder of `first`, which reserves the bit, and
patches it once `second` has been encoded. The same works through several
reference levels (`present-when o.b.more`).

`Byte` on its own has no value for `more`, so no standalone ACN
encoder/decoder (and no automatic test case) is generated for it, as for a
type with ACN parameters, and the compiler prints a warning:

```
myfile.acn:3:10: warning: ACN field 'more' determines a field outside type 'Byte'; with --acn-v2 its value is determined by the enclosing type, so no standalone ACN encoder/decoder is generated for 'Byte'.
```

An ACN field that determines nothing is still an error, as in legacy mode.
This includes a usage of `Byte` whose enclosing type does not consume `more`.


## How to Use It

Add `--acn-v2` to the `asn1scc` command line:

```bash
asn1scc -c -ACN --acn-v2 -atc -o out/ myfile.asn1 myfile.acn
```

The alternate flag name `-acnDeferred` is also accepted.

**Limitations:**
- C and Ada backends (experimental)
- Ada: a `mapping-function` needs its package (`Pkg.f` in the ACN or `-mfm`), see [acn-mapping-functions.md](acn-mapping-functions.md)
- A determinant field that is written before its value is known (its consumers are encoded in another function) needs
  an encoding of a fixed width: `pos-int`, `twos-complement` (big- or little-endian), `BCD` or `ASCII` with a `size`, or
  uPER of a constrained range. A null-terminated INTEGER or ENUMERATED determinant, and an INTEGER one in uPER of an
  unbounded or extensible range, are rejected with an error at the field (legacy ACN supports them). A consumer in the
  same SEQUENCE is encoded in another function too when its type is a type assignment (`data Blob`) or a CONTAINING.
  For a determinant whose consumers all have their types written in place in the same SEQUENCE, any encoding works.
- When `--acn-v2` is omitted, the compiler produces identical output to before -- there is no regression

## Benefits

- **Thread-safe** -- no `static` buffers; all state lives on the stack
- **No stack overflow risk** -- no large temporary byte arrays
- **Single-pass encoding** -- data is written once, directly to the output bitstream
- **Readable code** -- each function encodes only its own type's fields
- **Proper function decomposition** -- the parent is a thin orchestrator; type-specific logic stays in type-specific functions

## Supported ACN Patterns

The following cross-boundary ACN patterns are handled by deferred patching:

| Pattern | Description |
|---------|-------------|
| `CONTAINING` (OCTET STRING) | Size measured in bytes via `Acn_BitStream_DistanceInBytes` |
| `CONTAINING` (BIT STRING) | Size measured in bits via `Acn_BitStream_DistanceInBits` |
| Size determinant | Integer field determines array/string element count |
| Presence (boolean) | 1-bit flag determines OPTIONAL field presence |
| Presence (integer) | Integer value encodes presence condition |
| CHOICE determinant | Enumerated field selects CHOICE alternative |
| Cross-boundary references | Determinant in one type, data in another (passed via `AcnInsertedFieldRef*`) |
| Shared determinants | Same determinant consumed by multiple fields (consistency-checked) |
| Exported determinants | Determinant declared in a referenced type, consumed by the enclosing type |
| `CONTAINING` through a parameterized CHOICE | The size parameter bounds the region of the selected alternative |
| Mapped size determinant | The `mapping-function` is applied to the measured size before patching |

### Alignment inside the contents of a `CONTAINING`

An `align-to-next` inside the contents of an OCTET / BIT STRING `CONTAINING` counts from the first bit of the
contents, as when the contents are encoded alone, and as legacy encodes them (in a stream of their own). `--acn-v2`
encodes and decodes the contents in place, on the enclosing stream, so the stream carries the start of the contents
(`BitStream.alignOrigin` in C, `Bitstream.Align_Origin` in Ada, modulo 32 bits), set right before the contents (after
the region's own length field and the `CONTAINING`'s own `align-to-next`, which belongs to the enclosing type) and set
back after them. Earlier versions of `--acn-v2` (Issue 307) counted from the start of the buffer, which gave other bytes
than legacy whenever the contents did not start at a multiple of the alignment.

For a parameterized CHOICE whose CONTAINING alternatives share one size parameter, the region measured by the
parameter is the whole CHOICE body; the alignment origin is the start of the selected alternative's contents, so the
contents' bytes equal their encoding alone. The CHOICE's own `align-to-next` and an alternative's `align-to-next` at
the site are not part of the contents and keep counting in the enclosing coordinates.
