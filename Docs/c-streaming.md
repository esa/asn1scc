# C runtime: streaming through fetch and push callbacks (`ASN1SCC_STREAMING`)

With `ASN1SCC_STREAMING` defined, the C runtime can encode or decode a message that does not sit in one buffer: the
encoder hands each full chunk to the application through a push callback, and the decoder reads one chunk at a time
and asks the application for the next one through a fetch callback. This page describes what the runtime expects from
the two callbacks and which ACN encodings work this way. The bound checks of the encoder writes are described in
[c-runtime-bound-checks.md](c-runtime-bound-checks.md).

## Setting up

- Compile every unit (runtime and generated code) with `-DASN1SCC_STREAMING`.
- The application defines two functions, once per program, used by every stream:

  ```c
  void fetchData(BitStream* pBitStrm, void* param);
  void pushData(BitStream* pBitStrm, void* param);
  ```

  Both must be defined, also when only one of them is used. `param` is the value given when the stream was attached;
  it tells the streams apart.
- Decoding: put the first chunk in a buffer and attach it with
  `BitStream_AttachBuffer2(&bs, buf, nFirstChunk, NULL, fetchParam)`. The fetch callback is used only when
  `fetchParam` is not `NULL`. The runtime never fetches the first chunk.
- Encoding: zero the chunk buffer and attach it with `BitStream_AttachBuffer2(&bs, buf, chunkSize, pushParam, NULL)`.
  The push callback is used only when `pushParam` is not `NULL`.

A stream attached with `BitStream_AttachBuffer`, or with `BitStream_AttachBuffer2` and a `NULL` fetch parameter, is
decoded as in a build without streaming: the buffer holds the whole message, and none of the decoding limits below
apply. The same holds for encoding without a push parameter (the buffer is then checked as described in
[c-runtime-bound-checks.md](c-runtime-bound-checks.md)).

## When the runtime calls `fetchData`

The runtime calls `fetchData(pBitStrm, param)` when a read leaves the position at the end of the chunk
(`pBitStrm->currentByte == pBitStrm->count`). The call comes right after the last octet of the chunk has been read,
not when the next octet is needed:

- when a message ends exactly at the end of a chunk, the callback is called once more after its last octet;
- when several messages follow each other in one stream, that call hands out octets of the next message, and the next
  decode has to start where this one stopped;
- a callback that waits for more data blocks there.

At the call, `currentByte == count`. `currentBit` may be other than 0: an octet that starts in one chunk and ends in
the next is read in two parts, with the fetch between them.

## What `fetchData` does

- It hands out the next chunk and sets `pBitStrm->count` to its number of octets (at least 1).
- The chunk can be written into the same buffer, or the callback can point `pBitStrm->buf` to another buffer.
  `count` must not exceed the size of that buffer. The callback owns the buffers: the runtime keeps no pointer into a
  previous buffer and no position in it, so the callback may free or reuse the previous buffer.
- It must not change `currentByte` or `currentBit`. The runtime sets `currentByte` to 0 after the call.
- At the end of the data, or on an error of the source, it sets `count` to 0, and keeps returning 0 if it is called
  again. There is no return value: an error of the source has to be recorded in `param`. With `count = 0` the next
  read fails and the decoder returns `FALSE`.

After a decode that returned `TRUE`, the position in the current chunk is `currentByte` / `currentBit`. After a
decode that returned `FALSE`, the stream (position, `count`, fetch parameter) is unspecified: attach it again before
the next decode.

## Encodings with limits when decoding through a fetch callback

- **`--acn-v2` OCTET STRING / BIT STRING `CONTAINING` with a size field or an embedded length.** The decoder reads the
  contents in place, from the region of the stream that the size gives. No chunk is fetched while it does so: the
  whole region, from its first to its last bit, must be inside one chunk. A region that crosses the end of a chunk is
  rejected (`FALSE`, the error code of the `CONTAINING` type), even when the message is valid. When a region ends
  exactly at the end of a chunk, the next chunk is fetched after the region, as after any other read. The same holds
  for an `--acn-v2` OCTET STRING `CONTAINING` of a fixed ACN size whose contents do not always fill it (the decoder
  skips the padding after the contents), except for the error code: contents that cross the end of the chunk fail at
  their own read, with the error code of the contents; only padding that crosses it gives the code of the
  `CONTAINING` type. One whose contents always fill it is read like any other field. Without
  `--acn-v2`, the contents are decoded from a copy of the region and there is no limit.
- **`size deduced`** (see [deduced-size.md](deduced-size.md)). The number of elements is computed from the end of the
  data, which is not known while chunks are fetched. With a fetch callback the decoder returns `FALSE` with
  `ERR_ACN_DEDUCED_SIZE_FETCH` (-2) when it reaches such a field, also when the whole message is in the first chunk.
  Inside an `--acn-v2` `CONTAINING` region (see above) the region gives the end, and the field is decoded.
- **`align-to-next word` / `dword`**: correct only with chunks whose size is a multiple of 4 octets.
- **`termination-pattern`**: not supported with a fetch callback yet (the decoder looks ahead for the pattern and
  cannot go back to an earlier chunk); valid messages can be rejected.
- **`post-decoding-validator`**: the decoder passes the user function copies of the stream taken at the start of the
  SEQUENCE and at each component. Each copy holds the `buf` pointer and the position of the chunk that was current
  then; when the components are spread over several chunks, the copies point into earlier chunks (into buffers the
  fetch callback may have reused or freed). The same holds for the copies a `post-encoding-function` receives when
  encoding through a push callback.

All other encodings (uPER, the ACN default encoding, the ACN encodings of the primitive types, `align-to-next byte`,
CONTAINING without `--acn-v2`) decode with any chunk sizes.

## Encoding through a push callback

The runtime calls `pushData(pBitStrm, param)` when a write fills the chunk (`pBitStrm->currentByte ==
pBitStrm->count`), before anything is written past its end; this also happens inside a run of zero bits and inside
the padding of an alignment. Then:

- octets `0 .. count - 1` of `pBitStrm->buf` are complete: the callback delivers them (sends, copies, queues);
- the callback leaves a buffer for the next chunk that is **zeroed** and has the **same capacity**: either it clears
  the same buffer, or it points `pBitStrm->buf` to another zeroed buffer of at least `count` octets. It must not
  change `count`, `currentByte` or `currentBit` (the runtime sets `currentByte` to 0 after the call). The buffer has to
  be zeroed because the encoder does not write the bits that a run of zeros or an alignment padding skips;
- there is no return value: an error of the sink has to be recorded in `param`.

After the encoder returns, the last chunk is not pushed: the application delivers octets `0 .. currentByte - 1`, and
one more octet when `currentBit` is not 0.

Limits:

- `align-to-next word` / `dword` count from the start of the current chunk: the encoding is the same as without
  streaming only with chunks whose size is a multiple of 4 octets.
- The `--acn-v2` encoders write some values a second time after the data that follows them: a determinant whose value
  is known only later, and the length of an OCTET / BIT STRING `CONTAINING` region. Such a value is written at its
  position in the current chunk. When that value and the data after it are not in the same chunk, the encoding is
  wrong (the encoder does not detect it yet). Encode with `--acn-v2` only when the whole encoding fits in one chunk.
  Without `--acn-v2` every value is written once, in order.

## Error codes of the runtime

The error codes of generated functions are positive. Negative values are reserved for the runtime, and the codes added
for the bound checks and for streaming are negative (the older runtime codes 101–104 and 200–203 are in `asn1crt.h`):

| code | name | meaning |
|---|---|---|
| -1 | `ERR_BITSTREAM_OVERFLOW` | an encoder's write did not fit in the buffer ([c-runtime-bound-checks.md](c-runtime-bound-checks.md)) |
| -2 | `ERR_ACN_DEDUCED_SIZE_FETCH` | a `size deduced` field decoded with a fetch callback (above) |

`ERR_ACN_DEDUCED_SIZE_FETCH` is defined in `asn1crt_encoding.h` of a streaming build when the generated code has a
`size deduced` field.
