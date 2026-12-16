# C runtime: decoding through a fetch callback (`ASN1SCC_STREAMING`)

With `ASN1SCC_STREAMING` defined, the C runtime can decode a message that does not sit in one buffer: the decoder
reads one chunk at a time and asks the application for the next chunk through a callback. This page describes what
the runtime expects from that callback and which ACN encodings can be decoded this way. Encoding with a push
callback is described in [c-runtime-bound-checks.md](c-runtime-bound-checks.md#streaming-asn1scc_streaming).

## Setting up

- Compile every unit (runtime and generated code) with `-DASN1SCC_STREAMING`.
- The application defines two functions, once per program, used by every stream:

  ```c
  void fetchData(BitStream* pBitStrm, void* param);
  void pushData(BitStream* pBitStrm, void* param);
  ```

  Both must be defined, also when only one of them is used. `param` is the value given when the stream was attached;
  it tells the streams apart.
- Put the first chunk in a buffer and attach it with
  `BitStream_AttachBuffer2(&bs, buf, nFirstChunk, NULL, fetchParam)`. The fetch callback is used only when
  `fetchParam` is not `NULL`. The runtime never fetches the first chunk.

A stream attached with `BitStream_AttachBuffer`, or with `BitStream_AttachBuffer2` and a `NULL` fetch parameter, is
decoded as in a build without streaming: the buffer holds the whole message, and none of the limits below apply.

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

## Encodings with limits under a fetch callback

- **`--acn-v2` OCTET STRING / BIT STRING `CONTAINING` with a size field or an embedded length.** The decoder reads the
  contents in place, from the region of the stream that the size gives. No chunk is fetched while it does so: the
  whole region, from its first to its last bit, must be inside one chunk. A region that crosses the end of a chunk is
  rejected (`FALSE`, the error code of the `CONTAINING` type), even when the message is valid. When a region ends
  exactly at the end of a chunk, the next chunk is fetched after the region, as after any other read. The same holds
  for an `--acn-v2` OCTET STRING `CONTAINING` of a fixed ACN size whose contents do not always fill it (the decoder
  skips the padding after the contents); one whose contents always fill it is read like any other field. Without
  `--acn-v2`, the contents are decoded from a copy of the region and there is no limit.
- **`size deduced`** (see [deduced-size.md](deduced-size.md)). The number of elements is computed from the end of the
  data, which is not known while chunks are fetched. With a fetch callback the decoder returns `FALSE` with
  `ERR_ACN_DEDUCED_SIZE_FETCH` (-2) when it reaches such a field, also when the whole message is in the first chunk.
  Inside an `--acn-v2` `CONTAINING` region (see above) the region gives the end, and the field is decoded.
- **`align-to-next word` / `dword`**: correct only with chunks whose size is a multiple of 4 octets.
- **`termination-pattern`**: not supported with a fetch callback yet (the decoder looks ahead for the pattern and
  cannot go back to an earlier chunk); valid messages can be rejected.

All other encodings (uPER, the ACN default encoding, the ACN encodings of the primitive types, `align-to-next byte`,
CONTAINING without `--acn-v2`) decode with any chunk sizes.

## Error codes of the runtime

The error codes of generated functions are positive. The runtime's own codes are negative; the negative values are
reserved for it:

| code | name | meaning |
|---|---|---|
| -1 | `ERR_BITSTREAM_OVERFLOW` | an encoder's write did not fit in the buffer ([c-runtime-bound-checks.md](c-runtime-bound-checks.md)) |
| -2 | `ERR_ACN_DEDUCED_SIZE_FETCH` | a `size deduced` field decoded with a fetch callback (above) |

`ERR_ACN_DEDUCED_SIZE_FETCH` is defined in `asn1crt_encoding.h` of a streaming build when the generated code has a
`size deduced` field.
