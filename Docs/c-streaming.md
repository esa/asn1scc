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
- Encoding: zero the buffer of the first chunk and attach it with
  `BitStream_AttachBuffer2(&bs, buf, chunkSize, pushParam, NULL)`; `BitStream_Init2` with the same arguments does both.
  The push callback is used only when `pushParam` is not `NULL`.

In a streaming build `BitStream` has more members: `chunkBase` (see "Position in the message" below) and the
look-ahead copy of a termination pattern check (see "Termination patterns"). Set up streams with these functions, or
zero the structure.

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
  decode has to start where this one stopped, after `BitStream_StartMessage(&bs)` (see "Several messages on one
  stream");
- a callback that waits for more data blocks there;
- a `termination-pattern` check looks ahead up to the length of the pattern (see "Termination patterns"): it can call
  the callback for up to that many octets before the decoder consumes them.

At the call, `currentByte == count`. `currentBit` may be other than 0: an octet that starts in one chunk and ends in
the next is read in two parts, with the fetch between them.

## What `fetchData` does

- It hands out the next chunk and sets `pBitStrm->count` to its number of octets (at least 1).
- The chunk can be written into the same buffer, or the callback can point `pBitStrm->buf` to another buffer.
  `count` must not exceed the size of that buffer. The callback owns the buffers: the runtime keeps no pointer into a
  previous buffer and no position in it, so the callback may free or reuse the previous buffer.
- It must not change `currentByte` or `currentBit`. The runtime sets `currentByte` to 0 after the call. It sets `buf`
  and `count` directly: it must not attach the stream again (that would reset the position and `chunkBase`).
- At the end of the data, or on an error of the source, it sets `count` to 0, and keeps returning 0 if it is called
  again. There is no return value: an error of the source has to be recorded in `param`. With `count = 0` the next
  read fails and the decoder returns `FALSE`.

After a decode that returned `TRUE`, the position in the current chunk is `currentByte` / `currentBit`, and `buf` is
the buffer the callback gave last. After a decode that returned `FALSE`, the stream (position, `buf`, `count`, fetch
parameter) is unspecified: `buf` can point into the look-ahead copy inside the `BitStream`, so free or reuse the
buffers through the application's own pointers (e.g. kept in `param`), never through `buf`, and attach the stream
again before the next decode.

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
- **`termination-pattern`** with a pattern longer than the look-ahead window (see "Termination patterns"): `FALSE`
  with the error code of the type whose pattern it is, at the first check of the pattern, also when the whole message
  is in the first chunk.
- **`post-decoding-validator`**: the decoder passes the user function copies of the stream taken at the start of the
  SEQUENCE and at each component. Each copy holds the `buf` pointer and the position of the chunk that was current
  then; when the components are spread over several chunks, the copies point into earlier chunks (into buffers the
  fetch callback may have reused or freed). A copy taken while the decoder reads from the look-ahead copy of a
  termination pattern check points into that copy, inside the original stream, which a later check overwrites. The
  same holds for the copies a `post-encoding-function` receives when encoding through a push callback.

All other encodings (uPER, the ACN default encoding, the ACN encodings of the primitive types, `align-to-next byte` /
`word` / `dword`, CONTAINING without `--acn-v2`, `termination-pattern` within the window) decode with any chunk
sizes. An alignment counts from the start of the
message, i.e. from where the stream was attached or from the last `BitStream_StartMessage` (see "Several messages on
one stream"): when the data ends inside the padding of an alignment, the decoder fails as without streaming.

## Termination patterns

A SEQUENCE OF, OCTET STRING or BIT STRING with `size null-terminated` is decoded by checking, before each element,
whether the termination pattern follows; when it does not, the decoder goes back to where the check started and reads
the element. With a fetch callback the pattern can reach into the next chunks, while the callback may already have
replaced or freed the buffer of the current one. The runtime therefore copies the octets the check needs (the rest
of the current chunk and the first octets of the next ones, fetched as needed) into a look-ahead window inside the
`BitStream`, compares the pattern there, and then lets the decoder read from that copy: a read goes on in the copy of
each chunk, in order, and then in the chunk the callback gave last. The chunk ends stay where they are (an `--acn-v2`
`CONTAINING` region in the copied octets must still lie inside one chunk), and alignments still count from the start of
the message. Before each fetch the runtime puts the stream back on the buffer the callback gave last, at its end, so
the callback always gets its own buffer. A decode that returns `TRUE` never ends in the copy. The strings of
`IA5String` / `NumericString` with an ASCII termination pattern are read forwards and use no copy.

The window holds `ASN1SCC_PATTERN_WINDOW` octets (16 by default; define it, 2 to 255, when compiling every unit to
change it). A pattern of up to `8 × (ASN1SCC_PATTERN_WINDOW − 1)` bits (120 bits, 15 octets, by default) fits from any
bit position; a longer one fits when its length plus the bit position where it is checked (0 to 7 within the octet)
is at most `8 × ASN1SCC_PATTERN_WINDOW`. A pattern that does not fit is not looked for: the decode
returns `FALSE` with the error code of the type (see the limits above). ACN accepts patterns of any length for
SEQUENCE OF / OCTET STRING / BIT STRING; those of INTEGER and the strings have at most 10 octets. The patterns need
not be whole octets (e.g. `'11111'B`).

When the data ends (`count = 0`) before the octets of a check are there, the check fails and so does the decode, as
without streaming when the buffer ends inside the pattern.

Before this change (versions up to 4.9.232.0) the check read past the end of a chunk and went back to a position of
the previous chunk in the new one: valid messages were rejected, and some decodes returned `TRUE` with wrong values or
accepted invalid data. Independently of streaming, a C decoder of a null-terminated SEQUENCE OF or OCTET STRING
accepted a missing pattern after the maximum number of elements (Ada rejected it); it now returns `FALSE` with the
type's error code.

## Encoding through a push callback

The runtime calls `pushData(pBitStrm, param)` when a write fills the chunk (`pBitStrm->currentByte ==
pBitStrm->count`), before anything is written past its end; this also happens inside a run of zero bits and inside
the padding of an alignment. Then:

- octets `0 .. count - 1` of `pBitStrm->buf` are complete: the callback delivers them (sends, copies, queues);
- the callback leaves a buffer for the next chunk of the **same capacity**: the same buffer, or another one of at least
  `count` octets to which it points `pBitStrm->buf`. After the call the runtime sets the first `count` octets of that
  buffer to zero, because the encoder does not write the bits that a run of zeros or an alignment padding skips; so the
  callback need not clear it, and the octets just pushed must be delivered or copied before it returns, unless it
  points `buf` to another buffer. (Up to version 4.9.271.0 the callback had to clear the buffer itself.) It must not
  change `count` (in particular it must not set it to 0), `currentByte` or `currentBit` (the runtime sets
  `currentByte` to 0 after the call), and it must not attach the stream again;
- there is no return value: an error of the sink has to be recorded in `param`.

After the encoder returns, the last chunk is not pushed: the application delivers octets `0 .. currentByte - 1`, and
one more octet when `currentBit` is not 0.

The encoding is the same as without streaming, for every chunk size: an alignment (`align-to-next byte` / `word` /
`dword`, also inside the contents of an `--acn-v2` `CONTAINING`) counts from the start of the message (the attach, or
the last `BitStream_StartMessage`), and so does the
zero padding of an `--acn-v2` OCTET STRING `CONTAINING` of a fixed ACN size. (Before version 4.9.232.0 `align-to-next
word` / `dword` counted from the start of the current chunk, so chunk sizes that are not a multiple of 2 / 4 octets
gave another encoding, and a fixed-size `CONTAINING` whose contents crossed a chunk end got extra zero octets.)

Limit of `--acn-v2`: these encoders write some values a second time, after the data that follows them: a determinant
whose value is known only later (a size, a presence flag, a `CHOICE` determinant), and the length of an OCTET / BIT
STRING `CONTAINING` region. A value can be written again only into the chunk that is still in the buffer:

- the rule: no chunk may be pushed between the first bit of such a value and the moment the encoder writes it again:
  when the data it describes has been encoded, or, when that data is absent (an absent OPTIONAL component or `CHOICE`
  alternative that would have set it), at the end of the SEQUENCE that holds the field. A chunk is pushed as soon as a
  write fills it, so a chunk that the last octet of the described data fills counts; a chunk that ends right before
  the first bit of the value does not;
- the simple sufficient rule: a chunk larger than the largest encoding of the message (the chunk is then never pushed
  during the encode);
- when a chunk was pushed in between, the encoder does not write the value at all: it returns `FALSE` with
  `ERR_BITSTREAM_OVERFLOW` (or an error code of its own), sets `overflow` and freezes the stream, as for a write that
  does not fit ([c-runtime-bound-checks.md](c-runtime-bound-checks.md)). The chunks pushed before do not hold a valid
  encoding (the value was not written again): discard them and the current chunk. Before version 4.9.232.0 such an
  encode returned `TRUE` with a wrong encoding;
- with `ASN1SCC_UNCHECKED_WRITES` the refusal only sets `overflow`: the stream does not freeze and the encoder can
  return `TRUE` with a wrong encoding, so test `overflow` after each encode.

Without `--acn-v2` every value is written once, in order, and there is no such limit.

## Position in the message (`chunkBase`)

In a streaming build `BitStream` has the member `unsigned long chunkBase`, after `alignOrigin`: the number of octets
of the message before `buf[0]`, i.e. the sizes of the chunks pushed or fetched so far (the runtime adds `count` before
each call of a callback). It is 0 after `BitStream_Init` / `BitStream_AttachBuffer` (and the `...2` variants) and in a
zeroed structure; a `BitStream` set up member by member must set it to 0, otherwise alignments are shifted without
any error. The runtime uses it in three ways (only its value modulo 4, equality and the difference between two
positions of one encode are used, so the count may wrap around; reading from the look-ahead copy of a termination
pattern check keeps `chunkBase + currentByte` the position in the message): the alignment counts from the start of the
message,
an `--acn-v2` saved position (`AcnBitStreamPos`, which has the same member in a streaming build) remembers the chunk it
was taken in, and `Acn_BitStream_SetPos` refuses a position of
another chunk: it does not move, and sets `overflow` (also on a stream being decoded, where nothing reads it). The
member changes the layout of `BitStream`, `AcnBitStreamPos` and `AcnInsertedFieldRef` in streaming builds only (see
[c-runtime-bound-checks.md](c-runtime-bound-checks.md), "`BitStream` layout").

## Several messages on one stream

An alignment counts from where the stream was attached (or initialized), i.e. from the start of the first message.
When further messages, each encoded on its own, are encoded into or decoded from the same stream without attaching it
again, call

```c
BitStream_StartMessage(&bs);
```

at the first bit of each further message, before its encode or decode: it makes the current position the point the
alignment counts from (it sets `alignOrigin`; the position, the callbacks, `chunkBase` and the `--acn-v2` saved
positions are not touched). Without the call, a word / dword alignment of a later message counts from the attach, which
differs when the messages before it do not end at a multiple of 4 octets: the decoder can then return `TRUE` with
wrong values, and the encoder writes other padding. The same holds in a build without streaming (two messages in one
buffer). `BitStream_StartMessage` exists in every build (version 4.9.232.0 and later). Before that version the
streaming alignment counted from the start of each chunk, so a decoder that got exactly one message per chunk did not
need the call; it does now.

## Error codes of the runtime

The error codes of generated functions are positive. Negative values are reserved for the runtime, and the codes added
for the bound checks and for streaming are negative (the older runtime codes 101–104 and 200–203 are in `asn1crt.h`):

| code | name | meaning |
|---|---|---|
| -1 | `ERR_BITSTREAM_OVERFLOW` | an encoder's write did not fit in the buffer ([c-runtime-bound-checks.md](c-runtime-bound-checks.md)) |
| -2 | `ERR_ACN_DEDUCED_SIZE_FETCH` | a `size deduced` field decoded with a fetch callback (above) |

`ERR_ACN_DEDUCED_SIZE_FETCH` is defined in `asn1crt_encoding.h` of a streaming build when the generated code has a
`size deduced` field.
