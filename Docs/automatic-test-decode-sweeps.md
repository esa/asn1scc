# Decode fault sweeps in the automatic tests

Since version 4.9.33.0 the automatic tests (`-atc`) of the C and Ada backends also check how the uPER and
ACN decoders handle damaged input. Each automatic test encodes a value, decodes it, validates the result
and compares it with the original. When this round trip succeeds, the test now decodes damaged copies of
the same encoding (the truncation at a bit offset and the single-bit flips since 4.9.67.0):

| sweep | what is decoded | expected result | C | Ada |
|---|---|---|---|---|
| truncation | the first `k` bytes of the encoding, for `k = 0, 1, ...`, from a buffer of exactly `k` bytes | the decoder fails with a nonzero error code | yes | no |
| truncation at a bit offset | the value encoded again starting at bit `s` of the buffer, for `s = 1 .. 7`; first the whole encoding, then its first `k` bytes, each decoded from bit `s` | the whole encoding decodes to a value that passes `IsConstraintValid`; a truncated copy fails with a nonzero error code | yes | round trip only |
| corruption | the whole encoding with byte `i` set to `0x00`, then to `0xFF`, then with each of its 8 bits flipped in turn (restored after each decode) | the decoder fails with a nonzero error code, or succeeds with a value that passes `IsConstraintValid`; it must not crash or raise an exception | yes | yes |
| corruption, more patterns and offsets | C only: byte `i` also decremented by `2^b` for `b = 0 .. 7`; the copy encoded from bit 1 corrupted with `0x00`, `0xFF` and the bit flips; the copy encoded from bit 3 with the decrements | as for the corruption | yes | no |
| corruption, two bytes and low bits | Ada only: bytes `i` and `i + 1` both set to `0x00` (when neither is `0x00` already); for an encoding of at most 16 bytes, byte `i` also with its last `k` bits set to 1, `k = 1 .. 7` | as for the corruption | no | yes |
| short buffer (an encode sweep) | the value **encoded** again into a buffer of exactly `k` bytes, for sizes `k` shorter than its encoding taken from both ends as for the truncation, but with a whole encode charged per size (so fewer sizes for a large value), plus three interior sizes `L/4`, `L/2` and `3L/4` (rounded down) of an encoding of `L` bytes | the encoder fails with a nonzero error code and its position stays inside the buffer (see [c-runtime-bound-checks.md](c-runtime-bound-checks.md)) | yes | no |

The sweeps know nothing about the structure of the type. A damaged byte always belongs to some field, so
the decoder of that field fails, however deep it is nested, and the failure travels back through every
enclosing decoder. This exercises the error paths of the generated decoders, which a round trip of valid
values never reaches.

A stream that ends at a byte boundary can only end inside a field that contains the first bit of that byte.
A field that lies inside one byte without starting it (for example a 4-bit integer after a presence bit) is
never cut by the byte truncation; encoded from another bit offset, it is. The bit-offset truncation also
checks that the generated encoders and decoders work when the value does not start at the first bit of the
buffer, as happens when a decoder is called in the middle of a stream. Single-bit flips reach the value
checks (ranges, ENUMERATED codes, CHOICE indexes, lengths) that setting a whole byte to `0x00` or `0xFF` misses.
A decremented byte turns a length field `n` into `n - 1` when the field ends at that bit, which neither
`0x00` / `0xFF` nor a single-bit flip can do for an even `n`; a region (OCTET / BIT STRING CONTAINING with
`--acn-v2`) that is one octet too short then makes the contents end a few bits past the region, inside its
last byte. That happens only when the region starts inside a byte, hence the copies encoded from bit 1 and 3.
In Ada a field that lies across two bytes with a lower bound above 0 (an 8-bit code `1 .. 255` at bits 4 .. 11 of a
header) never reads 0 when one byte changes at a time; setting both bytes to `0x00` reaches its range check. Setting the
last `k` bits of a byte puts a field that starts inside the byte above its maximum without touching the fields before it
in the same byte (`0xFF` raises those too, and the first of them fails first). These two patterns are Ada only: in C the
two-byte pattern reached nothing new on the PUS-C test grammars, and the truncation already reaches the checks that the
low bits reach in Ada.

The corruption also reaches the headers of a fixed-size fragmented encoding. A uPER IA5String,
NumericString, OCTET STRING or BIT STRING with `SIZE(N)`, `N >= 65536`, is encoded in blocks: a header octet before each
block of 64K items, one before a block of 48K, 32K or 16K items, then the length of the rest (one or two octets). In a
large value most of these headers lie far from both ends, beyond the positions the budget allows, so the corruption
sweep (C and Ada, the same patterns as above) also changes each header byte and the byte after it. The positions are
computed by the compiler from `N` and the item size; to keep their number small for any `N`, only the first and the
last 64K header are taken (the others are decoded by the same code), plus the header of the smaller block and the
length of the rest: at most 9 positions, without the first and the last two bytes of the encoding (the sweep
corrupts them at any budget) and without a byte past its end (items of 0 bits, `FROM("A")`). This applies to a test value of such a type itself (also through a type
reference), with uPER, and with ACN when the type has no ACN encoding properties (a fixed-size OCTET / BIT STRING
has no headers in ACN). A fragmented type inside a SEQUENCE, CHOICE or SEQUENCE OF gets no extra positions.

Ada runs the corruption sweep (with the bit flips) and the round trips from a bit offset without
truncation: the value is encoded again into a new stream starting at bit `s = 1 .. 7` (`1 .. 15` / `1 .. 31` for an ACN
type with `align-to-next word` / `dword`, so that every alignment residue is reached), decoded from bit `s`; the
decoder must stop at the bit where the encoder stopped, and the decoded value must pass `IsConstraintValid` and be equal
(`Equal`) to the encoded one. The new stream holds the largest encoding of the type plus 1 (2, 4) bytes, so the
encoder's and decoder's preconditions hold at every offset. Every generated Ada decoder has a precondition that the
stream holds enough bytes for the largest encoding of its type, so a truncated stream is outside the decoder's contract.
PDUs that contain an ACN `size deduced` field are decoded from a view that ends with the last encoded byte (the Ada
round trips from a bit offset too: the view ends with the byte that holds the last bit the encoder wrote); a truncated
copy of such a PDU may also decode successfully (to a valid value with fewer elements), so C accepts that for them.

## Failures

A test that violates one of these rules fails like any other automatic test. The output names the
position:

    Msg_ACN_enc_dec: decoding the first 3 of 5 bytes from bit 0 returned TRUE with error code 0
    Test case 'test_case_ACN_000002' failed. A truncated copy of the encoded value was decoded without an error code.

In C the test returns error code 6 (truncation), 7 (corruption), 8 (the value encoded from a bit offset
other than 0 did not decode to a valid value) or 9 (an encode into a short buffer returned TRUE, returned FALSE without
an error code, or left its position past the end of the buffer); in Ada the test fails in the step
`TC_DECODE_CORRUPTED` (error code 7), after the line printed by the sweep. A failed Ada round trip from a bit offset
prints the offset and the stage first, e.g.

    Msg_ACN_enc_dec: round trip from bit offset 3: decoding failed with error code 1012

and fails in the step of that stage (`TC_ENCODE`, `TC_DECODE`, `TC_VALIDATE_DECODED` or `TC_EQUAL`) with the codec's
error code, or 8 (invalid or different value, exception). A failure means that a decoder accepted input it should have rejected, rejected it
without setting an error code, or crashed, or (round trip from a bit offset) that an encoder or decoder does not work
when the value does not start at the first bit of the buffer. Please report it.

## Cost and the budget

For an encoding of `L` bytes a full sweep needs `8 L` truncated (byte boundary and 7 bit offsets) and up to
`18 L` corrupted decodes at bit 0 (C; Ada `11 L`, at most `17 L` for an encoding of at most 16 bytes), plus `10 L` and `8 L` for the C copies encoded from bit 1 and 3. To keep run times low for large values, each sweep tries at most 128 positions at
the start and 128 at the end of the encoding, and stops after the decoders have read about 1 MB in total
(512 KB per end); the truncations at the 7 bit offsets share one more such budget. The Ada round trips from a bit
offset are not limited by the budget: they add 7 (15, 31) encodes and decodes of the whole value per test. At least two positions
are always tried at each end. Encodings of up to 256 bytes are swept completely.
The short-buffer sweep (C) takes the positions of the truncation, but counts a whole encode of the value for each
(a refused write does not stop the encoder, so each short encode costs about as much as a full one): at least two
sizes at each end, about the budget in encoded bytes. Three interior sizes, `L/4`, `L/2` and `3L/4` of an encoding of
`L` bytes, come on top of the budget (also of the minimum that `-atcSweepBudget 0` keeps), unless they are already one
of the end positions: they cut a long value inside, for instance inside an element of a long list that is not its last
one, which the end positions never reach. It runs with the bound-checked C runtime only: not when the tests
are compiled with `-DASN1SCC_UNCHECKED_WRITES` or `-DASN1SCC_STREAMING`; `-DASN1SCC_NO_SHORT_BUFFER_SWEEP` turns it
off.
The fragmentation headers (at most 9 positions) come on top of the budget: they are a fixed, small set whatever the
size of the value, and a smaller budget does not remove them.

The budget can be changed with `-atcSweepBudget <bytes>`:

    asn1scc -c -ACN -atc -atcSweepBudget 10485760 -o out sample.asn1 sample.acn

The value `0` keeps the minimum of two positions per end (with a warning; the C short-buffer sweep also keeps its three
interior sizes); the sweeps cannot be switched
off. For C the budget can also be set when the tests are compiled, without regenerating them, with
`-DASN1SCC_SWEEP_BUDGET=<bytes>`.
