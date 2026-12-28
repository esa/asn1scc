# ACN mapping functions

An ACN integer can carry a `mapping-function`: the encoder writes `f_encode(value)`, the decoder reads the wire value
and takes `f_decode(wire)`. Typical uses are the CCSDS packet data length (octets − 1) and lengths that are not on the
wire at all (`size 0`): the decode function supplies them from the context.

```
MyPDU [] {
    len INTEGER [encoding pos-int, size 16, mapping-function my-mappers.data-length],
    data [size len]
}
```

The function name `data-length` becomes `data_length_encode` / `data_length_decode` (and a module name `my-mappers`
becomes `my_mappers`). The user writes both functions; asn1scc only calls them.

A mapping function needs an INTEGER with an `encoding` property. An INTEGER without one is encoded as in uPER, which has no
mapping, and no other type calls the function: asn1scc stops with an error at such a `mapping-function` (4.9.249.0 and
earlier ignored it without a message). The function can be written once at a type assignment, and the encoding at the
fields of the type:

```
Len [mapping-function my-mappers.data-length]
MyPDU [] {
    len Len [encoding pos-int, size 16],
    data [size len]
}
```

Every field of the type then needs an encoding (its own or the type's), and at least one field must have one. `Len` on its
own, when no encoding is written there, is still encoded as in uPER: `Len_ACN_Encode` / `Len_ACN_Decode` do not call the
function, and asn1scc prints no message about it. If an application encodes `Len` values by themselves, write the encoding
at `Len`; the fields can still replace it.

A component that a constraint makes always absent (`S (WITH COMPONENTS {..., x ABSENT})`) is not encoded, so its function is not
called either; asn1scc prints no message.

## The predefined function `milbus`

The C and Ada runtimes contain one mapping function, for the MIL-STD-1553B word count: 32 is written as 0, every other value
as it is.

```
Len [encoding pos-int, size 5, mapping-function milbus]     -- Len ::= INTEGER (1..32)
```

It needs no module, no `-mfm` and no code of the user, and works with unsigned and signed encodings (in C not both in one
specification, as for every function; see below). In C a function of the user cannot have this name: write `milbus2`, for
example. 4.9.250.0 and earlier generated code that compiled only in C and only with a signed encoding.

## C

```c
asn1SccUint data_length_encode(asn1SccUint value);
asn1SccUint data_length_decode(asn1SccUint value);
```

The generated `.c` file declares the functions it calls (`extern`). With a module (`mapping-function my-mappers.f` or
`-mfm my_mappers`) it also does `#include "my_mappers.h"`. The functions take and return the integer type of the runtime
that the field's encoding reads and writes, whatever the type of the field and the options: `asn1SccUint` for the
unsigned encodings (`pos-int`, BCD, ASCII of an unsigned type), `asn1SccSint` for the signed ones (`twos-complement`,
ASCII of a signed type). This is the C type the field has without `-slim`: a type is unsigned when neither it nor the
types it is derived from admit a negative value (`SB ::= INTEGER (-10..10)`, `SY ::= SB (0..5)`: `SY` is signed, it
takes `twos-complement` or ASCII, not `pos-int`, and its functions take `asn1SccSint`). An ACN `INTEGER` field takes
the signedness of its encoding. `-wordSize 4` makes both 32-bit (Ada: the board `-t msp430`).

- With `-slim` the field's own type follows its range (`uint8_t`, `int16_t`, ...). The decoder reads the wire value into
  a temporary of the runtime type, calls `f_decode`, checks the result against the range of the field and fails with
  the field's error code when it is outside; the field gets the value only when it is inside. Before 4.9.245.0 `-slim`
  declared the functions with the field's type (and one function used on fields of different types twice, with
  conflicting types), and a field narrower than its encoding did not build: define them with `asn1SccUint` /
  `asn1SccSint` instead of the generated typedef names.
- One function cannot serve a signed and an unsigned field in C (two declarations with conflicting types); use two
  functions. asn1scc stops with an error at the second use, also when the two fields are in different files (4.9.249.0 and
  earlier generated the two declarations, which the C compiler reports only inside one file).
- Declare the functions in the header of their module (`mapping-function my-mappers.f` → `my_mappers.h`, which the
  generated code includes): a signature that does not match the generated declaration is then a compiler error. The C
  compiler cannot see a mismatch between the generated declaration and a definition in a `.c` file that does not
  include it (for example a function still written with a `-slim` typedef such as `uint8_t`): the program builds and
  links, and the decoder reads bits of the result the function did not set, which mostly shows as valid messages
  rejected by the range check.

## The value `f_encode` returns (C and Ada)

The front end does not compare the range of a mapped field with its encoding (the mapping function may change any
value), so the encoder checks `f_encode(value)` against the values the field's encoding can write, e.g. 0 .. 255 for
`pos-int, size 8`, -128 .. 127 for `twos-complement, size 8`, 0 .. 999 for an unsigned ASCII field of 3 characters,
-99 .. 99 for a signed one (a sign character and 2 digits), 0 .. 99 for `BCD, size 8`. A value outside fails the encode
with the field's ACN encode error code (`ERR_ACN_ENCODE_<Type>_<Field>`, or `ERR_ACN_ENCODE_<Type>` for a type
assignment) and the field is not written: the stream holds what came before it. There is no check where every value of
the runtime type fits (64-bit encodings, 32-bit ones with `-wordSize 4`, in Ada with `-t msp430`), for null-terminated ASCII / BCD (no fixed
number of digits) and for `pos-int, size 0` (the field occupies no bits, whatever the value). In 4.9.245.0 and earlier
such a value was truncated to the field's width (C, and Ada without run-time checks), stopped the program on an
assertion (C ASCII / BCD), or failed the runtime precondition (Ada with run-time checks).

A `size 0` field writes nothing, so `f_encode(value)` is not on the wire (C and Ada; in 4.9.246.0 and earlier Ada built
with assertions (`-gnata`) failed the runtime precondition on a nonzero result): the decoder takes `f_decode(0)`, and a value
round-trips only when `f_decode(0)` gives it back. It needs `encoding pos-int` and an INTEGER type without negative values:
`twos-complement, size 0` is an error.

## Ada

The functions live in a package, which the code needs: name it in the ACN (`mapping-function my-mappers.f`) or give it
with `-mfm <Package>` (`--mapping-functions-module`). Without one, asn1scc stops with an error at the
`mapping-function` (before 4.9.62.0 it generated code that did not compile).

```ada
with adaasn1rtl;

package My_Mappers is
   function data_length_encode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt;
   function data_length_decode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt;
end My_Mappers;
```

- The functions take and return the integer type of the runtime that the field's encoding reads and writes:
  `adaasn1rtl.Asn1UInt` for the unsigned encodings (`pos-int`, BCD, ASCII of an unsigned type), `adaasn1rtl.Asn1Int`
  for the signed ones (`twos-complement`, ASCII of a signed type; signedness as in C above). The wire value need not be a value of the field (`size 0` gives 0, an
  offset mapping may leave the field's range), so the decoder reads it into a temporary of that type.
- After `f_decode` the decoder checks the range of the field (only the bounds narrower than the runtime type) and fails
  with the field's error code when the value is outside; the field gets the value only when it is inside. With `-slim`
  the field's type may be narrower than the runtime type: the value is converted after the check (before 4.9.245.0
  such code did not compile).
- `f_decode` is called with any value the encoding can carry, also from a damaged stream (the automatic tests decode
  corrupted copies): it should not raise an exception for such a value (e.g. no wrap-around check failure).
- The generated packages are `SPARK_Mode`; for `gnatprove` the mapping package must be SPARK as well.

## --acn-v2

With `--acn-v2` a length determinant whose consumer is in another function is reserved first and patched later
(`Acn_PatchDet_*`). The patch writes the mapped value, as the field's own encoder does: `f_encode(length)`, also for the
fallback value written when no consumer was encoded (before 4.9.62.0 the patch wrote the raw length). The patch of a
mapped field checks the mapped value the same way as the field's encoder (see above) and fails with the field's error
code when it does not fit (the stream then holds everything encoded up to the patch, the field's reserved bits being
zero or the value of an earlier patch); the fallback of a field that is not in the stream (its holder is an absent component) checks
nothing, as it writes nothing. Ada: the patch of a field with a signed encoding takes a negative mapped value (in
4.9.245.0 and earlier it raised Constraint_Error).
