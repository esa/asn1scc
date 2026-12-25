# ACN of an OCTET / BIT STRING (CONTAINING X)

```
Lst ::= SEQUENCE (SIZE (0..5)) OF INTEGER (0..65535)
Pdu ::= SEQUENCE { o OCTET STRING (CONTAINING Lst) }

Pdu [] { n INTEGER [encoding pos-int, size 8], o [size n] }
```

## What belongs to the OCTET / BIT STRING and what to X

- `size`, `termination-pattern` and `align-to-next` describe the OCTET STRING (or the BIT STRING), never `X`, also when `X` is a string itself, e.g.
  an IA5String. A size **field** holds the number of octets of the OCTET STRING: the octets that the encoding of `X` takes, including the padding
  to whole octets (for a BIT STRING the number of bits, without padding). A **constant** states that number and must be equal to it: it is a check
  and changes no bytes.
- Every other property and the child specifications describe `X`: `o [endianness little]`, `o [] { a [size 10] }`. They override those of the
  type `X`, as at every other reference.
- `X` is encoded as its own ACN specification says, as anywhere else. The size of the OCTET STRING says nothing about it.

So `{1,2,3}` in the example is `n = 7`, then the count of `Lst` (3 bits), three times 16 bits and the padding. If the count is not wanted, `X` says
so itself with `Lst [size deduced]`: it ends where the OCTET STRING ends, `{1,2,3}` is `n = 6` and three times 16 bits (see `deduced-size-spec.md`;
not for a BIT STRING as `X` and not for elements of less than 8 bits).

A number needs its own size: `Iv [encoding pos-int, size 16]` and `o [size 2]`, or `o [size 16]` for a BIT STRING. `o [size 16, encoding pos-int]`
is an error, because 16 is the size of the BIT STRING.

## Changes after version 4.9.264.0

Up to 4.9.264.0 the size was given to the contents too. A size field was at the same time the number of octets of the OCTET STRING and the number
of elements of a list or string in it, which is right only when every element takes one octet.

- **Error**: contents of which every value worked by this coincidence (an OCTET STRING, an IA5String with `encoding ASCII`, a list of 8-bit numbers;
  in a BIT STRING a BIT STRING or a list of BOOLEAN), with a size field and no size of their own. The author chooses:
  - the encoding of before: `size deduced` in the ACN specification of the type `X`, or of an alias of it (`Str-Deduced ::= Str`) when the type is
    used elsewhere too. Where `size deduced` is not possible (a BIT STRING, elements of less than 8 bits), an OCTET / BIT STRING without
    CONTAINING: plain octets / bits that the application fills;
  - a length in the contents: a SEQUENCE around them (`Wr ::= SEQUENCE { s Str }`), or a size of their own.
- **Warning**: other lists and strings in an OCTET / BIT STRING with a size field. They write their own length, terminator or size parameter now,
  which the size field replaced before. This worked for some values only, or when the contents had an alignment or a terminator. Nothing to do when
  the length is wanted; `size deduced` where it is not.
- **Without `--acn-v2`** (C and Ada), properties and child specifications for the contents were ignored when the OCTET / BIT STRING had no size field
  and they kept its size (`o [endianness little]`), and refused when they changed it. They are applied now, as with `--acn-v2`. The Python, Rust and
  Scala generators still call the encoder of the type `X` when there is no size field.
- A child specification that uses a field outside the contents (`k INTEGER [..], o [] { l [size k] }`) needs a size field on the OCTET STRING:
  `n INTEGER [..], k INTEGER [..], o [size n] { l [size k] }`. For a BIT STRING it also needs `--acn-v2`.
