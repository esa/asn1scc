# Case 15 – Ada --acn-v2: twos-complement size field passed through an ACN parameter

An OCTET STRING or BIT STRING whose size comes from an ACN parameter
(`Oct <INTEGER: n> [size n]`, `v <len> []`) is decoded, with `--acn-v2`, from
an `AcnInsertedFieldRef` whose `Value` is unsigned: a negative value of a
twos-complement size field is stored there as its two's complement. The same
holds when the size field belongs to another SEQUENCE (a field of the outer
SEQUENCE used inside a referenced one, or a field of a referenced header used
by its parent): `--acn-v2` passes it as a parameter too.

The decoder omitted the upper-bound check `Value <= max` whenever the largest
positive value of the field's encoding fits the SIZE range (e.g. an 8-bit
field and `SIZE (0..127)`), and the lower bound `min <= Value` cannot reject a
two's complement. So for a negative size:

- with run-time checks, `Length := Integer (Value)` raised `Constraint_Error`;
- with checks suppressed (`-gnatp`), the decoder returned success with a
  negative `Length`, and the OCTET STRING read moved the stream position back
  by the negative size (below the start of the buffer for -128 after one
  octet; the next read then indexed the buffer below its first element).

Legacy ACN was not affected (it checks the lower bound of a signed size field),
nor were SEQUENCE OF, IA5String and OCTET / BIT STRING (CONTAINING), whose
decoders always check the upper bound. The C and Rust decoders had the same
missing check; the C run-time library rejects a negative count.

The decoder now keeps `Value <= max` when the size parameter is fed by a
twos-complement field.

## Contents

- `a.asn`, `a.acn` – one type per shape: OCTET / BIT STRING with SIZE min 0
  and min > 0, an 8-bit and a 16-bit size field, a size field of the outer
  SEQUENCE, a size field of a referenced header, two types whose SIZE maximum
  (100) is below the field's largest value, and SEQUENCE OF / IA5String /
  CONTAINING for reference.
- `generated_tests.adb` – decodes streams whose size field is -1 or the most
  negative value of its width, below the SIZE minimum or one above the SIZE
  maximum, and expects failure with a non-zero error code (no exception);
  decodes streams whose size field is the SIZE maximum (and the SIZE minimum
  where it is not 0) and round-trips the initial value of each type, and
  expects success (so an off-by-one of the bound check fails the case).
- `reproduce_issue.sh` – generates Ada code (legacy, `-slim`, `--acn-v2`,
  `--acn-v2 -slim`), builds the tests with run-time checks and with `-gnatp`,
  and runs them; exits non-zero on any failure.

```bash
ASN1SCC=/path/to/asn1scc ./reproduce_issue.sh
```

A compiler before the fix fails the `--acn-v2` legs: `Constraint_Error` with
run-time checks, `Success=TRUE` decodes with `-gnatp`.
