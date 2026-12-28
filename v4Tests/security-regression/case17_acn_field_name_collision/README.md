# Case 17 – name collision of ACN fields

The generated code keeps an ACN-inserted field in a variable named after the
field's path from its type assignment, joined with `_` (every `-` becomes `_`).
Two fields whose paths differ only where `-` and `.` fall get one name:
`a.b-h.n` and `a-b.h.n` are both `Top_a_b_h_n`. The C and Ada declarations are
the same text and were merged, so one variable held both fields and the
decoder used the value decoded last for both.

```
Top [] {
    a   [] { b-h [] { n INTEGER [size 8,  encoding pos-int], c [] } },
    a-b [] { h   [] { n INTEGER [size 16, encoding pos-int], c [] } },
    d2 [size a-b.h.n],
    d1 [size a.b-h.n]
}
```

The compiler leaves out the range check of a size field whose encoding cannot
exceed the SIZE maximum of the component it sizes (8 bits for
`d1 OCTET STRING (SIZE(0..255))`). With the shared variable, `d1`'s length was
the value of the 16-bit field:

- C: decoding the encoder's output of the valid value `d1` = 3 octets, `d2` =
  300 octets copied 300 octets into `d1.arr[255]`
  (`pVal->d1.nCount = (int)Top_a_b_h_n;` without a check): a heap-buffer-overflow
  write under AddressSanitizer, in the default ACN mode, `-slim`, `--acn-v2` and
  `--acn-v2 -slim`.
- Ada: `Constraint_Error` at `val.d1.Length := Integer(Top_a_b_h_n);` with
  run-time checks; with checks suppressed (`-gnatp`) `Length` = 300 was kept
  and the copy wrote past `Data` (the guard area after the record changed).

The compiler now rejects a grammar in which two ACN fields (or an ACN field
and an ACN parameter) of one type assignment would get the same name in the
generated code, compared without regard to case, with a located error (exit
code 3) that names both fields.

## Contents

- `oct.asn/.acn` – the shape above (OCTET STRING); rejected.
- `bits.asn/.acn` – the same with a `BIT STRING (SIZE(0..255))`; rejected.
- `typed.asn/.acn` – the 8-bit field has the ASN.1 type `INTEGER (0..255)`
  (its check was left out for that reason); rejected.
- `arg.asn/.acn` – the sizes passed as ACN arguments to referenced types
  (`r1 <a.b-h.n> []` with `Small <INTEGER:len> [size len]`); rejected.
- `opt.asn/.acn` – the component holding the 8-bit field is OPTIONAL and the
  component it sizes present when it is absent: the check that rejects such a
  message was not generated for fields whose names collide; rejected.
- `twin.asn/.acn` – the same as `oct` with the second field named `k`: accepted
  in every mode, C and Ada `-atc` tests pass, harnesses decode the right value.
- `short.asn/.acn` – two fields with the same simple name in different components (`a.n`, `b.n`): accepted by every
  backend (C, Ada, Python, Rust, Scala), C / Ada `-atc` tests pass.
- `tmlen.asn/.acn` – fields `len` and `tm-len` of `Tm` passed to referenced types: accepted, C / Ada `-atc` tests pass
  in every mode (with `--acn-v2` the reference local of `tm-len` is `tm_len`, which never meets the variable `Tm_len`).
- `test.c` – C harness (encode a valid value, decode it, compare; built with
  `-fsanitize=address`, value on the heap); `test_oct.adb` / `test_twin.adb` –
  Ada harnesses (record followed by a guard area; run-time checks and `-gnatp`).
- `reproduce_issue.sh` – runs the rows above (C and Ada × default, `-slim`,
  `--acn-v2`, `--acn-v2 -slim`); exits non-zero on any failure. When a compiler
  accepts a colliding grammar, it builds and runs the harness of that output
  to show the effect.

```bash
ASN1SCC=/path/to/asn1scc ./reproduce_issue.sh
```

A compiler before the fix accepts the five colliding grammars (40 failures; the other rows pass);
every C harness reports a heap-buffer-overflow (except `typed` with `-slim`, where the two fields get C
types of different widths and the generated code does not compile), the Ada `oct` harness raises
`Constraint_Error` with checks and finds its guard overwritten with `-gnatp`.
