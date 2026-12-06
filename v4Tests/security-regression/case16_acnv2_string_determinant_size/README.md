# Case 16 – --acn-v2: IA5String determinant longer than 255 characters

With `--acn-v2`, an ACN field that is passed to an ACN parameter (or that
closure conversion exposes to another type, e.g. `present-when head.s=="..."`
on a field `s` of a referenced header) is held in an `AcnInsertedFieldRef`.
For an IA5String field its value lives in the string member of that record,
which has room for 255 characters and the terminating NUL: C
`char str_value[256]`, Ada `Str_Value : String (1 .. 256)`.

Nothing bounded the size of such a field. For `Tag ::= IA5String (SIZE(300))`,
`T1 [] { b [], t Tag [], cs <t> [], z [] }`:

- C: the generated decoder read the 300 characters of `t` from the stream
  into `str_value` and wrote the terminating NUL at index 300: a write of up to
  45 stream-controlled bytes past the member, into the stack frame of the
  decoder (`*** stack smashing detected ***` in the `-atc` test program). A
  field of 256 characters wrote the NUL one byte past the member.
- Ada: the decoder and `Acn_PatchDet_IA5String_FixSize` index `Str_Value` up
  to the field's size (RTL precondition `nChars <= AcnDet_Str_Max` violated):
  `Constraint_Error` with run-time checks (a compile-time error under
  `-gnatwe`), an out-of-bounds access with checks suppressed (`-gnatp`).
- An IA5String ACN parameter of more than 255 characters (`ChS <TagW:s>`)
  makes the Ada consumer compare `Str_Value (1 .. literal'Length + 1)`, past the
  member as well.

Legacy ACN was not affected: it keeps the field in a local of its own type.

The compiler now rejects, with `--acn-v2`, a deferred IA5String field or an
IA5String ACN parameter whose maximum size exceeds 255 characters, with a
located error (exit code 3).

## Contents

- `t300.asn/.acn` – the reported shape (SIZE 300); rejected.
- `t256.asn/.acn` – first size over the limit; rejected.
- `x300.asn/.acn` – the field is in a referenced header and used by the parent
  (`present-when head.s=="..."`, closure conversion); rejected.
- `p300.asn/.acn` – a 3-character field passed to a 300-character parameter;
  rejected (at the parameter).
- `t255.asn/.acn` – the largest size accepted: C and Ada `-atc` tests pass,
  `--acn-v2` and legacy.
- `t300` in legacy mode – still accepted, C and Ada `-atc` tests pass.
- `reproduce_issue.sh` – runs the rows above; exits non-zero on any failure.
  When a compiler accepts `t300` / `x300` it also builds and runs the C `-atc`
  test program of that output, to show the effect.

```bash
ASN1SCC=/path/to/asn1scc ./reproduce_issue.sh
```

A compiler before the fix accepts the four rejected grammars (8 failures); the
C test program of `t300` and `x300` aborts with `*** stack smashing detected ***`.
