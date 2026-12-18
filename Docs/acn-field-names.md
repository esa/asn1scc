# Names of ACN-inserted fields in the generated code

The generated encoders and decoders keep each ACN-inserted field (and each ACN parameter) in a variable named after its
path from the type assignment: the type assignment's name and the path components joined with `_`, every `-` replaced
by `_` and a SEQUENCE OF element written `elm`. For

```
Top [] {
    hdr [] { len INTEGER [size 8, encoding pos-int], c [] },
    data [size hdr.len]
}
```

the field `hdr.len` is `Top_hdr_len`. Variables derived from that name (`Top_hdr_len_is_initialized`, `Top_hdr_len00`,
...) and, with `--acn-v2`, the reference `hdr_len` and the parameters of reference sites (`Top_<site>_<parameter>`) are
built the same way.

These names must be unique within a type assignment. Since 4.9.235.0 the compiler rejects a grammar in which two ACN
fields, or an ACN field and an ACN parameter, of one type assignment would get the same name, with an error at the later
of the two:

```
g.acn:4:24: error: Name collision of ACN fields: ACN field 'Top.a.b-h.n' and ACN field 'Top.a-b.h.n' get the same name 'Top_a_b_h_n' in the generated code. Rename one of them.
```

Typical causes:

- two paths that differ only in where `-` and `.` fall: `a.b-h.n` and `a-b.h.n`;
- a component `x-elm` next to a SEQUENCE OF `x`: `x-elm.n` and `x.#.n` (the element's field);
- names that differ only in case (`b-H.n` / `b-h.n`): they are compared without regard to case in every target
  language, because Ada does not distinguish them;
- a field named like a variable derived from another field's name (`x` and `x-is-initialized`; `n` with two consumers
  and `n01`);
- with `--acn-v2`, a field and a parameter that the compiler adds to pass another field to a referenced type.

To fix it, rename one of the two ACN-inserted fields (or the ACN parameter) in the ACN file. The name of an
ACN-inserted field appears neither in the encoding nor in the generated data types, so renaming it changes neither the
bytes on the wire nor the API of the generated code.
