# Editor core API

Python 3.10+. The model/validator/ASN.1/ACN exporters use only the standard
library and have no PySide6 dependency. Modules can be imported as
`contrib.icd_studio.model` (namespace package) or by putting
`contrib/icd_studio` on `sys.path` and importing `model` directly. ICD Excel
output additionally requires `openpyxl`; compiler validation/ICD preparation
requires a local `asn1scc`.

**Validation is not compilation.** `validate_project` catches common editor
mistakes but does not prove ASN.1/ACN semantic equivalence. Always run the final
`.asn1`/`.acn` pair through asn1scc. Layout values are canvas planning estimates,
not an ICD and not exact compiler buffer/fragmentation calculations.

## Model (`model.py`)

- `Project(module_name="MyModule", types=[])`
  - Legacy constructor remains valid. `Project(modules=[module1, module2],
    active_module_id=...)` creates a multi-module project.
  - `modules`: mutable list of `ModuleDefinition`; `current_module` and
    `set_current_module(id_or_name)` select the active module.
  - `module_name` and `types`: compatibility aliases for the active module;
    `type_definitions` aliases `types`.
  - `all_types()`, `find_module(name_or_id)`, `find_type(name)`,
    `find_type("Module.Type")`, `resolve_reference(name, from_module)`,
    `qualified_type_name(type_def)`, `type_map()`, `module_for_type(id_or_type)`,
    `module_for_field(id_or_field)`, `find_field(id)`, `walk_fields()`.
  - `sync_imports(module)` adds missing imports for external ordinary references
    and ACN parameter types. `with_qualified_references()` returns the deep-copy
    view used for module-safe validation/layout.
  - `to_dict()`, `from_dict(data)`, `to_json()`, `from_json(text)`, `load(path)`,
    `save(path)`, `clone(new_ids=False)` (`copy` is an alias).
- `ModuleDefinition(id=..., name="MyModule", types=[], imports=[], exports=["ALL"],
  asn1_filename="", acn_filename="")`
  - One ASN.1 module and matching ACN module/output pair.
  - `imports` is `[{"module": "Common", "types": ["Channel"]}]`.
  - `exports` is `["ALL"]`, a list of local type names, or empty. Empty and
    `["ALL"]` permit all exports; a restricted list is enforced during validation.
  - `output_filenames()` applies `<module>.asn1`/`<module>.acn` defaults.
  - `ensure_import(module, type)`, `allows_export(type)`,
    `iter_type_references()`, `find_type(name)`, and JSON/clone helpers are public.
  - Local `REFERENCE.reference_name` values use `Type`; external values use
    `Module.Type`. ASN.1 export converts external values to `Type` plus
    `IMPORTS Type FROM Module;`. ACN parameter types remain qualified.
- `TypeDefinition(id=..., name="", root=Field(...), pdu=False, comment="", parameters=[])`
  - `root` is the root **Field**, not a boolean. `pdu` marks a PDU.
  - Convenience aliases: `kind`, `root_field`, `is_root`/`is_pdu`, and
    `acn_parameters` for `parameters`.
  - ACN parameters are `[{"type_name": "INTEGER", "name": "length"}]`.
  - Same serialization/clone methods as `Project` (except file load/save).
- `Field(id=..., name="", kind="INTEGER", comment="", unit="", optional=False,
  acn_only=False, reference_name="", declared_type="", arguments=[], children=[],
  properties={}, element_arguments=[])`
  - `id` is an opaque stable string. Normal clones retain IDs; `new_ids=True`
    regenerates IDs for paste/duplicate operations.
  - `children` contains inline components/alternatives. A `SEQUENCE_OF` has
    exactly one element child; its name may be empty.
  - `REFERENCE.reference_name` names a type and `arguments` contains ACN argument
    expressions. On a SEQUENCE OF, `element_arguments` passes arguments to its
    anonymous element (ACN v2 for ACN-field determinants); alternatively use
    `arguments` on the element REFERENCE. `declared_type` is used by inserted
    ACN fields.
  - `walk()`, `to_dict()`/`from_dict()`, `to_json()`/`from_json()`, and
    `clone(new_ids=False)` are available.
- `create_field(kind, name="", **kwargs)` applies fresh defaults. Keyword args are
  `Field` attributes; `properties={...}` overrides defaults.
- `demo_project()` returns the compiling `TelemetryPacket` example.
- `ModelError` reports malformed JSON/model structure. Semantic problems are
  returned as `Issue` objects instead.

### Kinds

`INTEGER`, `REAL`, `BOOLEAN`, `ENUMERATED`, `IA5String`, `NumericString`,
`OCTET_STRING`, `BIT_STRING`, `NULL`, `SEQUENCE`, `SEQUENCE_OF`, `CHOICE`,
`REFERENCE`, `ACN_INTEGER`, `ACN_BOOLEAN`, `ACN_STRING`, `ACN_NULL`.

The last four are ACN-only inserted fields. Their default declared types are
respectively `INTEGER`, `BOOLEAN`, `IA5String`, and `NULL`; `ACN_STRING` may also
use `NumericString`. They never appear in ASN.1 and are only valid below
`SEQUENCE`/`CHOICE` containers.

### JSON format

Version 1 remains explicit and is still emitted for an unchanged default
single-module project:

```json
{
  "version": 1,
  "module_name": "Telemetry",
  "types": [
    {
      "id": "type_...",
      "name": "Packet",
      "pdu": true,
      "comment": "",
      "parameters": [],
      "root": {
        "id": "field_...",
        "name": "Packet",
        "kind": "SEQUENCE",
        "comment": "",
        "unit": "",
        "optional": false,
        "acn_only": false,
        "reference_name": "",
        "declared_type": "",
        "arguments": [],
        "element_arguments": [],
        "properties": {},
        "children": []
      }
    }
  ]
}
```

Version 2 is emitted for multi-module projects or customized module
imports/exports/output filenames:

```json
{
  "version": 2,
  "active_module_id": "module_...",
  "modules": [
    {
      "id": "module_...",
      "name": "Common",
      "types": [],
      "imports": [],
      "exports": ["Channel"],
      "asn1_filename": "Common.asn1",
      "acn_filename": "Common.acn"
    },
    {
      "id": "module_...",
      "name": "Packet",
      "types": [],
      "imports": [{"module": "Common", "types": ["Channel"]}],
      "exports": ["ALL"],
      "asn1_filename": "",
      "acn_filename": ""
    }
  ]
}
```

Deserialization accepts versions 1 and 2 and rejects unsupported versions,
unknown structural keys, duplicate IDs/module names where validated, and wrong
container/scalar JSON types. `properties` intentionally permits extension keys
for UI plugins; those keys are preserved but not interpreted by the exporter.

### Properties and units

Typed helpers include `get`/`set`, `get_encoding`/`set_encoding`,
`get_size`/`set_size`, `get_length_mode`, `get_alignment`, `get_min`/`get_max`,
`set_min`/`set_max`, and `get_enum_values`/`set_enum_values`. Enum getters return
copies. Generic `get()` exposes the underlying dictionary for UI binding.

Important keys and defaults:

- Numeric: `min`, `max` (strings; numeric literals are checked, named constants
  are preserved but not guessed), `encoding` (`""`, `pos-int`,
  `twos-complement`, `ASCII`, `BCD`, `IEEE754-1985-32`, `IEEE754-1985-64`),
  `size`/`fixed_size`, `endianness` (`big`), `mapping_function`.
  Numeric `size` is **bits**. ASCII/BCD fixed numeric sizes must be divisible by
  8/4. Binary widths above 64 are rejected by this editor.
- Enum: `enum_values=[{"name": "idle", "value": 0}]`, `encode_values=False`,
  and `enum_acn_values={"idle": 7}` for optional per-enumerant ACN child specs.
  Default encoding uses enumerant indexes; `encode_values` uses numeric values
  and is required when `enum_acn_values` is present. Unlisted enumerants retain
  their ASN.1 values.
- Strings: `min_length`, `max_length`, `alphabet` (plain text), plus the common
  length keys below. String ACN `size` is **characters**, not bits.
- OCTET STRING/BIT STRING/SEQUENCE OF: `min_count`, `max_count`. Their ACN size
  is respectively **octets**, **bits**, or **elements**.
- Sizeable fields: `length_mode` = `embedded` (default), `fixed`, `external`,
  `null_terminated`, `deduced`; `external_field`; `termination_pattern`.
  External mode exports `size FIELD`; null mode exports `size null-terminated`.
  OCTET/BIT STRING and SEQUENCE OF require an explicit pattern; strings and
  numeric fields default to `'00'H`. `fixed` must exactly match fixed ASN.1 SIZE.
- Containers/common: `align` = `none`/`byte`/`word`/`dword`, `present_when`,
  `determinant`, and CHOICE alternative `condition` (an alias for
  `present_when`). `present_when` is only for OPTIONAL SEQUENCE components and
  CHOICE alternatives. A CHOICE cannot combine `determinant` with alternative
  `present_when` conditions.
- NULL/BOOLEAN: `pattern`, `true_value`, `false_value`; literals look like
  `'A5'H` or `'0101'B`. String/numeric terminators must be whole bytes, at most
  10 bytes.
- Hooks: `post_encoding`, `pre_decoding`, `save_position`, and
  `advanced_properties`. Hooks must be dotted identifiers and export as
  `post-encoding-function` and `post-decoding-validator`; hooks apply only to
  SEQUENCE and `save_position` only to ACN-inserted NULL. Advanced free-form text
  is single-line metadata only: it is **not exported** and produces a warning;
  use typed properties for actual encoding.

## Validation (`validation.py`)

```python
issues = validate_project(project)
for issue in issues:
    print(issue.severity.value, issue.path, issue.message, issue.field_id)
```

`Issue` is a frozen dataclass with `severity`, `path`, `message`, and optional
`field_id`; `to_dict()` is provided. `Severity`/`IssueSeverity` is a string enum
with `ERROR`, `WARNING`, and `INFO` (also exported as constants). Checks include
identifiers and uniqueness, references/cycles, sibling names, ACN-only placement,
container child counts, enum entries, ranges and fixed-width capacity, OPTIONAL
and expression contexts, determinant scope/type, ACN argument counts/kinds where
feasible, encoding/endianness restrictions, size-mode consistency, literal syntax
and widths, and fixed ASN.1/ACN SIZE compatibility.

Helper functions `parse_number`, `numeric_bounds`, `pattern_bit_length`,
`ceil_log2`, `size_expression`, and `effective_length_mode` are public for UI
property panels. `ceil_log2(n)` follows asn1scc's
`GetNumberOfBitsForNonNegativeInteger(n)` convention: zero for `n <= 0`, otherwise
`ceil(log2(n + 1))` (`n.bit_length()`). Callers pass a range difference or
`count - 1` as appropriate.

## Export (`exporter.py`)

- `export_asn1(project) -> str` / `export_acn(project) -> str`: active module,
  preserving the original single-module API.
- `export_module_asn1(project, module)` / `export_module_acn(project, module)`:
  one selected module by object, name, or ID, including its IMPORTS/EXPORTS.
- `export_modules(project) -> list[dict]`: every module's `name`, `asn1`, `acn`,
  `asn1_filename`, and `acn_filename`. Unsafe or duplicate effective filenames
  raise `ExportError`.
- `export_all(project, directory) -> list[(Path, Path)]`: validates the complete
  project, then writes every module's ASN.1/ACN pair.
- `export_pair(project, directory) -> (Path, Path)`: original active-module pair
  API. It validates first and renders both strings before opening either file.
  ERROR issues raise `ExportError`; `ExportError.issues` contains all issues.
- Named types are emitted once and forward references are allowed. Constraints,
  OPTIONAL, units (`--{ unit }--`), sanitized single-line comments, recursive
  inline containers, ACN parameters/arguments, repeated-element arguments, and
  enum value child specs are rendered. Anonymous repeated elements use the
  repository's `[] { ... }` / `{ <arg> [] }` forms. Unsafe identifiers,
  line breaks, and malformed literals raise `ExportError`.

Preview functions render what they can for editing; `export_pair` is the semantic
write gate. Final compiler validation remains mandatory.

## Layout (`exporter.py`)

Canonical call:

```python
info = estimate_layout(type_def, project)
rows = flatten_layout(info)       # or flatten_layout(info.root)
```

`LayoutInfo` has `root`, `nodes`, `min_bits`/`max_bits`,
`total_min_bits`/`total_max_bits`, `variable`, `exact`, and `to_dict()`.
`LayoutNode` has `field_id`, `name`, `kind`, `path`, `min_bits`, `max_bits`,
`min_offset`/`max_offset` (aliases `offset_min`/`offset_max`), `variable`,
`notes`, `children`, `depth`, and `parent_id`. `None` means not statically
computable. `flatten_layout` returns shallow depth-first copies without children.

The estimator handles fixed binary/ASCII/BCD/IEEE, BOOLEAN/NULL patterns, enum
index and encode-values widths, default/alphabet string widths, embedded length
determinants, external/deduced lengths, terminators, alignment padding, OPTIONAL
presence, repeated elements, CHOICE indexes/alternatives, and recursive references
with cycle guards.

For compatibility with the concurrent UI adapter, `estimate_layout(project,
type_def)` is accepted as an argument-order alias. `estimate_layout(project)`
returns a dictionary with combined `rows` and `totals`. A single-type
`LayoutInfo` also supports dictionary access to `rows` and `totals`; new core code
should prefer the canonical typed API.

## Direct ICD HTML and Excel (`icd_export.py`)

This adapter deliberately contains no HTML/Excel layout implementation. It loads
`contrib/icd-generator.py` with `importlib`, compiles the generated module files,
and calls the original generator's document/render functions.

```python
from icd_export import prepare_project, render_html, render_excel

prepared = prepare_project(project, acn_v2=False, timeout=90)
html = render_html(prepared)                 # original render_document
render_excel(prepared, "packet.xlsx")       # original render_excel_document
```

Convenience functions `export_html(project, path, **kwargs)` and
`export_excel(project, path, **kwargs)` prepare and write in one call.
`prepare_document(sources, root_names=...)` accepts `ModuleSource(name, asn1,
acn)` objects directly. `sources_from_project(project)` uses `export_modules`.
`IcdExportError` converts compiler/generator/dependency failures into a UI-ready
exception. `ASN1SCC_ICD_GENERATOR` overrides the generator path; `ASN1SCC` uses
the same compiler discovery as `ui.compiler.find_compiler()`.

`pdu_types_from_project(project)` returns `(module, type)` pairs for all flagged
PDUs. `root_names_from_project(project)` returns their **bare** names for the
original generator's `--root` / `-icdPdus` root mode in both single- and
multi-module projects. No marked PDU returns `None` (sequential all-table mode).
A selected PDU name colliding with any type in another module raises
`IcdExportError`, because the generator API does not accept `Module.Type`.
`prepare_project(..., root_names=[...])` can override selection; an explicit empty
list requests all tables. HTML and Excel share the same root-selected document.

## Source import (`source_import.py`)

```python
from source_import import import_sources, SourceImportError

result = import_sources(
    ["Common.asn1", "Packet.asn1", "Common.acn", "Packet.acn"],
    acn_v2=False,
    timeout=90,
)
project = result.project
for issue in result.issues:
    print(issue.severity, issue.path, issue.message)

# Same compiler-backed reimport used by the raw module editor:
from source_import import project_from_compiler_outputs
```

`import_sources` accepts one or more `.asn`/`.asn1` files and optional `.acn`
files. ASN.1-only input works; ACN requires matching ASN.1. Import calls the ICD
Generator's `run_asn1scc` (legacy) or the shared `--acn-v2` wrapper, then feeds the
resulting `-icdRaw` JSON and `-x` XML to the generator's `make_document` and
`GrammarModel`. The editor has no separate ASN.1/ACN semantic parser. XML source
locations retain original assignment text for lossless unedited export; typed
values and ordered constants come from compiler outputs.

`result.icd_document` is the generator document used for ICD rendering and
`result.grammar_model` is its XML grammar model. Values are `ValueAssignment`
objects in `ModuleDefinition.value_assignments`, in source order. Named inserted
types use the compiler's `ACN_COMPONENT.TypeAssignment` metadata. Unsupported
visual types retain RAW assignments; they are editable through
`ui/raw_source_dialog.RawSourceDialog`, which validates and reimports via this same
pipeline.

ACN `CONSTANT` declarations are not present in the XML/JSON compiler outputs and
therefore are not `ValueAssignment` objects; use the raw module editor.

## Message codec (`codec_service.py`)

```python
from codec_service import MessageCodec
codec = MessageCodec(timeout=120)
result = codec.encode(project, module, definition, value_node, "uper")  # "uper"|"acn"|"xer"
if result.ok:
    print(result.hex, result.bits)
    decoded = codec.decode(project, module, definition, result.hex, "uper")
    decoded.value  # ValueNode tree, with fresh ids
```

`MessageCodec` renders the root type and every type it transitively references,
compiles them with the local `asn1scc -python -uPER -ACN -XER`, and runs
`codec_runner.py` in a child interpreter with the generated `asn1pylib` first on
`PYTHONPATH`. Compilation is cached per model revision. Errors from the compiler
or the generated decoder are returned in `CodecResult.error`; invalid hexadecimal
input raises `CodecError`. The generated Python backend is experimental, so a
model the C backend accepts may still fail here; that failure is reported, not
hidden.

## Compiler validation (`ui/compiler.py`)

```python
from ui.compiler import find_compiler, run_validation
result = run_validation(project, timeout=90, acn_v2=False)
```

`run_validation` calls `export_modules`, writes every pair to a temporary
directory, and invokes one compiler process with all ASN.1 files followed by all
ACN files. The result retains legacy `asn1`/`acn` keys for the first module and
adds `modules`, `command`, `returncode`, `output`, `error`, `ok`, and `timeout`.

## Tests

From the repository root:

```sh
QT_QPA_PLATFORM=offscreen \
PYTHONPATH=contrib/icd_studio:contrib/icd_studio/tests \
python3 -m unittest discover -s contrib/icd_studio/tests -v

PYTHONPATH=contrib/icd_studio python3 \
  contrib/icd_studio/tests/compiler_matrix.py
```

The unit/UI suite needs no pytest. UI tests skip cleanly if PySide6 is absent;
the optional compiler matrix requires a local `asn1scc` (set `ASN1SCC` to
override discovery).

## Workspace and source editing (UI layer)

| Module | Role |
| --- | --- |
| `ui/asn1_editor.py` | OpenGEODE ASN.1 editor port: highlighter (theme palettes), line numbers, Vim state machine, completer, `find_lsp_server`, `ASN1LSPClient` |
| `ui/source_view.py` | ASN.1 / ACN tab: two independent editors, pending-edit tracking, Vim bar commands (`:apply`, `:validate`, `:reload`, `:<line>`), LSP lifecycle |
| `ui/constants_dialog.py` `ConstantsEditor` | Constants tab: reuses `ConstantsDialog(embed=True)` for the selected value assignment |
| `app.MainWindow` | Tabs Packet / Tree / ASN.1+ACN / Constants; `_source_text`, `apply_source_edit`, `validate_source_edit`, `apply_constant_edit` |

Source text precedence for a module (highest first): text applied through the
source tab (`Project.applied_source`, cleared by any visual edit), the imported
snapshot (`ModuleDefinition.source_snapshot_asn1/acn` while
`source_snapshot_unchanged`), then the regenerated export. Applying text sets
`ModuleDefinition.mark_structured_edit`, re-imports through
`source_import.import_sources`, and keeps the exact applied bytes.

Commands: `Ctrl+Enter` applies the focused pane, `F7` validates without
applying, and the Line field or Vim `:<line>` jumps to a line in the focused
pane. `:apply`, `:validate` and `:reload` also work from the Vim command line.

---

Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
