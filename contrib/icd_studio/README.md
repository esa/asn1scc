# ASN.1 / ACN ICD Studio

Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).

A standalone, modern **PySide6** editor for designing packet definitions as visual
blocks and exporting matching ASN.1 and ACN modules. Its canvas follows the compact
representation used by `contrib/icd-generator.py`: scalar leaves, nested packet
groups, repeated-element footers, CHOICE alternatives, and ACN-only wire fields.

![ASN.1 / ACN ICD Studio workspace](docs/workspace.png)

## Run

From the repository root, with Python 3.10 or newer:

```bash
python3 -m pip install -r contrib/icd_studio/requirements.txt
python3 contrib/icd_studio/main.py
```

The module entry point works too:

```bash
python3 -m contrib.icd_studio
```

The application opens on a **blank start screen** with three choices and nothing
else loaded:

- **Open ICD** — pick an editable project (`.json`) or ASN.1/ACN models
  (`.asn`, `.asn1`, `.acn`); the extension chooses the loader.
- **New ICD** — start an empty project with one PDU packet type.
- **Demo ICD** — load the `TelemetryPacket` demonstration model.

PySide6 6.6 or newer is required. `openpyxl` is required only for **Export… → ICD
Excel…**. The model, validator, and ASN.1/ACN exporters use only the Python
standard library. No server, network service, JavaScript runtime, or external icon
pack is used.

To try the included single-module example, choose **File → Open Project…** and
select [`examples/telemetry.json`](examples/telemetry.json). Its generated models
are included as [`Telemetry.asn1`](examples/Telemetry.asn1) and
[`Telemetry.acn`](examples/Telemetry.acn). A two-module example is available as
[`examples/multi-module.json`](examples/multi-module.json), with generated files in
[`examples/multi-module/`](examples/multi-module/).

## Save versus export

These actions intentionally have different meanings:

| Action | Output |
| --- | --- |
| **Save Project… / Save Project As…** | Editable versioned JSON: modules, types, field order, ACN settings, and active module |
| **File → Import ASN.1 / ACN Files… (Ctrl+I)** | Validate and import supported source files into an **unsaved** editable project; select related files together |
| **Open Project…** | Open an existing editable JSON project (not an ASN.1/ACN source file) |
| **Export… → ASN.1… / ACN…** | Generated source for the **current module**, using its configured filename |
| **Export… → ASN.1 + ACN…** | Every module's generated `.asn1` and `.acn` file in a selected directory |
| **Export… → ICD HTML…** | Compiler-derived HTML rendered by the original `contrib/icd-generator.py` |
| **Export… → ICD Excel…** | Compiler-derived XLSX workbook rendered by the original ICD Generator |
| **Validate Modules (F5)** | Validates all generated ASN.1/ACN files together in one local `asn1scc` invocation |
| **Tools → Message Editor…** | Edit a value and encode/decode it as uPER, ACN or XER with asn1scc's Python backend |
| **Tools → Edit Raw ASN.1 / ACN Module…** | Edit full compiler-supported module source and reimport it through the XML/JSON pipeline |

The export actions have distinct icons and explanatory tooltips. Generated-output
actions are grouped under **Export…** so they are not confused with saving the
editable project.

## Workspace tabs

The centre of the window is one tab per working surface, so panels no longer
stack and squeeze each other:

| Tab | Contents |
| --- | --- |
| **Packet** | The compact, editable packet canvas |
| **Tree** | The horizontal packet overview (zoom with −/+ , Ctrl+wheel, Ctrl+0) |
| **ASN.1 / ACN** | Two source editors side by side, each with **independent scrollbars** |
| **Constants** | Add / edit / delete value assignments; edit the selected value inline |
| **Layout** | Estimated field offsets and min/max bit counts (was a dock tab) |

A second, narrow column between the sidebar and the tabs holds the
**building blocks** (Integer, Real, … Sequence, Choice, wire fields), one per
line, ready to click or drag into a container. The bottom dock is now a thin
**Diagnostics** panel only — it has no tab bar and starts around 100 px tall,
and you can drag it taller when reading errors.

The **Packet** tab follows the colours of the ICD Generator's compact
representation: a neutral page, white cards with a thin grey border, a flat
header band per group, and one accent colour per kind — blue for SEQUENCE,
gold for SEQUENCE OF, red for CHOICE (including the CHOICE alternatives) —
instead of a rainbow of tints. The selected field gets a blue outline. Both
themes use the same scheme with adjusted surfaces.

### ASN.1 / ACN tab

The editors are ported from OpenGEODE (`opengeode/asn1_editor.py`, ESA,
(©) 2026 Maxime Perrotin & ESA): syntax highlighting, line numbers, completion,
error gutter, LSP diagnostics and a full **Vim mode** per pane.

- Each pane has a **Vim** toggle with NORMAL / INSERT / VISUAL / VISUAL BLOCK
  states, counts, operators (`d`, `c`, `y`, `p`, `.`), motions, visual-block
  edits and `:%s/old/new/g` substitutions.
- The Vim command line accepts `:w` / `:apply` (apply this pane), `:validate`,
  `:reload`, `:<line>` and `/pattern` search.
- The tab shows the **active module**. Text you type is *pending*: it is never
  overwritten by refreshes and is marked "edited · not applied".
- **Apply…** (or **Ctrl+Enter**) sends the pane text through `asn1scc` together
  with the project's other modules. Only compiler-accepted text is adopted; it
  re-imports through the same XML/JSON pipeline as **File → Import**, and the
  applied text is kept byte-for-byte (comments before the module included).
  Rejected text is reported in the gutter and Diagnostics, and nothing changes.
- **Validate** (or **F7**) compiles the edited text without applying it.
- **Reload from model** discards pending text and regenerates from the visual
  model. A visual edit made elsewhere also switches the tab back to generated
  text, so the panes never show stale source.
- **LSP**: when the asn1scc language server is found (path next to the
  `asn1scc` compiler, `ASN1SCC_LSP`, or the repository's
  `lsp/Server/.../linux-x64/Server`), it starts while this tab is visible and
  publishes diagnostics into the gutter. Without it the tab still validates
  through the compiler.

## Design a packet

1. Use **File → Import ASN.1 / ACN Files…** to import source, or **Open Project…**
   for JSON. Select all related ASN.1/ACN files together for cross-module imports.
   Imported source opens as an unsaved project so Ctrl+S cannot overwrite the
   original files. Unsupported constructs are reported in the import report and
   Diagnostics rather than silently discarded.
2. Use the module selector in the left sidebar to switch ASN.1/ACN module pairs.
   The **+**, delete, and settings buttons add/remove modules or edit their output
   filenames and IMPORTS/EXPORTS. Select or create a named type in the current
   module. Types can be renamed, duplicated, deleted, marked as PDUs, and referenced
   locally or from another module. ACN parameters are edited on a type's root block.
   The ordinary **+** type button creates a helper type; the **star** button creates
   a PDU for ICD root export. PDUs are marked with ◆ in the type list.
3. Click a palette block to append it to the selected container, or drag it to a
   precise insertion point. Select a leaf and click a palette item to append to
   its parent container.
4. Drag existing blocks to rearrange the layout graphically:
   - Drop on the **left/top edge** of a block to insert **before** it.
   - Drop on the **right/bottom edge** to insert **after** it.
   - Drop on a container's **center or middle header** to insert **inside** that
     subsequence. The cyan marker and toolbar hint show the active destination.
   - Drop before/after a container to place a nested field back in its parent.

   The same positions work for palette blocks. Use the canvas toolbar or a
   block's context menu for move up/down, indent/outdent, duplicate, or delete.
   A SEQUENCE OF has exactly one element; dropping onto it when occupied is
   rejected. Containers cannot be dropped into themselves or their descendants.
   Dragging does not resize the main window, output dock, or canvas viewport.
5. Select a block and use the right inspector:
   - **General**: name, kind, comment, unit, OPTIONAL, ACN-only status, and
     reference target.
   - **ASN.1**: numeric ranges, string alphabets, SIZE limits, enumerants, and
     per-enumerant ACN wire-value overrides.
   - **ACN**: encoding, size, endianness, length mode, external determinant,
     termination/fixed patterns, alignment, presence conditions, and CHOICE
     determinant/alternative conditions.
   - **Advanced**: reference and repeated-element arguments, mapping and
     SEQUENCE hooks, save-position, type parameters, and custom JSON metadata.
6. Watch the bottom **Diagnostics** panel and the workspace **Layout** tab.
   Click a diagnostic to select its field, including a field in another module.
   Final exports are refused while ERROR diagnostics remain; previews remain
   available to help diagnose the problem.

Reference cards explicitly show their target kind, such as **SEQUENCE REF** or
**CHOICE REF**. Double-click a reference to a named SEQUENCE or CHOICE to edit
that type in place; the **Back** button at the left of the canvas header returns
to the exact referring field, including after nested navigation and ordinary
edits.

Below the compact canvas, the **PACKET TREE** is a horizontal, XMLSpy-like
overview of every type and its nested structure. Each kind has its own symbol and
colour: ▤ SEQUENCE, ≡ SEQUENCE OF, ◆ CHOICE, ↗ reference, ① ENUMERATED, ▦ OCTET
STRING, ▥ BIT STRING, ∅ NULL and ⚑ raw assignment. References expand to their
target (recursion is marked once), links show the PARENT→child direction, and the
tree has a type filter and an all-types/current-module scope. Clicking a box
selects that field in the canvas; double-clicking a composite reference opens it,
exactly like double-clicking the canvas card. Selection only re-colours the tree,
so it never rebuilds the view under the mouse.

The tree keeps a standalone zoom independent of the compact canvas. It starts at
100 % and can be zoomed without ever changing the window size:

| Control | Action |
| --- | --- |
| **−** / **+** buttons in the tree header | Zoom out / in by 10 % (30–300 %) |
| **Ctrl+wheel** over the tree | Zoom in/out around the cursor |
| **Ctrl++** / **Ctrl+=** / **Ctrl+−** | Zoom in / out, works from any pane |
| **Ctrl+0** or the percentage button that appears when zoomed | Back to 100 % |
| Mouse drag | Pan (`ScrollHandDrag`); both scrollbars work when the graph is wider than the view |

Ctrl+wheel keeps the graph point under the cursor fixed. Zoom is presentation
state only; it is not saved in the project.

The tree follows the application theme: in the light theme its background is
light grey-blue, boxes are white, group boxes are pale blue, labels use a dark
foreground, and the kind accents switch to their darker, high-contrast variants
so symbols stay legible. Toggle the theme from the toolbar or Tools menu. CHOICE alternatives have separate dashed
cards marked **ALT**. SEQUENCE OF footers show both the ASN.1 `SIZE` constraint
and, when different, the active ACN length determinant or termination mode.
Nested ASN.1 closing braces align with the field that owns them.

The canvas zoom and collapse controls change presentation only and are session
state, not saved in the JSON project. Field cards, root containers, and CHOICE
alternatives use distinct contrasting surfaces in both dark and light themes.
Dark and light themes are available from the toolbar/Tools menu.

### Constants and the message editor

ASN.1 value assignments are managed in the **Constants** tab (the sidebar no
longer has a constants panel). The tab lists the active module's constants with
a filter and owns three actions:

- **Add…** opens the full constant dialog (name, ASN.1 type, value) and adds it.
- **Edit…** (or double-click a row) opens the same dialog with name, type and
  value; applying keeps the constant's identity and updates cross-module
  value references when it is renamed.
- **Delete** removes the selected constant after confirmation.

Beneath the list, the selected constant is edited in place with the shared
value editor: the structured tree plus a raw tab. **Apply value**
(Ctrl+Enter) writes the edited value back; **Revert** reloads it from the
model. Every action goes through the normal checkpoint/undo path.

The constant dialog used by Add/Edit offers:

- **ASN.1 type** is chosen from primitives and every named type in the project
  (other modules appear as `Module.Type`), with a **Filter types** field that
  narrows the list by name without changing the selected text. Selecting a
  named SEQUENCE/CHOICE seeds an editable skeleton from its parts.
- The structured tab edits scalar nodes and nested SEQUENCE, SEQUENCE OF and
  CHOICE values; the raw tab accepts any compiler-supported ASN.1 value.

**Tools → Message Editor…** reuses that same value editor for the selected type
(or the selected reference's target) and adds an encoded panel. Choose **uPER**,
**ACN** or **XER**, press **Encode →** to get the message as hexadecimal (XER is
XML), or paste hex/XML and press **← Decode** to replace the edited value with
the decoded one. Decoding reports how many bits were consumed and any trailing
bits ignored.

Encoding uses the local compiler's generated Python backend: the editor renders a
self-contained ASN.1/ACN pair for the root type and its transitive references,
runs `asn1scc -python -uPER -ACN -XER` in a temporary directory, and executes the
generated code in a separate interpreter (`codec_runner.py`). Nothing is
downloaded and generated code never enters the editor process. The Python backend
is marked experimental by the compiler: if generated code fails (for example a
generated class the backend omitted), the message editor shows that error
verbatim instead of guessing.

### Keyboard shortcuts

| Shortcut | Action |
| --- | --- |
| Ctrl+N / Ctrl+O / Ctrl+S | New / open / save editable JSON project |
| Ctrl+I | Import ASN.1 and optional ACN source files |
| Ctrl+Shift+S | Save project as |
| Ctrl+Z / Ctrl+Shift+Z | Undo / redo |
| Ctrl+D | Duplicate selected field |
| Delete | Delete selected non-root field |
| F2 | Rename current named type |
| F5 | Validate all generated module files with `asn1scc` |
| Ctrl+Enter | Apply the edited ASN.1/ACN tab source (through the compiler) |
| F7 | Validate the edited source without applying it |
| Ctrl+0 / Ctrl++ / Ctrl+− | Zoom the packet tree |
| Ctrl+Q | Quit (with unsaved-changes prompt) |

Undo/redo uses versioned JSON snapshots, so palette, drag/drop, inspector,
module, and named-type edits all follow the same history path.

## Multiple modules and imports

A version-2 project contains multiple `ModuleDefinition` objects. Each module has
its own named types, ACN parameters, IMPORTS/EXPORTS metadata, and optional output
filenames. Existing version-1 single-module JSON files remain readable; unchanged
single-module projects continue to serialize as version 1.

For a field in module `Packet` that refers to `Common.Channel`:

1. Select the field and choose **Common → Channel** in **Reference target**.
   The editor stores `Common.Channel` and automatically adds the import metadata.
2. ASN.1 export uses the standard unqualified imported name:

   ```asn1
   Packet DEFINITIONS AUTOMATIC TAGS ::= BEGIN
   IMPORTS
       Channel FROM Common;

   Msg ::= SEQUENCE {
       channel Channel
   }

   END
   ```

3. ACN parameter types also generate the ASN.1 import required by this compiler and
retain qualification in ACN, for example:

   ```acn
   Window <SelectorKind.SelectorKind:type> [determinant type]
   ```

Module settings also accept explicit declarations, one per line:

```text
Channel, Mode FROM Common;
Header FROM Packets;
```

`EXPORTS` accepts `ALL;` or a comma-separated list of local type names. Renaming a
module or type updates relevant qualified references, imports, exports, and ACN
parameter types. Validation detects unknown modules/types, cross-module cycles,
restricted exports, imported/local name collisions, duplicate effective output
filenames, invalid `EXPORTS ALL` combinations, and incompatible reference
argument counts. Duplicate import declarations are diagnosed and merged by the
exporter. Duplicate field names within a SEQUENCE or CHOICE are **detected and
reported once per container/name**, with ASN.1/ACN scope and the affected field
count. Both fields are preserved; the editor never silently deletes or renames
them. Click the diagnostic to select and correct the duplicate.

### Supported source import

`source_import.py` calls the **ICD Generator's own compiler pipeline**
(`run_asn1scc` legacy mode, or the same invocation with `--acn-v2`) and consumes
its `-icdRaw` JSON plus `-x` XML. It calls the generator's `make_document` and
`GrammarModel`; it does **not** implement a second ASN.1/ACN parser. Module names,
imports, exports, type structure, ACN properties, parameters, free-standing ACN
inserted fields, and value assignments come from those compiler outputs. XML
source locations are used only to retain original text for lossless editing.

Supported structurally:

- multiple ASN.1/ACN files and multiple modules per project or file;
- INTEGER, REAL, BOOLEAN, ENUMERATED, IA5String, NumericString, OCTET STRING,
  BIT STRING, NULL, SEQUENCE, SEQUENCE OF, CHOICE and named references;
- numeric ranges, SIZE constraints, OPTIONAL/present-when, units and alignment;
- ACN encoding, size/length mode, endianness, patterns, determinants, mapping
  and SEQUENCE hooks, parameters and arguments;
- compiler-inserted INTEGER, BOOLEAN, IA5String/NumericString, NULL fields and
  **named local/imported inserted types** (for example CCSDS
  `failure-notice-code ... ROOT-ROUTING-FAILURE-NOTICE-CODE`);
- ASN.1 IMPORTS/EXPORTS (including imported values) and ACN filename association
  by **declared module name**, not by assuming the filename matches the module;
- ASN.1 value assignments ("constants"), including recursive SEQUENCE, CHOICE and
  SEQUENCE OF values, scalars, BIT/OCTET STRING, OID/RELATIVE-OID, references,
  TIME source values, comments, complete type expressions and source order.

Types without a visual block (SET/SET OF as normalized by the compiler, OBJECT
IDENTIFIER, RELATIVE-OID, TIME, object classes, parameterized constructs and
future XML kinds) remain compiler-backed **RAW** assignments. Unchanged imported
modules export their original text exactly. Structured edits regenerate only the
edited assignment; all other imported assignments remain raw. The raw module
editor validates the whole project through the same XML+JSON pipeline and only
applies a module after `asn1scc` accepts it.

ACN `CONSTANT` declarations are absent from both compiler XML and ICD JSON, so
they are not structured constants; change them in the raw module editor. The
editor does not promise to preserve arbitrary whitespace or to model source
modules which are not part of the imported project. Imported PDU flags start
cleared because ASN.1 has no standard PDU marker; mark them before root export.
If several modules share one source file, duplicate output filenames are reset
to unique module-based defaults with a warning so export cannot overwrite files.

## Direct ICD Generator HTML and Excel export

The editor does **not** maintain a second HTML or Excel renderer. The old custom
HTML exporter has been removed. `icd_export.py` is a thin adapter which:

1. renders every module using the editor's normal ASN.1/ACN exporters;
2. writes temporary module files and runs local `asn1scc` with `-icdRaw` and XML
   output;
3. calls the original generator's `make_document` and `GrammarModel`;
4. calls its own `render_document` for HTML or `render_excel_document` for XLSX.

Consequently, compact diagrams, implicit presence/length fields, offsets, bit
numbers, navigation, filtering, and workbook formatting come from the ICD
Generator and compiler—not from the editor's planning estimator. Both HTML and
Excel can be prepared from the same compiled document when used through the API.
Legacy mode reuses the generator's `run_asn1scc`; ACN v2 uses the equivalent
compiler invocation with `--acn-v2`.

Types marked **PDU** are passed to the generator's real root mode: the adapter
uses `asn1scc -icdPdus` and the original renderer's `root_names`, equivalent to
the CLI's repeated `--root Type` options. This applies to HTML and Excel in both
single- and multi-module projects. Root mode inlines referenced SEQUENCE/SEQUENCE
OF content and retains necessary CHOICE dependency tables, while Excel emits only
root sheets. With no marked PDU, the generator's sequential all-table mode is
used. The generator accepts **bare type names**, not `Module.Type`; a selected PDU
whose name collides with any type in another module is rejected with an explicit
error instead of exporting an ambiguous root.

Requirements and configuration:

- A local `asn1scc` is required; nothing is downloaded.
- HTML uses the generator's standard-library renderer.
- Excel requires `openpyxl`, included in `requirements.txt`.
- `ASN1SCC_ICD_GENERATOR` can override the generator path; by default the adapter
  uses the repository's `contrib/icd-generator.py` directly.

## Block and encoding coverage

### ASN.1 model blocks

- INTEGER and REAL with lower/upper constraints and optional units.
- BOOLEAN, NULL, ENUMERATED with explicit numeric values.
- IA5String and NumericString with SIZE and FROM constraints.
- OCTET STRING and BIT STRING with SIZE constraints.
- Inline SEQUENCE, SEQUENCE OF, and CHOICE, plus OPTIONAL components.
- References to reusable named types in the same or another module, including
  forward references and ACN parameters/arguments.
- ACN-only inserted INTEGER, BOOLEAN, IA5String/NumericString, and NULL fields.
  These appear in ACN and on the canvas but are omitted from ASN.1.

### Typed ACN properties

| Area | Supported editor properties |
| --- | --- |
| INTEGER / ACN INTEGER | uPER default, `pos-int`, `twos-complement`, `ASCII`, `BCD`; fixed size or numeric null termination; big/little endian where valid; mapping function |
| REAL | uPER default, IEEE754-1985 32/64-bit, scaled positive/signed integer encodings |
| ENUMERATED | Index or `encode-values`; encoding/size/endian/mapping; partial per-enumerant ACN wire-value child specs for inline and named enums |
| BOOLEAN / NULL | `true-value`, `false-value`, `pattern`; save-position for inserted NULL |
| Strings | uPER-like default or ASCII; embedded/fixed/external/null-terminated/deduced size; alphabet constraints; terminators |
| OCTET / BIT STRING and SEQUENCE OF | Embedded/fixed/external/null-terminated/deduced size where accepted by `asn1scc`; external determinant and termination pattern |
| Containers/references | `align-to-next byte/word/dword`, `present-when`, CHOICE `determinant`, alternative conditions, reference-site properties |
| Parameters | Typed ACN parameters on named types and arguments at references; arguments passed to SEQUENCE OF elements |
| SEQUENCE hooks | `post-encoding-function` and `post-decoding-validator` as dotted function identifiers |

The inspector enables controls by block kind and the validator checks common
compiler rules: signedness versus encoding, width and range capacity, ASCII/BCD
width multiples, endian restrictions, fixed ASN.1/ACN SIZE agreement, termination
patterns, determinant scope/type where statically resolvable, reference cycles,
parameter counts, OPTIONAL/present-when contexts, and CHOICE determinant versus
alternative-condition combinations.

**ACN v2:** ACN fields passed as arguments to SEQUENCE OF elements require
`--acn-v2` in the compiler. The editor warns about this and provides **Tools →
Use --acn-v2 for validation and ICD export**. This compiler mode is experimental
and has backend-specific restrictions; it is not silently enabled.

## Compiler validation

**Validate Modules** searches, in order:

1. the `ASN1SCC` environment variable (an executable or its directory),
2. `asn1scc` on `PATH`,
3. this repository's `asn1scc/bin/Release/net10.0/linux-x64/asn1scc`,
   with additional release/bin fallbacks.

It exports every module to a temporary directory and invokes the compiler locally
with a timeout, ASN.1 files before ACN files. Nothing is downloaded or installed.
For this checkout, the equivalent manual single-module check is:

```bash
asn1scc/bin/Release/net10.0/linux-x64/asn1scc \
  -c -ACN -fp AUTO -o /tmp/packet-out \
  contrib/icd_studio/examples/Telemetry.asn1 \
  contrib/icd_studio/examples/Telemetry.acn
```

Add `--acn-v2` only for models that need that mode.

## Scope and limitations

This is a visual model editor built on the compiler, **not a complete visual
ASN.1 compiler frontend**. In particular:

- The compiler is authoritative. Source import requires a local `asn1scc`; it
  imports compiler-accepted models and reports compiler errors verbatim.
- Structured packet blocks cover the types listed above. SET/SET OF, OBJECT
  IDENTIFIER, RELATIVE-OID, TIME, object-class constructs, parameterized ASN.1
  information objects and future constructs are retained **raw**, not as typed
  packet blocks. They remain editable through the raw module editor.
- The editor stores one ASN.1/ACN pair per module. Imports across modules are
  modeled; modules that exist only as unresolved source dependencies are not.
- Advanced ACN shapes unsupported by the structured inspector remain imported as
  raw ACN (`raw_acn_properties`/`raw_acn_block`) or are changed in the raw module
  editor. Final `asn1scc` validation is always required, especially for ACN v2.
- Structured constant editing covers the common ASN.1 value forms listed above;
  unusual value notation is preserved as original value text. ACN constants are
  raw-module only.
- Layout offsets and min/max bit counts in the Layout tab are **planning
  estimates**, not an ICD. Use **Export… → ICD HTML…** or **ICD Excel…** for
  authoritative compiler-derived layouts.

## Tests

From the repository root:

```bash
QT_QPA_PLATFORM=offscreen \
PYTHONPATH=contrib/icd_studio:contrib/icd_studio/tests \
python3 -m unittest discover -s contrib/icd_studio/tests -v

PYTHONPATH=contrib/icd_studio python3 \
  contrib/icd_studio/tests/compiler_matrix.py
```

The first command runs model, validation, exporter, persistence, multi-module,
direct ICD HTML/XLSX, and offscreen PySide6 integration tests. Compiler/ICD tests
skip cleanly if local dependencies are unavailable. The second compiles
representative telemetry, scalar, nested-structure, enum-override, and ACN-v2
element-argument models with the real local compiler. Set `ASN1SCC` to use another
local executable. On a headless machine without fontconfig, Qt may print a font
warning; the offscreen tests still run.

---

Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
