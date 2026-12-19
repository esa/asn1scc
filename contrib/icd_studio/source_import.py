# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Import ASN.1/ACN through the ICD Generator's compiler-output pipeline.

The ICD Generator runs asn1scc once to produce -icdRaw JSON and -x XML.  This
module reuses that exact entry point and its GrammarModel/make_document objects.
XML supplies ASN.1 structure and constants; ICD JSON supplies compiler-derived
wire tables.  Original text is retained only for lossless editing/export.
"""
from __future__ import annotations

import re
import xml.etree.ElementTree as ET
from dataclasses import dataclass, field as dc_field
from pathlib import Path
from typing import Iterable, Iterator

try:
    from .icd_export import _run_compiler, load_icd_generator
    from .model import Field, ModuleDefinition, Project, RawAssignment, TypeDefinition, create_field
    from .source_text import assignment_spans, mask_source, module_spans, offset_at, raw_value_text
    from .values import ValueAssignment, value_from_xml
except ImportError:
    from icd_export import _run_compiler, load_icd_generator
    from model import Field, ModuleDefinition, Project, RawAssignment, TypeDefinition, create_field
    from source_text import assignment_spans, mask_source, module_spans, offset_at, raw_value_text
    from values import ValueAssignment, value_from_xml


class SourceImportError(RuntimeError):
    """Compiler/input failure suitable for display in the editor."""


@dataclass(frozen=True)
class ImportIssue:
    severity: str
    path: str
    message: str

    def to_dict(self) -> dict[str, str]:
        return {"severity": self.severity, "path": self.path, "message": self.message}


@dataclass
class ImportResult:
    project: Project
    issues: list[ImportIssue] = dc_field(default_factory=list)
    source_paths: list[Path] = dc_field(default_factory=list)
    icd_document: object | None = None
    grammar_model: object | None = None

    @property
    def warnings(self) -> list[ImportIssue]:
        return [issue for issue in self.issues if issue.severity.upper() == "WARNING"]

    @property
    def errors(self) -> list[ImportIssue]:
        return [issue for issue in self.issues if issue.severity.upper() == "ERROR"]


class _UnsupportedType(ValueError):
    pass


_ASN1_SUFFIXES = {".asn", ".asn1"}
_PRIMITIVES = {
    "INTEGER", "REAL", "BOOLEAN", "ENUMERATED", "IA5String", "NumericString",
    "OCTET_STRING", "BIT_STRING", "NULL", "SEQUENCE", "SEQUENCE_OF", "CHOICE",
}
_PATH = re.compile(r"^[a-z][A-Za-z0-9]*(?:-[A-Za-z0-9]+)*(?:\.[a-z][A-Za-z0-9]*(?:-[A-Za-z0-9]+)*)*$")
_PROPERTIES = {
    "encoding": "encoding", "size": "size", "endianness": "endianness",
    "determinant": "determinant", "mapping-function": "mapping_function",
    "post-encoding-function": "post_encoding", "post-decoding-validator": "pre_decoding",
    "align-to-next": "align",
}


def _children(node: ET.Element | None, tag: str) -> Iterator[ET.Element]:
    return iter(()) if node is None else (child for child in node if child.tag == tag)


def _first(node: ET.Element | None, tag: str) -> ET.Element | None:
    return next(_children(node, tag), None) if node is not None else None


def _text(node: ET.Element | None) -> str:
    return (node.text or "").strip() if node is not None else ""


def _bool(value: object) -> bool:
    return str(value).lower() in {"true", "1", "yes"}


def _comment(node: ET.Element | None) -> str:
    return " ".join(_text(node).split()).replace("--", "- -").replace("*/", "* /")


def _reference(element: ET.Element, module: str) -> str:
    target_module = element.attrib.get("Module", module)
    name = element.attrib.get("TypeAssignment", "")
    if not name:
        raise _UnsupportedType("REFERENCE_TYPE without TypeAssignment")
    return name if target_module == module else f"{target_module}.{name}"


def _range(constraint: ET.Element | None) -> tuple[str, str]:
    if constraint is not None and constraint.tag == "SIZE" and len(constraint) == 1 \
            and constraint[0].tag in {"IntegerValue", "ReferenceValue"}:
        value = _text(constraint[0])
        return value, value
    range_node = constraint if constraint is not None and constraint.tag == "Range" else _first(constraint, "Range")
    if range_node is None:
        return "", ""
    def endpoint(name: str) -> str:
        parent = _first(range_node, name)
        return _text(parent[0]) if parent is not None and len(parent) else ""
    return endpoint("Min"), endpoint("Max")


def _constraints(type_node: ET.Element, name: str) -> ET.Element | None:
    container = _first(type_node, "Constraints")
    if container is None:
        return None
    direct = _first(container, name)
    if direct is not None:
        return direct
    return container if name == "Range" else None


def _clear_defaults(field: Field) -> None:
    if field.kind in {"INTEGER", "REAL", "IA5String", "NumericString", "OCTET_STRING", "BIT_STRING", "SEQUENCE_OF"}:
        field.set_min("")
        field.set_max("")


def _apply_constraints(field: Field, type_node: ET.Element) -> None:
    sizeable = field.kind in {"IA5String", "NumericString", "OCTET_STRING", "BIT_STRING", "SEQUENCE_OF"}
    low, high = _range(_constraints(type_node, "SIZE" if sizeable else "Range"))
    if low:
        field.set_min(low)
    if high:
        field.set_max(high)


def _pattern(kind: str, value: str) -> str:
    """Convert normalized XML patterns to the editor's ASN.1 literals."""
    value = value.strip()
    if not value or value.startswith("'"):
        return value
    bracket = re.fullmatch(r"\[([0-9A-Fa-f]+)\]", value)
    if bracket:
        digits = bracket.group(1)
        return f"'{digits.zfill(2)}'H"
    if re.fullmatch(r"[01\s]+", value):
        bits = re.sub(r"\s+", "", value)
        if kind in {"OCTET_STRING", "ACN_STRING"}:
            bits = bits.zfill((len(bits) + 7) // 8 * 8)
            digits = "".join(f"{int(bits[i:i + 8], 2):02X}" for i in range(0, len(bits), 8))
            return f"'{digits}'H"
        return f"'{bits}'B"
    if re.fullmatch(r"[0-9A-Fa-f\s]+", value):
        return f"'{re.sub(r'\\s+', '', value)}'H"
    return value


def _apply_properties(field: Field, node: ET.Element) -> None:
    for xml_name, property_name in _PROPERTIES.items():
        if xml_name in node.attrib:
            field.set(property_name, node.attrib[xml_name])
    for xml_name, property_name in (("pattern", "pattern"), ("termination-pattern", "termination_pattern"),
                                    ("true-value", "true_value"), ("false-value", "false_value")):
        if xml_name in node.attrib:
            field.set(property_name, _pattern(field.kind, node.attrib[xml_name]))
    if "save-position" in node.attrib:
        field.set("save_position", _bool(node.attrib["save-position"]))
    if field.kind in {"IA5String", "NumericString", "ACN_STRING", "OCTET_STRING", "BIT_STRING", "SEQUENCE_OF"}:
        size = field.get_size()
        if size == "null-terminated":
            field.set("length_mode", "null_terminated")
        elif size == "deduced":
            field.set("length_mode", "deduced")
        elif size and _PATH.fullmatch(size):
            field.set("length_mode", "external")
            field.set("external_field", size)
        elif size:
            field.set("length_mode", "fixed")
        if "sizeField" in node.attrib:
            field.set("external_field", node.attrib["sizeField"])
            field.set("length_mode", "external")


def _field(asn1_type: ET.Element, name: str, module: str) -> Field:
    reference = _first(asn1_type, "REFERENCE_TYPE")
    if reference is not None:
        field = create_field("REFERENCE", name, reference_name=_reference(reference, module))
        field.arguments = [_text(arg) for arg in _children(_first(reference, "AcnArguments"), "argument")]
        _apply_properties(field, asn1_type)
        return field
    type_node = next((child for child in asn1_type if child.tag in _PRIMITIVES), None)
    if type_node is None:
        raise _UnsupportedType(f"unsupported XML type(s): {[child.tag for child in asn1_type]}")
    field = create_field(type_node.tag, name)
    _clear_defaults(field)
    _apply_constraints(field, type_node)
    _apply_properties(field, type_node)
    if field.kind == "ENUMERATED":
        values = []
        overrides = {}
        for item in _children(_first(type_node, "Items"), "Item"):
            item_name = item.attrib.get("Name", "")
            values.append({"name": item_name, "value": int(item.attrib.get("Value", "0"), 0)})
            if "acnEncodeValue" in item.attrib:
                overrides[item_name] = int(item.attrib["acnEncodeValue"], 0)
        field.set_enum_values(values)
        if _bool(type_node.attrib.get("encode-values")):
            field.set("encode_values", True)
            field.set("enum_acn_values", overrides)
    elif field.kind in {"SEQUENCE", "CHOICE"}:
        component_tag = "SEQUENCE_COMPONENT" if field.kind == "SEQUENCE" else "CHOICE_ALTERNATIVE"
        children = []
        # XML preserves the compiler's ASN.1/ACN sibling order.
        for component in type_node:
            if component.tag == "ACN_COMPONENT":
                children.append(_inserted(component, module))
                continue
            if component.tag != component_tag:
                continue
            child_name = component.attrib.get("Name", "")
            child_type = _first(component, "Asn1Type")
            if child_type is None:
                raise _UnsupportedType(f"missing Asn1Type for {name}.{child_name}")
            child = _field(child_type, child_name, module)
            child.optional = _bool(component.attrib.get("Optional"))
            child.comment = _comment(_first(component, "AsnComment"))
            present = component.attrib.get("present-when", "")
            if present:
                child.set("present_when", re.sub(r"\s+", "", present))
                if field.kind == "CHOICE":
                    child.set("condition", re.sub(r"\s+", "", present))
            children.append(child)
        field.children = children
    elif field.kind == "SEQUENCE_OF":
        element_type = _first(type_node, "Asn1Type")
        if element_type is None:
            raise _UnsupportedType(f"SEQUENCE OF {name} has no element type")
        field.children = [_field(element_type, "", module)]
        field.element_arguments = [_text(arg) for arg in _children(_first(type_node, "AcnArguments"), "argument")]
    if "unitsOfMeasure" in asn1_type.attrib:
        field.unit = asn1_type.attrib["unitsOfMeasure"]
    return field


def _inserted(component: ET.Element, module: str) -> Field:
    type_kind = component.attrib.get("Type", "")
    type_assignment = component.attrib.get("TypeAssignment", "")
    target_module = component.attrib.get("Module", module)
    # Type is the built-in/reference kind. TypeAssignment is the actual named
    # inserted type (e.g. ROOT-ROUTING-FAILURE-NOTICE-CODE), not "ENUMERATED".
    declared = type_assignment or type_kind
    kind = {"INTEGER": "ACN_INTEGER", "BOOLEAN": "ACN_BOOLEAN", "NULL": "ACN_NULL",
            "IA5String": "ACN_STRING", "NumericString": "ACN_STRING"}.get(type_kind) \
        if not type_assignment else None
    name = component.attrib.get("Name", component.attrib.get("Id", ""))
    if kind is None:
        # Named inserted types stay out of ASN.1 and retain their declared type.
        reference = declared if "." in declared else f"{target_module}.{declared}"
        field = Field(name=name, kind="REFERENCE", acn_only=True,
                      reference_name=reference, declared_type=declared)
    else:
        field = create_field(kind, name, declared_type=declared)
        if kind == "ACN_INTEGER":
            field.set_min("")
            field.set_max("")
            field.set_encoding("")
            field.set_size("")
        elif kind == "ACN_STRING":
            field.set_min("")
            field.set_max("")
            field.set_encoding("")
            field.set_size("")
        elif kind == "ACN_NULL":
            field.set("pattern", "")
    _apply_properties(field, component)
    return field


def _type_name(asn1_type: ET.Element | None, module: str) -> str:
    if asn1_type is None:
        return ""
    reference = _first(asn1_type, "REFERENCE_TYPE")
    if reference is not None:
        return _reference(reference, module)
    node = next((child for child in asn1_type if child.tag in _PRIMITIVES), None)
    if node is None:
        return ""
    return {"OCTET_STRING": "OCTET STRING", "BIT_STRING": "BIT STRING",
            "SEQUENCE_OF": "SEQUENCE OF"}.get(node.tag, node.tag)


def _read_sources(paths: list[Path]) -> tuple[dict[Path, str], dict[str, list]]:
    texts = {path: path.read_text(encoding="utf-8-sig") for path in paths}
    acn_modules: dict[str, list] = {}
    for path, text in texts.items():
        if path.suffix.lower() == ".acn":
            for span in module_spans(text):
                acn_modules.setdefault(span.name, []).append((path, span))
    return texts, acn_modules


def _asn1_spans(texts: dict[Path, str], xml_root: ET.Element) -> dict[str, dict[str, object]]:
    """Return original module text and assignment spans keyed by module/name."""
    result: dict[str, dict[str, object]] = {}
    for asn1_file in xml_root.iter("Asn1File"):
        filename = asn1_file.attrib.get("FileName", "")
        path = next((p for p in texts if str(p) == filename or p.name == Path(filename).name), None)
        if path is None:
            continue
        text = texts[path]
        spans = {span.name: span for span in module_spans(text)}
        modules = _first(asn1_file, "Modules")
        for module in _children(modules, "Module"):
            name = module.attrib.get("Name", "")
            span = spans.get(name)
            if span is None:
                continue
            locations = []
            for tag in ("TypeAssignments", "ValueAssignments"):
                for assignment in _children(_first(module, tag), "TypeAssignment" if tag == "TypeAssignments" else "ValueAssignment"):
                    try:
                        locations.append((assignment.attrib["Name"], int(assignment.attrib["Line"]),
                                          int(assignment.attrib["CharPositionInLine"])))
                    except (KeyError, ValueError):
                        pass
            assignment_list = assignment_spans(text, span, locations)
            result[name] = {
                "path": path, "text": text[span.start:span.end], "module_span": span,
                "assignments": {item.name: item for item in assignment_list},
            }
    return result


def _acn_start(text: str, module_span, name: str, info: ET.Element) -> int | None:
    try:
        location = offset_at(text, int(info.attrib["Line"]), int(info.attrib["CharPositionInLine"]))
    except (KeyError, ValueError):
        return None
    line_start = text.rfind("\n", 0, location) + 1
    prefix = text[line_start:location]
    match = re.search(rf"(?<![A-Za-z0-9-]){re.escape(name)}(?![A-Za-z0-9-])", prefix)
    if match:
        return line_start + match.start()
    # ACN allows arbitrary whitespace; look backwards only for the identifier,
    # never for encoding semantics.
    match = re.search(rf"(?<![A-Za-z0-9-]){re.escape(name)}(?![A-Za-z0-9-])", text[max(module_span.begin_end, location - 500):location])
    return max(module_span.begin_end, location - 500) + match.start() if match else None


def _acn_spans(texts: dict[Path, str], acn_modules: dict[str, list], xml_root: ET.Element) -> dict[str, dict[str, object]]:
    result: dict[str, dict[str, object]] = {}
    for module_name, candidates in acn_modules.items():
        path, span = candidates[0]
        text = texts[path]
        result[module_name] = {"path": path, "text": text[span.start:span.end],
                               "module_span": span, "assignments": {}}
    for assignment in xml_root.iter("TypeAssignment"):
        name = assignment.attrib.get("Name", "")
        info = _first(_first(assignment, "Asn1Type"), "AcnFileInfo")
        if info is None:
            continue
        filename = info.attrib.get("File", "")
        module_name = next((m.attrib.get("Name", "") for m in xml_root.iter("Module")
                            if any(a is assignment for a in m.iter("TypeAssignment"))), "")
        target = result.get(module_name)
        if target is None:
            continue
        text = texts[target["path"]]
        span = target["module_span"]
        start = _acn_start(text, span, name, info)
        if start is not None:
            target["assignments"][name] = start
    # Convert starts to spans ending at the next assignment or module END.
    for target in result.values():
        text = texts[target["path"]]
        span = target["module_span"]
        starts = sorted((start, name) for name, start in target["assignments"].items())
        converted = {}
        for index, (start, name) in enumerate(starts):
            end = starts[index + 1][0] if index + 1 < len(starts) else span.end_start
            converted[name] = type("Span", (), {"start": start, "end": end, "text": text[start:end]})()
        target["assignments"] = converted
    return result


def _relative_span(module_text: str, module_span, span) -> tuple[str, list[int]]:
    start = max(0, span.start - module_span.start)
    end = min(len(module_text), span.end - module_span.start)
    return module_text[start:end], [start, end]


def _exports(module: ET.Element, module_text: str, local_types: list[str], local_values: list[str]) -> tuple[list[str], list[str]]:
    """Read only the original EXPORTS clause; semantics come from XML above."""
    masked = mask_source(module_text)
    match = re.search(r"\bEXPORTS\s+(.*?);", masked, re.DOTALL)
    if not match or match.group(1).strip() == "ALL":
        return ["ALL"], ["ALL"]
    clause = module_text[match.start(1):match.end(1)]
    # Split type and value lists at the top-level comma; named values start lower.
    names = re.findall(r"[A-Za-z][A-Za-z0-9-]*", clause)
    types = [name for name in names if name in local_types]
    values = [name for name in names if name in local_values]
    return types, values


def project_from_compiler_outputs(data: dict, xml_root: ET.Element, generator,
                                  source_paths: Iterable[str | Path] = ()) -> ImportResult:
    """Map the generator's JSON document and XML GrammarModel to editor data."""
    paths = [Path(path).expanduser().resolve() for path in source_paths]
    document = generator.make_document(data, xml_root=xml_root)
    grammar = generator.GrammarModel(xml_root)
    texts, acn_modules = _read_sources(paths)
    # Raw per-file text: the module slice drops comments before the module, so
    # the complete text is kept as an editable, lossless source snapshot.
    whole_texts = {path: re.sub(r"\r\n?", "\n", path.read_text(encoding="utf-8-sig")) for path in paths}
    asn1_info = _asn1_spans(texts, xml_root)
    acn_info = _acn_spans(texts, acn_modules, xml_root)
    issues: list[ImportIssue] = []
    modules: list[ModuleDefinition] = []
    constants_by_module: dict[str, list] = {}
    for constant in grammar.constants:
        constants_by_module.setdefault(constant.module, []).append(constant)

    for xml_module in xml_root.iter("Module"):
        module_name = xml_module.attrib.get("Name", "")
        if not module_name:
            raise SourceImportError("Compiler XML contains a module without a name")
        source = asn1_info.get(module_name, {})
        module_text = str(source.get("text", ""))
        module_span = source.get("module_span")
        source_assignments = source.get("assignments", {})
        acn_source = acn_info.get(module_name, {})
        acn_text = str(acn_source.get("text", ""))
        acn_span = acn_source.get("module_span")
        acn_assignments = acn_source.get("assignments", {})
        definitions: list[TypeDefinition] = []
        values: list[ValueAssignment] = []
        raw_assignments: list[RawAssignment] = []
        order: list[dict[str, str]] = []
        acn_order: list[dict[str, str]] = []
        asn1_spans: dict[str, list[int]] = {}
        acn_spans: dict[str, list[int]] = {}
        source_asn1_assignments: dict[str, str] = {}
        source_acn_assignments: dict[str, str] = {}

        for assignment in _children(_first(xml_module, "TypeAssignments"), "TypeAssignment"):
            type_name = assignment.attrib.get("Name", "")
            asn1_type = _first(assignment, "Asn1Type")
            path = f"{module_name}.{type_name}"
            raw_asn1 = ""
            span = source_assignments.get(type_name)
            if span is not None and module_span is not None:
                raw_asn1, relative = _relative_span(module_text, module_span, span)
                source_asn1_assignments[type_name] = raw_asn1.strip()
            try:
                root = _field(asn1_type, type_name, module_name) if asn1_type is not None else create_field("RAW", type_name)
            except (_UnsupportedType, ValueError) as exc:
                root = create_field("RAW", type_name)
                issues.append(ImportIssue("INFO", path, f"Advanced type retained in raw editor: {exc}"))
            raw_acn = ""
            acn_span_item = acn_assignments.get(type_name)
            if acn_span_item is not None and acn_span is not None:
                raw_acn, _ = _relative_span(acn_text, acn_span, acn_span_item)
            definition = TypeDefinition(
                name=type_name, root=root, pdu=False,
                comment=_comment(_first(assignment, "AsnComment")),
                raw_asn1=raw_asn1.strip(), raw_acn=raw_acn.strip(), raw_override=True,
            )
            # ACN parameters are compiler XML data, not parsed source text.
            for parameter in _children(_first(asn1_type, "AcnParameters"), "AcnParameter"):
                definition.parameters.append({"type_name": parameter.attrib.get("Type", ""),
                                              "name": parameter.attrib.get("Name", "")})
            if span is not None and module_span is not None:
                asn1_spans[definition.id] = relative
            if acn_span_item is not None and acn_span is not None:
                _, relative = _relative_span(acn_text, acn_span, acn_span_item)
                acn_spans[definition.id] = relative
                source_acn_assignments[type_name] = raw_acn.strip()
            definitions.append(definition)
            if raw_acn.strip() or acn_span_item is not None:
                acn_order.append({"kind": "type", "id": definition.id, "prefix": "", "suffix": ""})

        # Every compiler-located ASN.1 assignment not represented as a structured
        # type/value is retained as a raw assignment. This covers SET, OBJECT
        # IDENTIFIER, TIME, object classes, parameterized and future constructs
        # without a second semantic parser.
        claimed = {item.name for item in definitions} | set(constants_by_module.get(module_name, []) and
                                                             (item.name for item in constants_by_module[module_name]))
        for span_name, span in source_assignments.items():
            if span_name in claimed:
                continue
            text, relative = _relative_span(module_text, module_span, span)
            raw = RawAssignment(name=span_name, kind="ASN.1", asn1_text=text.strip())
            raw_assignments.append(raw)
            asn1_spans[raw.id] = relative
            source_asn1_assignments[span_name] = text.strip()
            order.append({"kind": "raw", "id": raw.id, "prefix": "", "suffix": ""})

        constants_by_name = {constant.name: constant for constant in constants_by_module.get(module_name, [])}
        for span_name, span in source_assignments.items():
            constant = constants_by_name.get(span_name)
            if constant is None:
                continue
            raw_assignment = ""
            if span is not None and module_span is not None:
                raw_assignment, relative = _relative_span(module_text, module_span, span)
                source_asn1_assignments[span_name] = raw_assignment.strip()
            _, type_expression, raw_value = raw_value_text(raw_assignment)
            if not raw_value and constant.value_node is not None:
                raw_value = generator.format_asn1_value(constant.value_node)
            try:
                value = value_from_xml(constant.value_node, module_name, raw_value) if constant.value_node is not None else value_from_xml(ET.Element("NullValue"), module_name)
            except ValueError as exc:
                issues.append(ImportIssue("WARNING", f"{module_name}.{constant.name}", f"Constant retained as raw value: {exc}"))
                value = value_from_xml(ET.Element("RawValue"), module_name, raw_value)
            assignment = ValueAssignment(
                name=constant.name,
                type_name=_type_name(constant.asn_node, module_name),
                type_expression=type_expression or _type_name(constant.asn_node, module_name),
                value=value, comment=_comment(ET.Element("comment", text=constant.comment)),
                raw_assignment=raw_assignment.strip(), raw_value=raw_value,
                raw_override=True, raw_explicit=False, structured_edit=False,
            )
            if span is not None and module_span is not None:
                asn1_spans[assignment.id] = relative
            values.append(assignment)

        # Restore exact compiler source order by sorting type/value assignments
        # on their XML source locations, then appending any synthetic entries.
        locations = {
            element.attrib.get("Name", ""): (int(element.attrib.get("Line", 0)),
                                             int(element.attrib.get("CharPositionInLine", 0)))
            for element in xml_module.iter()
            if element.tag in {"TypeAssignment", "ValueAssignment"}
        }
        by_name = {**{item.name: ("type", item) for item in definitions},
                   **{item.name: ("value", item) for item in values}}
        raw_entries = list(order)
        order.clear()
        for name in sorted(by_name, key=lambda item: locations.get(item, (0, 0))):
            kind, item = by_name[name]
            order.append({"kind": kind, "id": item.id, "prefix": "", "suffix": ""})
        order.extend(raw_entries)

        local_types = [item.name for item in definitions]
        local_values = [item.name for item in values]
        exports, value_exports = _exports(xml_module, module_text, local_types, local_values)
        imports = []
        for imported in _children(_first(xml_module, "ImportedModules"), "ImportedModule"):
            rule = {"module": imported.attrib.get("ID", imported.attrib.get("Name", "")), "types": []}
            rule["types"] = [item.attrib.get("Name", "") for item in _children(_first(imported, "ImportedTypes"), "ImportedType")]
            imported_values = [item.attrib.get("Name", "") for item in _children(_first(imported, "ImportedValues"), "ImportedValue")]
            if imported_values:
                rule["values"] = imported_values
            imports.append(rule)
        asn1_path = source.get("path")
        acn_path = acn_source.get("path")
        module = ModuleDefinition(
            name=module_name, types=definitions, value_assignments=values,
            raw_assignments=raw_assignments,
            imports=imports, exports=exports, value_exports=value_exports,
            asn1_filename=asn1_path.name if asn1_path else "",
            acn_filename=acn_path.name if acn_path else "",
            assignment_order=order, acn_assignment_order=acn_order,
            raw_asn1_module=module_text, raw_acn_module=acn_text,
            source_snapshot_asn1=str(whole_texts.get(source.get("path"), module_text)) if source else "",
            source_snapshot_acn=str(whole_texts.get(acn_source.get("path"), acn_text)) if acn_source else "",
            definition_header=module_text, acn_definition_header=acn_text,
            source_asn1_assignments=source_asn1_assignments,
            source_acn_assignments=source_acn_assignments,
            source_asn1_spans=asn1_spans, source_acn_spans=acn_spans,
        )
        modules.append(module)
    if not modules:
        raise SourceImportError("No modules found in asn1scc XML output")
    project = Project(modules=modules)
    for module in project.modules:
        project.sync_imports(module)
    return ImportResult(project, issues, paths, document, grammar)


def import_sources(paths: Iterable[str | Path], *, acn_v2: bool = False, timeout: int = 60) -> ImportResult:
    source_paths = [Path(path).expanduser().resolve() for path in paths]
    if not source_paths:
        raise SourceImportError("Select at least one .asn/.asn1 file")
    for path in source_paths:
        if not path.is_file():
            raise SourceImportError(f"Input file not found: {path}")
        if path.suffix.lower() not in _ASN1_SUFFIXES | {".acn"}:
            raise SourceImportError(f"Unsupported input extension {path.suffix!r}: {path}")
    if not any(path.suffix.lower() in _ASN1_SUFFIXES for path in source_paths):
        raise SourceImportError("ACN import requires its matching ASN.1 file(s)")
    files = [str(path) for path in source_paths if path.suffix.lower() in _ASN1_SUFFIXES]
    files += [str(path) for path in source_paths if path.suffix.lower() == ".acn"]
    generator = load_icd_generator()
    try:
        if acn_v2:
            data, xml_root = _run_compiler(files, None, True, timeout)
        else:
            data, xml_root = generator.run_asn1scc(files, None)
        if xml_root is None:
            raise SourceImportError("asn1scc did not produce the XML AST required for editing")
        return project_from_compiler_outputs(data, xml_root, generator, source_paths)
    except SourceImportError:
        raise
    except SystemExit as exc:
        raise SourceImportError(str(exc)) from exc
    except Exception as exc:
        raise SourceImportError(f"ICD Generator compiler pipeline failed: {exc}") from exc


__all__ = ["SourceImportError", "ImportIssue", "ImportResult", "import_sources", "project_from_compiler_outputs"]
