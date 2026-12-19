# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Semantic checks for the editor model.

These checks catch common editing mistakes; they are not a replacement for
asn1scc.  Expressions and callback bodies in particular still require final
compiler validation.
"""

from __future__ import annotations

import re
from dataclasses import dataclass
from decimal import Decimal, InvalidOperation
from enum import Enum
from typing import Any, Iterable, Mapping

try:  # Support both package imports and direct sys.path imports by the UI.
    from .model import (
        ACN_ONLY_KINDS, ALIGNMENTS, CONTAINER_KINDS, ENCODINGS, FIELD_KINDS,
        LENGTH_MODES, SIZEABLE_KINDS, Field, Project, TypeDefinition,
    )
except ImportError:  # pragma: no cover - exercised by direct script imports
    from model import (  # type: ignore
        ACN_ONLY_KINDS, ALIGNMENTS, CONTAINER_KINDS, ENCODINGS, FIELD_KINDS,
        LENGTH_MODES, SIZEABLE_KINDS, Field, Project, TypeDefinition,
    )


class Severity(str, Enum):
    ERROR = "ERROR"
    WARNING = "WARNING"
    INFO = "INFO"

    def __str__(self) -> str:
        return self.value


ERROR = Severity.ERROR
WARNING = Severity.WARNING
INFO = Severity.INFO
IssueSeverity = Severity


@dataclass(frozen=True)
class Issue:
    severity: Severity
    path: str
    message: str
    field_id: str | None = None

    def __post_init__(self) -> None:
        if not isinstance(self.severity, Severity):
            object.__setattr__(self, "severity", Severity(str(self.severity).upper()))

    def to_dict(self) -> dict[str, str | None]:
        return {"severity": self.severity.value, "path": self.path, "message": self.message, "field_id": self.field_id}


_TYPE_RE = re.compile(r"^[A-Z][A-Za-z0-9]*(?:-[A-Za-z0-9]+)*$")
_FIELD_RE = re.compile(r"^[a-z][A-Za-z0-9]*(?:-[A-Za-z0-9]+)*$")
_PATH_RE = re.compile(r"^[a-z][A-Za-z0-9]*(?:-[A-Za-z0-9]+)*(?:\.[a-z][A-Za-z0-9]*(?:-[A-Za-z0-9]+)*)*$")
_DOTTED_RE = re.compile(r"^[A-Za-z][A-Za-z0-9]*(?:-[A-Za-z0-9]+)*(?:\.[A-Za-z][A-Za-z0-9]*(?:-[A-Za-z0-9]+)*)*$")
_PATTERN_RE = re.compile(r"^'([0-9A-Fa-f\s]+)'H$|^'([01\s]+)'B$")
_EXPRESSION_ID_RE = re.compile(r"(?<![A-Za-z0-9_-])([a-z][A-Za-z0-9]*(?:-[A-Za-z0-9]+)*(?:\.[a-z][A-Za-z0-9]*(?:-[A-Za-z0-9]+)*)*)")
_BUILTIN_TYPES = {
    "INTEGER": "INTEGER", "REAL": "REAL", "BOOLEAN": "BOOLEAN",
    "IA5String": "IA5String", "NumericString": "NumericString",
    "OCTET STRING": "OCTET_STRING", "BIT STRING": "BIT_STRING",
    "NULL": "NULL", "SEQUENCE": "SEQUENCE", "SEQUENCE_OF": "SEQUENCE_OF",
    "CHOICE": "CHOICE", "OCTET_STRING": "OCTET_STRING", "BIT_STRING": "BIT_STRING",
}
_DECLARED_TYPES = {
    "ACN_INTEGER": {"INTEGER"}, "ACN_BOOLEAN": {"BOOLEAN"},
    "ACN_STRING": {"IA5String", "NumericString"}, "ACN_NULL": {"NULL"},
}
_KEYWORDS = frozenset(("and", "or", "not", "true", "false", "mod", "rem"))


def parse_number(value: Any, integer: bool = False) -> Decimal | None:
    """Parse a finite numeric literal; return None for named expressions."""
    if value is None or isinstance(value, bool):
        return None
    text = str(value).strip()
    if not text or not re.fullmatch(r"[+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?", text):
        return None
    try:
        result = Decimal(text)
    except InvalidOperation:
        return None
    if not result.is_finite() or (integer and result != result.to_integral_value()):
        return None
    return result


def numeric_bounds(field: Field) -> tuple[Decimal | None, Decimal | None]:
    integer = field.kind in ("INTEGER", "ACN_INTEGER", "ENUMERATED", "IA5String", "NumericString", "ACN_STRING", "OCTET_STRING", "BIT_STRING", "SEQUENCE_OF")
    return parse_number(field.get_min(), integer), parse_number(field.get_max(), integer)


def pattern_bit_length(pattern: Any) -> int | None:
    """Return the width of an ASN.1 `'...'H`/`'...'B` literal, else None."""
    if not isinstance(pattern, str):
        return None
    match = _PATTERN_RE.fullmatch(pattern.strip())
    if not match:
        return None
    digits = match.group(1) if match.group(1) is not None else match.group(2)
    width = 4 if match.group(1) is not None else 1
    count = sum(not char.isspace() for char in digits)
    return count * width if count else None


def ceil_log2(value: int | Decimal) -> int:
    """Bits needed for a non-negative integer range cardinality difference."""
    number = int(value)
    if number <= 0:
        return 0
    # Same convention as FsUtils.GetNumberOfBitsForNonNegativeInteger:
    # ceil(log2(number + 1)); callers pass a range difference or count - 1.
    return number.bit_length()


def size_expression(field: Field) -> str:
    """Return the effective ACN size expression in the field's native unit."""
    mode = field.get_length_mode()
    if mode == "external":
        return str(field.get("external_field", "") or field.get_size() or "")
    return field.get_size()


def effective_length_mode(field: Field) -> str:
    size = field.get_size().strip()
    if size == "null-terminated" or field.get_length_mode() == "null_terminated":
        return "null_terminated"
    if size == "deduced" or field.get_length_mode() == "deduced":
        return "deduced"
    if field.get_length_mode() == "external" or field.get("external_field", ""):
        return "external"
    if size and parse_number(size, True) is None:
        return "external" if _PATH_RE.fullmatch(size) else "fixed"
    if field.get_length_mode() == "fixed" or size:
        return "fixed"
    return "embedded"


def _is_identifier(value: Any, pattern: re.Pattern[str]) -> bool:
    return isinstance(value, str) and bool(pattern.fullmatch(value))


def _parameter_kind(kind: str) -> str:
    return {"ACN_INTEGER": "INTEGER", "ACN_BOOLEAN": "BOOLEAN", "ACN_STRING": "IA5String", "ACN_NULL": "NULL"}.get(kind, kind)


def _effective_kind(field: Field, types: Mapping[str, TypeDefinition], seen: set[str] | None = None) -> str:
    if field.kind != "REFERENCE":
        return field.kind
    seen = set() if seen is None else seen
    if field.reference_name in seen:
        return "REFERENCE"
    target = types.get(field.reference_name)
    if target is None:
        return "REFERENCE"
    seen.add(field.reference_name)
    return _effective_kind(target.root, types, seen)


def _resolve_path(path: str, scopes: Iterable[list[Field]], parameters: list[dict[str, str]], types: Mapping[str, TypeDefinition]) -> tuple[str, Field | dict[str, str]] | None:
    parts = path.split(".")
    for param in parameters:
        if parts[0] == param["name"] and len(parts) == 1:
            return "parameter", param
    scopes = list(scopes)
    for scope in reversed(scopes):
        node = next((f for f in scope if f.name == parts[0]), None)
        if node is None:
            continue
        for part in parts[1:]:
            if node.kind == "REFERENCE":
                target = types.get(node.reference_name)
                node = target.root if target else None  # type: ignore[assignment]
                if node is None:
                    return None
            node = next((f for f in node.children if f.name == part), None)  # type: ignore[union-attr]
            if node is None:
                return None
        return "field", node
    return None


def _validate_expression(expression: str, scopes: list[list[Field]], parameters: list[dict[str, str]], types: Mapping[str, TypeDefinition]) -> list[str]:
    """Return unknown field paths; deliberately not a full expression parser."""
    if not _PATH_RE.fullmatch(expression.strip()) and any(c in expression for c in "\r\n[]{},;"):
        return [expression]
    without_strings = re.sub(r'"(?:[^"]|"")*"', '""', expression)
    unknown: list[str] = []
    for match in _EXPRESSION_ID_RE.finditer(without_strings):
        path = match.group(1)
        if path in _KEYWORDS:
            continue
        if _resolve_path(path, scopes, parameters, types) is None:
            unknown.append(path)
    return unknown


def _validate_qualified_fields(project: Project) -> list[Issue]:
    """Run established field/ACN checks on a fully qualified project copy."""
    issues: list[Issue] = []
    type_defs = list(project.all_types())
    types = project.type_map()

    def add(severity: Severity, path: str, message: str, field_id: str | None = None) -> None:
        issues.append(Issue(severity, path, message, field_id))

    all_ids: dict[str, str] = {}
    for type_def in type_defs:
        nodes = [("type", type_def.id, type_def.name)] + [("field", f.id, f.name) for f in type_def.root.walk()]
        for category, node_id, name in nodes:
            if not isinstance(node_id, str) or not node_id:
                add(ERROR, f"{type_def.name}.{name}", f"Invalid {category} id")
            elif node_id in all_ids:
                add(ERROR, f"{type_def.name}.{name}", f"Duplicate node id {node_id!r}; first used at {all_ids[node_id]}", node_id)
            else:
                all_ids[node_id] = f"{type_def.name}.{name}"

    # Reference graph and cycles are independent of tree validation.
    graph: dict[str, set[str]] = {name: set() for name in types}
    for type_def in type_defs:
        if not _is_identifier(type_def.name, _TYPE_RE):
            add(ERROR, f"types.{type_def.name}", "Type name must be an ASN.1 uppercase identifier", type_def.id)
        if not isinstance(type_def.pdu, bool):
            add(ERROR, f"{type_def.name}.pdu", "pdu/root flag must be boolean", type_def.id)
        param_names: set[str] = set()
        for index, param in enumerate(type_def.parameters):
            path = f"{type_def.name}.parameters[{index}]"
            if not isinstance(param, Mapping):
                add(ERROR, path, "Parameter must be an object with type_name and name", type_def.id)
                continue
            type_name, name = param.get("type_name"), param.get("name")
            if not isinstance(type_name, str) or not (type_name in _BUILTIN_TYPES or _is_identifier(type_name, _DOTTED_RE)):
                add(ERROR, path, f"Invalid ACN parameter type {type_name!r}", type_def.id)
            if not _is_identifier(name, _FIELD_RE):
                add(ERROR, path, f"Invalid ACN parameter name {name!r}", type_def.id)
            elif name in param_names:
                add(ERROR, path, f"Duplicate ACN parameter name {name!r}", type_def.id)
            param_names.add(str(name))
        if type_def.root.kind == "RAW" and type_def.preserves_raw("asn1"):
            # Compiler-backed advanced assignment: semantic validation is done
            # by asn1scc on the retained source, not by packet-field rules.
            continue
        for node in type_def.root.walk():
            path = f"{type_def.name}.{node.name or node.kind}"
            if node.kind == "REFERENCE":
                if not node.reference_name:
                    add(ERROR, path, "REFERENCE requires reference_name", node.id)
                elif node.reference_name not in types:
                    # Also accept a syntactically valid Module.Type reference as
                    # an external dependency, but not an unknown local plain name.
                    if "." not in node.reference_name:
                        add(ERROR, path, f"Unknown referenced type {node.reference_name!r}", node.id)
                elif not node.acn_only:
                    # ACN-only inserted references affect wire encoding but are
                    # not ASN.1 components and must not create ASN.1 cycles.
                    graph[project.qualified_type_name(type_def)].add(node.reference_name)
            for arg in list(node.arguments) + list(node.element_arguments):
                if not isinstance(arg, str) or not arg.strip() or any(c in arg for c in "\r\n<>[]{}"):
                    add(ERROR, path, f"Unsafe ACN argument {arg!r}", node.id)
            if node.kind in CONTAINER_KINDS and node.acn_only:
                add(ERROR, path, "ACN-only node cannot be a container", node.id)

    visiting: set[str] = set()
    visited: set[str] = set()

    def visit(name: str, chain: list[str]) -> None:
        if name in visiting:
            cycle = chain[chain.index(name):] + [name] if name in chain else chain + [name]
            add(ERROR, "references", "Reference cycle: " + " -> ".join(cycle))
            return
        if name in visited or name not in graph:
            return
        visiting.add(name)
        for dependency in sorted(graph[name]):
            visit(dependency, chain + [name])
        visiting.remove(name)
        visited.add(name)

    for name in graph:
        visit(name, [])

    def validate_field(field: Field, type_def: TypeDefinition, path: str, parent: Field | None, scopes: list[list[Field]]) -> None:
        if type_def.preserves_raw("both"):
            return
        fid = field.id
        label = path
        if field.kind not in FIELD_KINDS:
            add(ERROR, label, f"Unknown field kind {field.kind!r}", fid)
            return
        is_root = parent is None
        if field.kind in ("SEQUENCE", "CHOICE"):
            # Report each collision once at its container instead of emitting
            # duplicate ASN.1 and ACN errors for every occurrence. Fields are
            # deliberately preserved so the user can inspect and correct them.
            by_name: dict[str, list[Field]] = {}
            for child in field.children:
                if child.name:
                    by_name.setdefault(child.name, []).append(child)
            for name, matches in by_name.items():
                if len(matches) < 2:
                    continue
                asn1_count = sum(not child.acn_only for child in matches)
                syntax = "ASN.1 + ACN" if asn1_count > 1 else "ACN"
                container_name = field.name or type_def.name
                add(
                    ERROR, f"{path}.{name}",
                    f"Duplicate {syntax} field name {name!r} in {field.kind} "
                    f"{container_name!r}; {len(matches)} fields share this name",
                    matches[1].id,
                )
        if field.element_arguments and field.kind != "SEQUENCE_OF":
            add(ERROR, label, "element_arguments belongs on SEQUENCE_OF; use arguments on its element reference", fid)
        if field.element_arguments:
            add(WARNING, label, "ACN fields passed as SEQUENCE OF element arguments require --acn-v2", fid)
        if not is_root and not field.name and not (parent and parent.kind == "SEQUENCE_OF"):
            add(ERROR, label, "Field name is required", fid)
        if not is_root and field.name and not _is_identifier(field.name, _FIELD_RE):
            add(ERROR, label, "Field name must be an ASN.1 lowercase identifier", fid)
        if is_root and field.name and field.name != type_def.name:
            add(INFO, label, "Root field name differs from its named type; exporters use the type name", fid)
        for attr in ("comment", "unit"):
            value = getattr(field, attr)
            if not isinstance(value, str):
                add(ERROR, f"{label}.{attr}", f"{attr} must be a string", fid)
            elif "\n" in value or "\r" in value:
                add(ERROR, f"{label}.{attr}", "Line breaks are not allowed; they can inject ASN.1/ACN syntax", fid)
        if "\n" in type_def.comment or "\r" in type_def.comment:
            add(ERROR, f"{type_def.name}.comment", "Line breaks are not allowed in comments", type_def.id)
        if field.kind in ACN_ONLY_KINDS:
            if not field.acn_only:
                add(ERROR, label, "ACN_* kinds must have acn_only=True", fid)
            if is_root or parent is None or parent.kind not in ("SEQUENCE", "CHOICE"):
                add(ERROR, label, "ACN-only fields are allowed only inside SEQUENCE or CHOICE", fid)
            if field.declared_type not in _DECLARED_TYPES[field.kind]:
                add(ERROR, label, f"{field.kind} requires declared type {'/'.join(sorted(_DECLARED_TYPES[field.kind]))}", fid)
        elif field.acn_only and field.kind not in ("NULL", "REFERENCE"):
            add(ERROR, label, "acn_only is valid only for ACN_* fields, inserted NULL, or named REFERENCE fields", fid)
        if field.kind == "REFERENCE" and field.acn_only:
            if is_root or parent is None or parent.kind != "SEQUENCE":
                add(ERROR, label, "ACN-only named references are allowed only inside SEQUENCE", fid)
            if not (field.declared_type or field.reference_name):
                add(ERROR, label, "ACN-only named reference requires declared_type/reference_name", fid)
        if field.kind == "REFERENCE" and not _is_identifier(field.reference_name.replace(".", ""), _TYPE_RE) and "." not in field.reference_name:
            add(ERROR, label, "Invalid referenced type identifier", fid)
        if field.kind == "REFERENCE" and field.children:
            add(ERROR, label, "REFERENCE cannot have inline children", fid)
        if field.kind not in CONTAINER_KINDS and field.kind != "REFERENCE" and field.children:
            add(ERROR, label, "Primitive fields cannot have children", fid)
        if field.kind == "CHOICE" and not field.children:
            add(ERROR, label, "CHOICE requires at least one alternative", fid)
        if field.kind == "SEQUENCE_OF" and len(field.children) != 1:
            add(ERROR, label, "SEQUENCE_OF requires exactly one element child", fid)
        if field.optional and (is_root or parent is None or parent.kind != "SEQUENCE"):
            add(ERROR, label, "OPTIONAL is allowed only on direct SEQUENCE components", fid)

        props = field.properties
        if not isinstance(props, dict):
            add(ERROR, label, "properties must be a dictionary", fid)
            return
        encoding = field.get_encoding()
        if encoding not in ENCODINGS:
            add(ERROR, f"{label}.encoding", f"Unsupported encoding {encoding!r}", fid)
        endian = str(props.get("endianness", "big") or "big")
        if endian not in ("big", "little"):
            add(ERROR, f"{label}.endianness", "endianness must be big or little", fid)
        align = field.get_alignment()
        if align not in ALIGNMENTS:
            add(ERROR, f"{label}.align", "align must be none, byte, word, or dword", fid)
        mode = field.get_length_mode()
        if mode not in LENGTH_MODES:
            add(ERROR, f"{label}.length_mode", f"Invalid length_mode {mode!r}", fid)
        if not isinstance(props.get("save_position", False), bool):
            add(ERROR, f"{label}.save_position", "save_position must be boolean", fid)
        elif props.get("save_position") and not (field.kind == "ACN_NULL" or (field.kind == "NULL" and field.acn_only)):
            add(ERROR, f"{label}.save_position", "save-position is supported only on ACN-inserted NULL fields", fid)
        if not isinstance(props.get("encode_values", False), bool):
            add(ERROR, f"{label}.encode_values", "encode_values must be boolean", fid)
        for key in ("mapping_function", "post_encoding", "pre_decoding"):
            value = props.get(key, "")
            if value and (not isinstance(value, str) or not _DOTTED_RE.fullmatch(value)):
                add(ERROR, f"{label}.{key}", "Expected a dotted function identifier on one line", fid)
        if props.get("mapping_function") and (field.kind == "REAL" or field.kind not in ("INTEGER", "ACN_INTEGER", "ENUMERATED", "REFERENCE")):
            add(ERROR, f"{label}.mapping_function", "mapping-function is supported only for INTEGER and ENUMERATED fields", fid)
        for key, token in (("post_encoding", "post-encoding-function"), ("pre_decoding", "post-decoding-validator")):
            if props.get(key) and field.kind != "SEQUENCE":
                add(ERROR, f"{label}.{key}", f"{token} is supported only on SEQUENCE types", fid)
        advanced = props.get("advanced_properties", "")
        if advanced:
            if not isinstance(advanced, str) or any(c in advanced for c in "\r\n[]{},"):
                add(ERROR, f"{label}.advanced_properties", "Advanced text must be single-line and cannot contain brackets, braces, or commas", fid)
            else:
                add(WARNING, f"{label}.advanced_properties", "Advanced free-form text is preserved as metadata but not exported; use typed properties", fid)

        present = str(props.get("present_when", "") or "")
        condition = str(props.get("condition", "") or "")
        if present and condition and present != condition:
            add(ERROR, label, "present_when and condition disagree", fid)
        present = present or condition
        if present:
            valid_context = (parent is not None and parent.kind == "CHOICE") or (field.optional and parent is not None and parent.kind == "SEQUENCE")
            if not valid_context:
                add(ERROR, f"{label}.present_when", "present-when requires an OPTIONAL SEQUENCE component or a CHOICE alternative", fid)
            if parent is not None and parent.kind == "CHOICE" and parent.get("determinant"):
                add(ERROR, f"{label}.present_when", "CHOICE determinant and alternative present-when cannot be combined", fid)
            for unknown in _validate_expression(present, scopes, type_def.parameters, types):
                add(ERROR, f"{label}.present_when", f"Unknown or unsafe expression field {unknown!r}", fid)
            for match in _EXPRESSION_ID_RE.finditer(re.sub(r'"(?:[^"]|"")*"', '""', present)):
                expression_path = match.group(1)
                if expression_path in _KEYWORDS:
                    continue
                resolved = _resolve_path(expression_path, scopes, type_def.parameters, types)
                if resolved and resolved[0] == "field" and isinstance(resolved[1], Field) and resolved[1].optional:
                    add(ERROR, f"{label}.present_when", f"OPTIONAL ASN.1 field {expression_path!r} cannot be an encoding determinant", fid)

        determinant = str(props.get("determinant", "") or "")
        if determinant:
            if field.kind == "CHOICE" and any(child.get("present_when") or child.get("condition") for child in field.children):
                add(ERROR, f"{label}.determinant", "CHOICE determinant and alternative present-when cannot be combined", fid)
            if field.kind != "CHOICE" and field.kind != "REFERENCE":
                add(WARNING, f"{label}.determinant", "determinant is normally used on CHOICE or a reference to one", fid)
            if not _PATH_RE.fullmatch(determinant):
                add(ERROR, f"{label}.determinant", "Determinant must be a field path", fid)
            else:
                resolved = _resolve_path(determinant, scopes, type_def.parameters, types)
                if resolved is None:
                    add(ERROR, f"{label}.determinant", f"Unknown determinant {determinant!r}", fid)
                elif resolved[0] == "field":
                    det_field = resolved[1]
                    assert isinstance(det_field, Field)
                    det_kind = _effective_kind(det_field, types)
                    if det_field.optional or det_kind not in ("INTEGER", "ENUMERATED", "BOOLEAN", "ACN_INTEGER", "ACN_BOOLEAN", "REFERENCE"):
                        add(ERROR, f"{label}.determinant", "Determinant must be a non-optional integer, enum, or boolean field", fid)

        # Numeric ranges and fixed-width encodings.
        minimum, maximum = numeric_bounds(field)
        if field.kind in ("INTEGER", "REAL", "ACN_INTEGER"):
            if field.get_min() and minimum is None:
                add(WARNING, f"{label}.min", "Named/non-numeric minimum cannot be statically checked", fid)
            if field.get_max() and maximum is None:
                add(WARNING, f"{label}.max", "Named/non-numeric maximum cannot be statically checked", fid)
            if minimum is not None and maximum is not None and minimum > maximum:
                add(ERROR, f"{label}.range", "Minimum exceeds maximum", fid)
            if field.kind == "REAL" and encoding not in ("", "pos-int", "twos-complement", "IEEE754-1985-32", "IEEE754-1985-64"):
                add(ERROR, f"{label}.encoding", "REAL supports IEEE754 or scaled pos-int/twos-complement encoding", fid)
            if field.kind != "REAL" and encoding not in ("", "pos-int", "twos-complement", "ASCII", "BCD"):
                add(ERROR, f"{label}.encoding", "INTEGER supports pos-int, twos-complement, ASCII, or BCD", fid)
            signed = minimum is not None and minimum < 0
            unsigned = minimum is not None and minimum >= 0
            if encoding == "pos-int" and signed:
                add(ERROR, f"{label}.encoding", "Signed INTEGER/REAL cannot use pos-int", fid)
            if encoding in ("pos-int", "BCD") and field.kind == "REAL" and signed:
                add(ERROR, f"{label}.encoding", "Scaled REAL with negative range requires twos-complement", fid)
            if encoding == "BCD" and signed:
                add(ERROR, f"{label}.encoding", "Signed INTEGER cannot use BCD", fid)
            if encoding == "twos-complement" and unsigned:
                add(ERROR, f"{label}.encoding", "Unsigned INTEGER/REAL cannot use twos-complement", fid)
            if encoding in ("pos-int", "twos-complement") and minimum is None:
                add(WARNING, f"{label}.encoding", "Sign cannot be proven for a named/unbounded minimum", fid)
            if field.kind == "REAL" and encoding in ("pos-int", "twos-complement") and (minimum is None or maximum is None):
                add(ERROR, f"{label}.range", "Scaled REAL requires a closed numeric range", fid)
            size_text = field.get_size().strip()
            size = parse_number(size_text, True)
            if size_text and size is None and size_text not in ("null-terminated", "deduced"):
                add(WARNING, f"{label}.size", "Named size expression cannot be statically checked", fid)
            if encoding in ("pos-int", "twos-complement") and not size_text:
                add(ERROR, f"{label}.size", "Fixed binary encoding requires an explicit size", fid)
            if size_text and not encoding and field.kind != "REAL":
                add(ERROR, f"{label}.encoding", "A fixed numeric size requires an encoding", fid)
            if encoding in ("ASCII", "BCD") and not size_text:
                add(ERROR, f"{label}.size", "ASCII/BCD encoding requires a fixed size or null-terminated size", fid)
            if size_text == "null-terminated":
                if encoding not in ("ASCII", "BCD"):
                    add(ERROR, f"{label}.encoding", "Null-terminated numeric encoding requires ASCII or BCD", fid)
                pattern = str(props.get("termination_pattern", "") or "")
                bits = pattern_bit_length(pattern)
                if bits is None and pattern:
                    add(ERROR, f"{label}.termination_pattern", "Invalid numeric termination pattern", fid)
                elif bits is not None and (bits % 8 or bits > 80):
                    add(ERROR, f"{label}.termination_pattern", "Numeric terminator must be whole bytes, at most 10 bytes", fid)
            if size_text == "deduced":
                add(ERROR, f"{label}.size", "Deduced size is not applicable to numeric fields", fid)
            if field.kind == "REAL" and encoding.startswith("IEEE754") and size_text:
                add(ERROR, f"{label}.size", "IEEE REAL encoding does not take an explicit size", fid)
            if size is not None:
                if size <= 0:
                    add(ERROR, f"{label}.size", "Fixed encoding size must be greater than zero", fid)
                if encoding in ("pos-int", "twos-complement") and size > 64:
                    add(ERROR, f"{label}.size", "Fixed binary widths above 64 bits are unsupported by this editor", fid)
                if encoding == "ASCII" and int(size) % 8:
                    add(ERROR, f"{label}.size", "ASCII fixed size must be a multiple of 8 bits", fid)
                if encoding == "BCD" and int(size) % 4:
                    add(ERROR, f"{label}.size", "BCD fixed size must be a multiple of 4 bits", fid)
            if endian == "little":
                ieee_ok = field.kind == "REAL" and encoding in ("IEEE754-1985-32", "IEEE754-1985-64") and not size_text
                binary_ok = encoding in ("pos-int", "twos-complement") and size in (Decimal(16), Decimal(32), Decimal(64))
                if not (ieee_ok or binary_ok):
                    add(ERROR, f"{label}.endianness", "Little endian requires fixed binary size 16/32/64 (or IEEE 32/64)", fid)
            if size is not None and size > 0 and minimum is not None and maximum is not None and not props.get("mapping_function"):
                enc_min: Decimal | None = None
                enc_max: Decimal | None = None
                bits = int(size)
                if encoding == "pos-int" and bits <= 64:
                    enc_min, enc_max = Decimal(0), Decimal(2 ** bits - 1)
                elif encoding == "twos-complement" and 1 <= bits <= 64:
                    enc_min, enc_max = Decimal(-(2 ** (bits - 1))), Decimal(2 ** (bits - 1) - 1)
                elif encoding == "ASCII" and bits % 8 == 0 and bits // 8 <= 20:
                    digits = bits // 8
                    if signed:
                        enc_min, enc_max = Decimal(-(10 ** (digits - 1))), Decimal(10 ** (digits - 1) - 1)
                    else:
                        enc_min, enc_max = Decimal(0), Decimal(10 ** digits - 1)
                elif encoding == "BCD" and bits % 4 == 0 and bits // 4 <= 20:
                    enc_min, enc_max = Decimal(0), Decimal(10 ** (bits // 4) - 1)
                if enc_min is not None and enc_max is not None and (minimum < enc_min or maximum > enc_max):
                    add(ERROR, f"{label}.range", f"Range {minimum}..{maximum} does not fit {encoding} size {bits}: encodable range is {enc_min}..{enc_max}", fid)

        if field.kind == "ENUMERATED":
            values = props.get("enum_values", [])
            if not isinstance(values, list) or not values:
                add(ERROR, f"{label}.enum_values", "ENUMERATED requires at least one {name,value} entry", fid)
                values = []
            names: set[str] = set()
            numbers: set[int] = set()
            for index, item in enumerate(values):
                ipath = f"{label}.enum_values[{index}]"
                if not isinstance(item, Mapping):
                    add(ERROR, ipath, "Enumerated value must be an object", fid)
                    continue
                name, value = item.get("name"), item.get("value")
                if not _is_identifier(name, _FIELD_RE):
                    add(ERROR, ipath, f"Invalid enumerant name {name!r}", fid)
                elif name in names:
                    add(ERROR, ipath, f"Duplicate enumerant name {name!r}", fid)
                names.add(str(name))
                if isinstance(value, bool) or not isinstance(value, int):
                    add(ERROR, ipath, "Enumerant value must be an integer", fid)
                elif value in numbers:
                    add(ERROR, ipath, f"Duplicate enumerant value {value}", fid)
                else:
                    numbers.add(value)
            overrides = props.get("enum_acn_values", {})
            if not isinstance(overrides, Mapping):
                add(ERROR, f"{label}.enum_acn_values", "ACN enumerant values must be an object keyed by name", fid)
                overrides = {}
            unknown_overrides = set(overrides) - names
            if unknown_overrides:
                add(ERROR, f"{label}.enum_acn_values", f"Unknown enumerants: {sorted(unknown_overrides)}", fid)
            acn_numbers: list[int] = []
            for item in values:
                if not isinstance(item, Mapping):
                    continue
                name = item.get("name")
                value = overrides.get(name, item.get("value"))
                if isinstance(value, bool) or not isinstance(value, int):
                    add(ERROR, f"{label}.enum_acn_values.{name}", "ACN enumerant value must be an integer", fid)
                else:
                    acn_numbers.append(value)
            if overrides and not props.get("encode_values", False):
                add(ERROR, f"{label}.enum_acn_values", "Per-enumerant ACN values require encode-values", fid)
            if numbers:
                encode_values = bool(props.get("encode_values", False))
                if encode_values:
                    numbers = acn_numbers
                if encoding in ("pos-int", "twos-complement") and not field.get_size():
                    add(ERROR, f"{label}.size", "Fixed binary ENUMERATED encoding requires an explicit size", fid)
                if field.get_size() and not encoding:
                    add(ERROR, f"{label}.encoding", "An explicit ENUMERATED size requires an encoding", fid)
                enum_size = parse_number(field.get_size(), True)
                if enum_size is not None:
                    if enum_size <= 0:
                        add(ERROR, f"{label}.size", "Fixed encoding size must be greater than zero", fid)
                    if encoding in ("pos-int", "twos-complement") and enum_size > 64:
                        add(ERROR, f"{label}.size", "Fixed binary widths above 64 bits are unsupported by this editor", fid)
                    if encoding == "ASCII" and int(enum_size) % 8:
                        add(ERROR, f"{label}.size", "ASCII fixed size must be a multiple of 8 bits", fid)
                    if encoding == "BCD" and int(enum_size) % 4:
                        add(ERROR, f"{label}.size", "BCD fixed size must be a multiple of 4 bits", fid)
                if not encode_values and encoding == "twos-complement":
                    add(ERROR, f"{label}.encoding", "ENUMERATED indexes are unsigned; twos-complement requires encode-values and signed values", fid)
                elif encode_values and encoding == "twos-complement" and min(numbers) >= 0:
                    add(ERROR, f"{label}.encoding", "Non-negative ENUMERATED values cannot use twos-complement", fid)
                elif encode_values and encoding in ("pos-int", "BCD") and min(numbers) < 0:
                    add(ERROR, f"{label}.encoding", "Negative ENUMERATED values require twos-complement", fid)
                if enum_size is not None and enum_size > 0 and not props.get("mapping_function"):
                    bits = int(enum_size)
                    if encode_values:
                        if encoding == "pos-int" and max(numbers) >= 2 ** bits:
                            add(ERROR, f"{label}.range", "Enumerant value does not fit fixed encoding width", fid)
                        elif encoding == "twos-complement" and not (-(2 ** (bits - 1)) <= min(numbers) and max(numbers) < 2 ** (bits - 1)):
                            add(ERROR, f"{label}.range", "Enumerant values do not fit signed fixed width", fid)
                        elif encoding == "ASCII" and bits % 8 == 0 and max(numbers) >= 10 ** (bits // 8):
                            add(ERROR, f"{label}.range", "Enumerant values do not fit fixed ASCII width", fid)
                        elif encoding == "BCD" and bits % 4 == 0 and max(numbers) >= 10 ** (bits // 4):
                            add(ERROR, f"{label}.range", "Enumerant values do not fit fixed BCD width", fid)
                    elif encoding in ("pos-int", "ASCII", "BCD"):
                        if encoding == "pos-int":
                            fits = len(numbers) <= 2 ** bits
                        elif encoding == "ASCII" and bits % 8 == 0:
                            fits = len(numbers) <= 10 ** (bits // 8)
                        elif encoding == "BCD" and bits % 4 == 0:
                            fits = len(numbers) <= 10 ** (bits // 4)
                        else:
                            fits = True
                        if not fits:
                            add(ERROR, f"{label}.range", "Too many enumerant indexes for the fixed encoding width", fid)

        if field.kind in ("IA5String", "NumericString", "ACN_STRING", "OCTET_STRING", "BIT_STRING", "SEQUENCE_OF"):
            if minimum is None:
                minimum = parse_number(field.get_min(), True)
            if maximum is None:
                maximum = parse_number(field.get_max(), True)
            if minimum is not None and maximum is not None:
                if minimum < 0 or maximum < minimum:
                    add(ERROR, f"{label}.range", "Counts must satisfy 0 <= min <= max", fid)
                if minimum != maximum and field.get_length_mode() == "fixed":
                    add(ERROR, f"{label}.length_mode", "Fixed length mode requires equal ASN.1 min and max", fid)
            elif field.get_min() or field.get_max():
                add(WARNING, f"{label}.range", "Named/unbounded sizeable constraints cannot be statically checked", fid)
            if field.kind in ("IA5String", "NumericString", "ACN_STRING") and encoding not in ("", "ASCII"):
                add(ERROR, f"{label}.encoding", "IA5String/NumericString support only ASCII or default uPER-like encoding", fid)
            effective_mode = effective_length_mode(field)
            size_text = size_expression(field).strip()
            fixed_size = parse_number(size_text, True)
            if effective_mode == "external" and not size_text:
                add(ERROR, f"{label}.external_field", "External length mode requires a determinant field", fid)
            elif effective_mode == "external" and not _PATH_RE.fullmatch(size_text):
                add(ERROR, f"{label}.external_field", "External determinant must be a field path", fid)
            else:
                if effective_mode == "external":
                    resolved = _resolve_path(size_text, scopes, type_def.parameters, types)
                    if resolved is None:
                        add(ERROR, f"{label}.external_field", f"Unknown external determinant {size_text!r}", fid)
                    elif resolved[0] == "field":
                        det = resolved[1]
                        assert isinstance(det, Field)
                        if det.optional or _parameter_kind(_effective_kind(det, types)) not in ("INTEGER", "ENUMERATED", "REFERENCE"):
                            add(ERROR, f"{label}.external_field", "External length determinant must be a non-optional integer field", fid)
            if effective_mode == "fixed" and not size_text:
                add(ERROR, f"{label}.size", "Fixed length mode requires an explicit size", fid)
            if effective_mode == "null_terminated":
                pattern = str(props.get("termination_pattern", "") or "")
                bits = pattern_bit_length(pattern)
                if field.kind in ("OCTET_STRING", "BIT_STRING", "SEQUENCE_OF") and not pattern:
                    add(ERROR, f"{label}.termination_pattern", "OCTET STRING, BIT STRING and SEQUENCE OF null termination requires an explicit pattern", fid)
                elif bits is None and pattern:
                    add(ERROR, f"{label}.termination_pattern", "Invalid termination pattern; expected '00'H or '0101'B", fid)
                elif bits is not None and field.kind in ("IA5String", "NumericString", "ACN_STRING") and (bits % 8 or bits > 80):
                    add(ERROR, f"{label}.termination_pattern", "String terminator must contain whole bytes and at most 10 bytes", fid)
                if field.kind in ("IA5String", "NumericString", "ACN_STRING"):
                    if encoding != "ASCII":
                        add(ERROR, f"{label}.encoding", "Null-terminated strings require ASCII encoding", fid)
                    if minimum is not None and maximum is not None and minimum == maximum:
                        add(ERROR, f"{label}.length_mode", "Null-terminated strings require variable ASN.1 size", fid)
            if effective_mode == "deduced":
                if props.get("termination_pattern"):
                    add(ERROR, f"{label}.termination_pattern", "Deduced size cannot have a termination pattern", fid)
                if minimum is not None and maximum is not None and minimum == maximum:
                    add(ERROR, f"{label}.length_mode", "Deduced size requires variable ASN.1 size", fid)
                if field.kind in ("IA5String", "NumericString", "ACN_STRING") and encoding != "ASCII":
                    add(ERROR, f"{label}.encoding", "Deduced strings require ASCII encoding", fid)
                if field.kind == "BIT_STRING":
                    add(ERROR, f"{label}.length_mode", "BIT STRING cannot use deduced size", fid)
            if effective_mode == "fixed" and fixed_size is not None and minimum is not None and maximum is not None:
                if minimum != maximum or fixed_size != minimum:
                    add(ERROR, f"{label}.size", f"Fixed ACN size {fixed_size} must equal fixed ASN.1 SIZE {minimum}", fid)
            if effective_mode == "embedded" and size_text:
                add(ERROR, f"{label}.size", "Embedded length uses ASN.1 SIZE; use fixed/external/null_terminated/deduced explicitly", fid)
            if props.get("termination_pattern") and effective_mode != "null_terminated":
                add(ERROR, f"{label}.termination_pattern", "termination-pattern requires null_terminated length mode", fid)
            alphabet = props.get("alphabet", "")
            if alphabet and field.kind not in ("IA5String", "NumericString", "ACN_STRING"):
                add(WARNING, f"{label}.alphabet", "Alphabet applies only to string fields", fid)
            if isinstance(alphabet, str) and any(c in alphabet for c in "\r\n\""):
                add(ERROR, f"{label}.alphabet", "Alphabet must be single-line text without double quotes", fid)

        if field.kind in ("NULL", "ACN_NULL"):
            pattern = str(props.get("pattern", "") or "")
            if pattern and pattern_bit_length(pattern) is None:
                add(ERROR, f"{label}.pattern", "Invalid NULL pattern literal", fid)
        if field.kind in ("BOOLEAN", "ACN_BOOLEAN"):
            true_pattern = str(props.get("true_value", "") or "")
            false_pattern = str(props.get("false_value", "") or "")
            for key, pattern in (("true_value", true_pattern), ("false_value", false_pattern)):
                if pattern:
                    bits = pattern_bit_length(pattern)
                    if bits is None or not pattern.endswith("'B"):
                        add(ERROR, f"{label}.{key}", "Boolean values must be non-empty binary literals such as '1'B", fid)
            if true_pattern and false_pattern and pattern_bit_length(true_pattern) != pattern_bit_length(false_pattern):
                add(ERROR, label, "Boolean true/false patterns must have equal widths", fid)

        # Validate reference arguments at their use site, where their scope exists.
        arguments = field.arguments
        if parent is not None and parent.kind == "SEQUENCE_OF":
            if parent.element_arguments and field.arguments:
                add(ERROR, label, "Specify element arguments on SEQUENCE_OF or its element, not both", fid)
            arguments = parent.element_arguments or field.arguments
            if field.arguments and not parent.element_arguments:
                add(WARNING, label, "ACN fields passed as SEQUENCE OF element arguments require --acn-v2", fid)
        if field.kind == "REFERENCE" and field.reference_name in types:
            target = types[field.reference_name]
            if len(arguments) != len(target.parameters):
                add(ERROR, label, f"Reference {target.name} expects {len(target.parameters)} ACN arguments, got {len(arguments)}", fid)
            for index, (arg, param) in enumerate(zip(arguments, target.parameters)):
                if not _PATH_RE.fullmatch(arg):
                    continue  # General expressions are checked by asn1scc.
                resolved = _resolve_path(arg, scopes, type_def.parameters, types)
                if resolved is None:
                    add(ERROR, f"{label}.arguments[{index}]", f"Unknown ACN argument field {arg!r}", fid)
                    continue
                expected = param.get("type_name", "")
                if resolved[0] == "parameter":
                    actual_param = resolved[1]
                    assert isinstance(actual_param, dict)
                    actual = actual_param.get("type_name", "")
                else:
                    actual_field = resolved[1]
                    assert isinstance(actual_field, Field)
                    actual = _effective_kind(actual_field, types)
                expected_kind = _BUILTIN_TYPES.get(expected, expected)
                if expected in types:
                    expected_kind = _effective_kind(types[expected].root, types)
                compatible = _parameter_kind(actual) == _parameter_kind(expected_kind) or actual == "REFERENCE" or expected_kind == "REFERENCE"
                if not compatible:
                    add(WARNING, f"{label}.arguments[{index}]", f"Argument kind {actual} may not match parameter type {expected}", fid)

        if field.kind in CONTAINER_KINDS:
            child_scopes = scopes + [field.children]
            for index, child in enumerate(field.children):
                child_name = child.name or ("element" if field.kind == "SEQUENCE_OF" else str(index))
                validate_field(child, type_def, f"{label}.{child_name}", field, child_scopes)

    for type_def in type_defs:
        validate_field(type_def.root, type_def, type_def.name or type_def.id, None, [])

    return issues


def validate_project(project: Project) -> list[Issue]:
    """Validate every module and all local/cross-module references."""
    if not isinstance(project, Project):
        return [Issue(ERROR, "project", "validate_project expects a Project")]
    issues: list[Issue] = []
    module_names = [module.name for module in project.modules]
    if len(set(module_names)) != len(module_names):
        issues.append(Issue(ERROR, "modules", "Module names must be unique"))
    filenames: set[str] = set()
    for module in project.modules:
        for filename, suffix in zip(module.output_filenames(), (".asn1", ".acn")):
            valid_suffix = filename.lower().endswith((".asn1", ".asn") if suffix == ".asn1" else (suffix,))
            if filename in filenames or not valid_suffix \
                    or "/" in filename or "\\" in filename:
                issues.append(Issue(ERROR, f"{module.name}.filenames", f"Duplicate or invalid output filename {filename!r}"))
            filenames.add(filename)
        if "ALL" in module.exports and module.exports != ["ALL"]:
            issues.append(Issue(ERROR, f"{module.name}.exports", "EXPORTS ALL cannot be combined with individual type names"))
        if "ALL" in module.value_exports and module.value_exports != ["ALL"]:
            issues.append(Issue(ERROR, f"{module.name}.exports", "EXPORTS ALL cannot be combined with individual value names"))
        if ("ALL" in module.exports and module.value_exports not in ([], ["ALL"])) or (
                "ALL" in module.value_exports and module.exports not in ([], ["ALL"])):
            issues.append(Issue(ERROR, f"{module.name}.exports", "EXPORTS ALL cannot be combined with an explicit type/value list"))
        if len(module.exports) != len(set(module.exports)):
            issues.append(Issue(ERROR, f"{module.name}.exports", "EXPORTS contains duplicate type names"))
        seen_import_modules: set[str] = set()
        for rule in module.imports:
            imported_module = rule.get("module", "")
            if imported_module in seen_import_modules:
                issues.append(Issue(WARNING, f"{module.name}.imports", f"Duplicate IMPORTS rule for {imported_module}; exporter merges it"))
            seen_import_modules.add(imported_module)
            if len(rule.get("types", [])) != len(set(rule.get("types", []))):
                issues.append(Issue(WARNING, f"{module.name}.imports", f"Duplicate imported type in rule for {imported_module}; exporter removes it"))
            if len(rule.get("values", [])) != len(set(rule.get("values", []))):
                issues.append(Issue(WARNING, f"{module.name}.imports", f"Duplicate imported value in rule for {imported_module}; exporter removes it"))
            owner = project.find_module(rule.get("module", ""))
            if owner is None:
                issues.append(Issue(ERROR, f"{module.name}.imports", f"Unknown imported module {rule.get('module')!r}"))
                continue
            for type_name in rule.get("types", []):
                if owner.find_type(type_name) is None:
                    issues.append(Issue(ERROR, f"{module.name}.imports", f"Unknown imported type {owner.name}.{type_name}"))
                elif not owner.allows_export(type_name):
                    issues.append(Issue(ERROR, f"{module.name}.imports", f"Type {owner.name}.{type_name} is not listed in EXPORTS"))
                if module.find_type(type_name) is not None:
                    issues.append(Issue(ERROR, f"{module.name}.imports", f"Imported type {type_name} collides with a local type; ASN.1 IMPORTS uses an unqualified name"))
            for value_name in rule.get("values", []):
                if owner.find_value(value_name) is None:
                    issues.append(Issue(ERROR, f"{module.name}.imports", f"Unknown imported value {owner.name}.{value_name}"))
                elif not owner.allows_value_export(value_name):
                    issues.append(Issue(ERROR, f"{module.name}.imports", f"Value {owner.name}.{value_name} is not listed in EXPORTS"))
                if module.find_value(value_name) is not None:
                    issues.append(Issue(ERROR, f"{module.name}.imports", f"Imported value {value_name} collides with a local value"))
        for type_name in module.exports:
            if type_name != "ALL" and module.find_type(type_name) is None:
                issues.append(Issue(ERROR, f"{module.name}.exports", f"Unknown exported type {type_name!r}"))
        for value_name in module.value_exports:
            if value_name != "ALL" and module.find_value(value_name) is None:
                issues.append(Issue(ERROR, f"{module.name}.exports", f"Unknown exported value {value_name!r}"))
    for module in project.modules:
        if not _is_identifier(module.name, _TYPE_RE):
            issues.append(Issue(ERROR, f"{module.name}.name", "Module name must be an ASN.1 uppercase identifier"))
        if not module.types:
            issues.append(Issue(Severity.WARNING, f"{module.name}.types", "Module has no named types"))
        seen_types: set[str] = set()
        for type_def in module.types:
            if type_def.name in seen_types:
                issues.append(Issue(ERROR, f"{module.name}.{type_def.name}", f"Duplicate type name {type_def.name!r} in module", type_def.id))
            seen_types.add(type_def.name)
        for owner, target in project.external_type_references(module):
            if not owner.allows_export(target.name):
                issues.append(Issue(ERROR, f"{module.name}.imports", f"Type {owner.name}.{target.name} is used but is not exported"))
            if module.find_type(target.name) is not None:
                issues.append(Issue(ERROR, f"{module.name}.imports", f"External type {owner.name}.{target.name} collides with a local type name"))
        for owner, target in project.external_value_references(module):
            if not owner.allows_value_export(target.name):
                issues.append(Issue(ERROR, f"{module.name}.imports", f"Value {owner.name}.{target.name} is used but is not exported"))
            if module.find_value(target.name) is not None:
                issues.append(Issue(ERROR, f"{module.name}.imports", f"External value {owner.name}.{target.name} collides with a local value"))
        for assignment in module.value_assignments:
            for node in assignment.value.walk():
                if node.kind == "REFERENCE" and project.resolve_value_reference(node, module) is None:
                    issues.append(Issue(ERROR, f"{module.name}.{assignment.name}", f"Unknown referenced value {node.value!r}", assignment.id))
        for type_def in module.types:
            if type_def.preserves_raw("asn1"):
                continue
            for node in type_def.root.walk():
                if node.kind == "REFERENCE" and node.reference_name \
                        and project.resolve_reference(node.reference_name, module) is None:
                    issues.append(Issue(ERROR, f"{module.name}.{type_def.name}.{node.name}", f"Unknown referenced type {node.reference_name!r}", node.id))
    # The original detailed validator remains the single source of ACN rules.
    # Qualify references first so its type map includes every module.
    issues.extend(_validate_qualified_fields(project.with_qualified_references()))
    return issues


__all__ = [
    "Severity", "IssueSeverity", "ERROR", "WARNING", "INFO", "Issue", "validate_project",
    "parse_number", "numeric_bounds", "pattern_bit_length", "ceil_log2",
    "size_expression", "effective_length_mode",
]
