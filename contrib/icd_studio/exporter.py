# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""ASN.1/ACN export and approximate static layout estimation.

Generated text is intended as input to asn1scc, not as a competing semantic
implementation.  Layout values are planning estimates for the canvas, not an
ICD and not a guarantee of compiler buffer sizes or fragmentation behavior.
"""

from __future__ import annotations

import copy
import math
import re
from dataclasses import dataclass, field as dc_field
from pathlib import Path
from typing import Any, Iterable, Mapping

try:
    from .model import ACN_ONLY_KINDS, Field, ModuleDefinition, Project, TypeDefinition, demo_project
    from .validation import (
        ERROR, Issue, ceil_log2, effective_length_mode, numeric_bounds,
        parse_number, pattern_bit_length, size_expression, validate_project,
    )
except ImportError:  # pragma: no cover - direct sys.path imports
    from model import ACN_ONLY_KINDS, Field, ModuleDefinition, Project, TypeDefinition, demo_project  # type: ignore
    from validation import (  # type: ignore
        ERROR, Issue, ceil_log2, effective_length_mode, numeric_bounds,
        parse_number, pattern_bit_length, size_expression, validate_project,
    )


class ExportError(ValueError):
    """Raised when safe export is impossible or semantic errors block writing."""

    def __init__(self, message: str, issues: list[Issue] | None = None):
        super().__init__(message)
        self.issues = issues or []


_IDENTIFIER = re.compile(r"^[A-Za-z][A-Za-z0-9]*(?:-[A-Za-z0-9]+)*$")
_FIELD_PATH = re.compile(r"^[a-z][A-Za-z0-9]*(?:-[A-Za-z0-9]+)*(?:\.[a-z][A-Za-z0-9]*(?:-[A-Za-z0-9]+)*)*$")
_SAFE_EXPRESSION = re.compile(r"^[^\r\n\[\]{}<>,;]+$")
_DECLARED = {"ACN_INTEGER": "INTEGER", "ACN_BOOLEAN": "BOOLEAN", "ACN_STRING": "IA5String", "ACN_NULL": "NULL"}


def _text(value: Any, label: str) -> str:
    if not isinstance(value, str):
        raise ExportError(f"{label} must be a string")
    if "\n" in value or "\r" in value:
        raise ExportError(f"{label} contains a line break")
    return value


def _identifier(value: Any, label: str) -> str:
    text = _text(value, label)
    if not _IDENTIFIER.fullmatch(text):
        raise ExportError(f"Unsafe {label}: {text!r}")
    return text


def _comment(value: Any, label: str = "comment") -> str:
    """Make a comment single-line and prevent comment delimiter injection."""
    text = _text(value or "", label)
    text = "".join(c if ord(c) >= 32 and c != "\x7f" else " " for c in text)
    return text.replace("--", "- -").replace("*/", "* /").strip()


def _unit(value: Any) -> str:
    text = _text(value or "", "unit").strip()
    if "--" in text or "{" in text or "}" in text:
        raise ExportError("unit contains unsafe comment delimiters")
    return text


def _expression(value: Any, label: str) -> str:
    text = _text(value, label).strip()
    if not text or not _SAFE_EXPRESSION.fullmatch(text):
        raise ExportError(f"Unsafe or empty {label}")
    return text


def _range(field: Field) -> str:
    minimum, maximum = field.get_min().strip(), field.get_max().strip()
    if not minimum and not maximum:
        return ""
    low = minimum or "MIN"
    high = maximum or "MAX"
    if minimum and maximum and minimum == maximum:
        return minimum
    return f"{low}..{high}"


def _size_constraint(field: Field) -> str:
    value = _range(field)
    return f" (SIZE({value}))" if value else ""


def _alphabet(field: Field) -> str:
    alphabet = _text(str(field.get("alphabet", "") or ""), "alphabet")
    if not alphabet:
        return ""
    # The UI property is plain alphabet text.  ASN.1 escapes a quote by doubling.
    return f' (FROM("{alphabet.replace(chr(34), chr(34) * 2)}"))'


def _asn1_type(field: Field, anonymous: bool = False, level: int = 0) -> str:
    kind = field.kind
    if kind == "REFERENCE":
        return _identifier(field.reference_name, "referenced type") if "." not in field.reference_name else ".".join(_identifier(p, "referenced type") for p in field.reference_name.split("."))
    if kind in ("INTEGER", "REAL", "BOOLEAN", "NULL"):
        base = kind
        if kind in ("INTEGER", "REAL"):
            value = _range(field)
            if value:
                base += f" ({value})"
        return base
    if kind == "ENUMERATED":
        values = field.get("enum_values", [])
        if not isinstance(values, list):
            raise ExportError("enum_values must be a list")
        items: list[str] = []
        for item in values:
            if not isinstance(item, Mapping):
                raise ExportError("enum value must be an object")
            name = _identifier(item.get("name"), "enumerant name")
            value = item.get("value")
            if isinstance(value, bool) or not isinstance(value, int):
                raise ExportError(f"Enumerant {name} needs an integer value")
            items.append(f"{name}({value})")
        return "ENUMERATED { " + ", ".join(items) + " }"
    if kind in ("IA5String", "NumericString"):
        return kind + _size_constraint(field) + _alphabet(field)
    if kind == "OCTET_STRING":
        return "OCTET STRING" + _size_constraint(field)
    if kind == "BIT_STRING":
        return "BIT STRING" + _size_constraint(field)
    if kind == "SEQUENCE_OF":
        if len(field.children) != 1:
            raise ExportError(f"{field.name or 'SEQUENCE_OF'} needs exactly one element child")
        return f"SEQUENCE{_size_constraint(field)} OF {_asn1_type(field.children[0], anonymous=True, level=level)}"
    if kind in ("SEQUENCE", "CHOICE"):
        return kind + " " + _asn1_children(field, level)
    if kind in ACN_ONLY_KINDS:
        raise ExportError("ACN-only fields must not appear in ASN.1")
    raise ExportError(f"Unsupported ASN.1 field kind {kind}")


def _asn1_children(field: Field, level: int = 0) -> str:
    """Render braces with children one level in and the owner's brace aligned.

    ``level`` is the indentation of the field name that owns this container.
    Nested types receive the child level, so every subsequent line—including
    closing braces, comments, units and OPTIONAL markers—stays aligned.
    """
    child_prefix = " " * ((level + 1) * 4)
    owner_prefix = " " * (level * 4)
    lines = ["{"]
    children = [child for child in field.children if not child.acn_only and child.kind not in ACN_ONLY_KINDS]
    for index, child in enumerate(children):
        comment = _comment(child.comment)
        if comment:
            lines.append(f"{child_prefix}-- {comment}")
        name = _identifier(child.name, "field name")
        suffix = "" if index == len(children) - 1 else ","
        unit = _unit(child.unit)
        unit_text = f" --{{ {unit} }}--" if unit else ""
        optional = " OPTIONAL" if child.optional else ""
        rendered = _asn1_type(child, level=level + 1)
        rendered_lines = rendered.splitlines()
        lines.append(f"{child_prefix}{name} {rendered_lines[0]}{unit_text}{optional}{suffix}")
        # Suffix belongs on the final line of a multi-line nested type.
        if len(rendered_lines) > 1:
            lines[-1] = f"{child_prefix}{name} {rendered_lines[0]}"
            lines.extend(rendered_lines[1:])
            lines[-1] += f"{unit_text}{optional}{suffix}"
    lines.append(f"{owner_prefix}}}")
    return "\n".join(lines)


def _indent(text: str, spaces: int) -> str:
    prefix = " " * spaces
    return "\n".join(prefix + line if line else line for line in text.splitlines())


def _module(project: Project, module: ModuleDefinition | str | None = None) -> ModuleDefinition:
    if module is None:
        result = project.current_module
    elif isinstance(module, ModuleDefinition):
        result = module
    else:
        result = project.find_module(module)
    if result is None:
        raise ExportError(f"Unknown module {module!r}")
    return result


def _module_view(project: Project, module: ModuleDefinition, *, acn: bool = False) -> Project:
    """Isolate a module and map external type identity to generated syntax.

    ASN.1 IMPORTS introduces an unqualified local name. ACN keeps module
    qualification for named parameter types where required by its grammar;
    existing local names remain unchanged.
    """
    view = Project(modules=[copy.deepcopy(module)])
    for type_def in view.types:
        for node in type_def.root.walk():
            if not acn and node.kind == "REFERENCE" and "." in node.reference_name:
                # ASN.1 IMPORTS brings the type into the local namespace.
                node.reference_name = node.reference_name.rsplit(".", 1)[1]
    return view


def _import_rules(project: Project, module: ModuleDefinition) -> list[dict[str, Any]]:
    # Merge duplicate source-module rules so generated ASN.1 never contains
    # repeated imported type names or repeated FROM clauses.
    rules: list[dict[str, Any]] = []
    by_name: dict[str, dict[str, Any]] = {}
    for source_rule in module.imports:
        module_name = str(source_rule.get("module", ""))
        rule = by_name.get(module_name)
        if rule is None:
            rule = {"module": module_name, "types": []}
            rules.append(rule)
            by_name[module_name] = rule
        for type_name in source_rule.get("types", []):
            if type_name not in rule["types"]:
                rule["types"].append(type_name)
        rule.setdefault("values", [])
        for value_name in source_rule.get("values", []):
            if value_name not in rule["values"]:
                rule["values"].append(value_name)
    for owner, target in project.external_type_references(module):
        module_name, type_name = owner.name, target.name
        rule = by_name.get(module_name)
        if rule is None:
            rule = {"module": module_name, "types": []}
            rules.append(rule)
            by_name[module_name] = rule
        if type_name not in rule["types"]:
            rule["types"].append(type_name)
    for owner, target in project.external_value_references(module):
        module_name, value_name = owner.name, target.name
        rule = by_name.get(module_name)
        if rule is None:
            rule = {"module": module_name, "types": [], "values": []}
            rules.append(rule)
            by_name[module_name] = rule
        rule.setdefault("values", [])
        if value_name not in rule["values"]:
            rule["values"].append(value_name)
    return rules


def _module_clauses(project: Project, module: ModuleDefinition) -> str:
    lines: list[str] = []
    # Preserve legacy single-module output byte-for-byte unless customized.
    if len(project.modules) > 1 or module.exports != ["ALL"] or module.value_exports:
        if "ALL" in module.exports or "ALL" in module.value_exports:
            lines.append("EXPORTS ALL;")
        else:
            names = [_identifier(name, "exported type or value") for name in (
                list(module.exports) + list(module.value_exports)
            )]
            if names:
                lines.append(f"EXPORTS {', '.join(names)};")
    rules = _import_rules(project, module)
    if rules:
        groups = []
        for rule in rules:
            module_name = _identifier(rule.get("module"), "imported module")
            names = [_identifier(name, "imported type or value") for name in (
                list(rule.get("types", [])) + list(rule.get("values", []))
            )]
            if names:
                groups.append(f"    {', '.join(names)} FROM {module_name}")
        if groups:
            lines.append("IMPORTS\n" + "\n".join(groups) + ";")
    return "\n".join(lines)


def _generated_asn1_assignment(type_def: TypeDefinition) -> str:
    name = _identifier(type_def.name, "type name")
    comment = _comment(type_def.comment, "type comment")
    root_comment = _comment(type_def.root.comment)
    prefix = f"-- {comment}\n" if comment else ""
    if root_comment and root_comment != comment:
        prefix += f"-- {root_comment}\n"
    return prefix + f"{name} ::= {_asn1_type(type_def.root)}"


def export_module_asn1(project: Project, module: ModuleDefinition | str | None = None) -> str:
    """Export ASN.1, retaining untouched compiler input assignment by assignment."""
    if not isinstance(project, Project):
        raise ExportError("export_module_asn1 expects a Project")
    selected = _module(project, module)
    if selected.preserves_raw_module("asn1"):
        return selected.raw_asn1_module
    view = _module_view(project, selected, acn=False)
    view_types = {item.id: item for item in view.types}
    assignments: list[str] = []
    for kind, item, _entry in selected.ordered_assignments():
        if kind == "type":
            if item.preserves_raw("asn1"):
                text = item.raw_asn1.strip()
            else:
                text = _generated_asn1_assignment(view_types[item.id])
        elif kind == "value":
            text = item.to_asn1()
            if item.structured_edit and item.comment:
                text = f"-- {_comment(item.comment)}\n{text}"
        else:
            text = item.asn1_text.strip()
        if text:
            assignments.append(text)
    clauses = _module_clauses(project, selected)
    header = f"{_identifier(selected.name, 'module name')} DEFINITIONS AUTOMATIC TAGS ::= BEGIN"
    if clauses:
        header += "\n" + clauses
    return f"{header}\n\n" + "\n\n".join(assignments) + "\n\nEND\n"


def export_asn1(project: Project) -> str:
    """Export the active module; use export_modules for every project file."""
    return export_module_asn1(project, project.current_module)


def _prop_encoding(field: Field) -> str:
    encoding = _text(field.get_encoding(), "encoding").strip()
    if not encoding:
        return ""
    allowed = {"pos-int", "twos-complement", "ASCII", "BCD", "IEEE754-1985-32", "IEEE754-1985-64"}
    if encoding not in allowed:
        raise ExportError(f"Unsupported ACN encoding {encoding!r}")
    return f"encoding {encoding}"


def _prop_size(field: Field) -> tuple[str, str]:
    """Return (size property, termination pattern property)."""
    kind = field.kind
    encoding = field.get_encoding()
    if kind in ("INTEGER", "REAL", "ACN_INTEGER", "ENUMERATED"):
        size = field.get_size().strip()
        if encoding.startswith("IEEE754"):
            return "", ""
        if not size:
            return "", ""
        if size in ("null-terminated", "deduced"):
            pattern = str(field.get("termination_pattern", "") or "'00'H")
            return f"size {size}", f"termination-pattern {_pattern(pattern)}" if size == "null-terminated" else ""
        return f"size {_expression(size, 'size')}", ""
    if kind not in ("IA5String", "NumericString", "ACN_STRING", "OCTET_STRING", "BIT_STRING", "SEQUENCE_OF"):
        return "", ""
    mode = effective_length_mode(field)
    size = size_expression(field).strip()
    if mode == "external":
        return f"size {_expression(size, 'external size')}", ""
    if mode == "null_terminated":
        default = "'00'H" if kind in ("IA5String", "NumericString", "ACN_STRING") else ""
        pattern = str(field.get("termination_pattern", "") or default)
        if not pattern:
            raise ExportError(f"{field.name or kind} null termination requires a pattern")
        return "size null-terminated", f"termination-pattern {_pattern(pattern)}"
    if mode == "deduced":
        return "size deduced", ""
    if mode == "fixed" and size:
        return f"size {_expression(size, 'fixed size')}", ""
    return "", ""


def _pattern(value: Any) -> str:
    pattern = _text(value, "pattern").strip()
    if pattern_bit_length(pattern) is None:
        raise ExportError(f"Invalid bit/octet pattern {pattern!r}")
    return pattern


def _acn_properties(field: Field, parent: Field | None = None) -> str:
    kind = field.kind
    props = field.properties
    if props.get("raw_acn_override", False):
        # Imported advanced syntax is preserved until a structured edit clears
        # this flag. Presence of raw_acn_override, not an empty raw string, is
        # what distinguishes an intentional [] from structured properties.
        return "[" + str(props.get("raw_acn_properties", "") or "").strip() + "]"
    properties: list[str] = []

    encoding = _prop_encoding(field)
    relevant_encoding = kind in ("INTEGER", "REAL", "ACN_INTEGER", "ENUMERATED", "IA5String", "NumericString", "ACN_STRING")
    if encoding and relevant_encoding:
        properties.append(encoding)
    size, termination = _prop_size(field)
    if size:
        properties.append(size)
    if termination:
        properties.append(termination)

    if kind in ("NULL", "ACN_NULL"):
        pattern = str(props.get("pattern", "") or "")
        if pattern:
            properties.append(f"pattern {_pattern(pattern)}")
    if kind in ("BOOLEAN", "ACN_BOOLEAN"):
        for key, token in (("true_value", "true-value"), ("false_value", "false-value")):
            pattern = str(props.get(key, "") or "")
            if pattern:
                literal = _pattern(pattern)
                if not literal.endswith("'B"):
                    raise ExportError(f"{token} requires a binary literal")
                properties.append(f"{token} {literal}")

    endian = str(props.get("endianness", "big") or "big")
    if endian not in ("big", "little"):
        raise ExportError("endianness must be big or little")
    numeric = kind in ("INTEGER", "REAL", "ACN_INTEGER", "ENUMERATED")
    size_number = parse_number(field.get_size(), True)
    if numeric and field.get_encoding() and (endian == "little" or size_number in (16, 32, 64) or field.get_encoding().startswith("IEEE754")):
        properties.append(f"endianness {endian}")
    if kind == "ENUMERATED" and props.get("encode_values", False):
        properties.append("encode-values")
    mapping = str(props.get("mapping_function", "") or "")
    if mapping and numeric and kind != "REAL":
        properties.append(f"mapping-function {_expression(mapping, 'mapping function')}")
    align = field.get_alignment()
    if align != "none":
        if align not in ("byte", "word", "dword"):
            raise ExportError(f"Invalid alignment {align!r}")
        properties.append(f"align-to-next {align}")
    present = str(props.get("present_when", "") or "")
    condition = str(props.get("condition", "") or "")
    present = present or condition
    if present:
        properties.append(f"present-when {_expression(present, 'present-when expression')}")
    determinant = str(props.get("determinant", "") or "")
    if determinant:
        properties.append(f"determinant {_expression(determinant, 'determinant')}")
    post = str(props.get("post_encoding", "") or "")
    if post and kind == "SEQUENCE":
        properties.append(f"post-encoding-function {_expression(post, 'post encoding function')}")
    pre = str(props.get("pre_decoding", "") or "")
    if pre and kind == "SEQUENCE":
        properties.append(f"post-decoding-validator {_expression(pre, 'pre decoding function')}")
    if props.get("save_position", False):
        if not (kind == "ACN_NULL" or (kind == "NULL" and field.acn_only)):
            raise ExportError("save-position is supported only on ACN-inserted NULL fields")
        properties.append("save-position")
    return "[" + ", ".join(properties) + "]"


def _parameters(type_def: TypeDefinition) -> str:
    if not type_def.parameters:
        return ""
    params: list[str] = []
    for param in type_def.parameters:
        if not isinstance(param, Mapping):
            raise ExportError("ACN parameter must be an object")
        type_name = _text(param.get("type_name"), "parameter type")
        name = _identifier(param.get("name"), "parameter name")
        if not all(_IDENTIFIER.fullmatch(part) for part in type_name.split(".")):
            raise ExportError(f"Unsafe ACN parameter type {type_name!r}")
        params.append(f"{type_name}:{name}")
    return " <" + ", ".join(params) + ">"


def _element_arguments(field: Field, element: Field | None = None) -> str:
    values = field.element_arguments
    args = ", ".join(_expression(arg, "element argument") for arg in values)
    return f"<{args}> " if args else ""


def _acn_node(field: Field, parent: Field | None = None, anonymous: bool = False, level: int = 0) -> str:
    indent = " " * (level * 4)
    props = _acn_properties(field, parent)
    if anonymous:
        prefix = _element_arguments(parent, field) if parent is not None else ""
    elif field.kind == "REFERENCE" and not field.acn_only:
        name = _identifier(field.name, "field name")
        args = ", ".join(_expression(arg, "reference argument") for arg in field.arguments)
        prefix = f"{name}{' <' + args + '>' if field.arguments else ''} "
    elif field.kind in ACN_ONLY_KINDS or field.acn_only:
        name = _identifier(field.name, "ACN field name")
        declared_value = field.declared_type or field.reference_name or _DECLARED.get(field.kind, "")
        # IMPORTS introduces the bare type name into the current ACN module.
        declared_value = declared_value.rsplit(".", 1)[-1]
        declared = ".".join(_identifier(part, "ACN declared type") for part in declared_value.split("."))
        prefix = f"{name} {declared} "
    else:
        name = _identifier(field.name, "field name")
        prefix = f"{name} "
    first = f"{indent}{prefix}{props}"
    raw_block = str(field.get("raw_acn_block", "") or "").strip()
    if raw_block and field.get("raw_acn_override", False):
        return first + " {\n" + raw_block + "\n" + indent + "}"
    if field.kind == "ENUMERATED":
        overrides = field.get("enum_acn_values", {})
        if overrides:
            if not isinstance(overrides, Mapping):
                raise ExportError("enum_acn_values must be an object keyed by enumerant name")
            known = {item.get("name") for item in field.get_enum_values() if isinstance(item, Mapping)}
            unknown = set(overrides) - known
            if unknown:
                raise ExportError(f"ACN values reference unknown enumerants: {sorted(unknown)}")
            children = []
            for item in field.get_enum_values():
                enum_name = _identifier(item["name"], "enumerant name")
                if enum_name not in overrides:
                    continue
                value = overrides[enum_name]
                if isinstance(value, bool) or not isinstance(value, int):
                    raise ExportError(f"ACN value for {enum_name} must be an integer")
                children.append(f"{' ' * ((level + 1) * 4)}{enum_name}[{value}]")
            return first + " {\n" + ",\n".join(children) + "\n" + indent + "}"
        return first
    if field.kind == "REFERENCE" or field.kind in ACN_ONLY_KINDS or not field.children:
        return first
    if field.kind == "SEQUENCE_OF":
        if len(field.children) != 1:
            raise ExportError("SEQUENCE_OF needs exactly one child")
        element = _acn_node(field.children[0], field, anonymous=True, level=level + 1)
        return first + " {\n" + element + "\n" + indent + "}"
    if field.kind not in ("SEQUENCE", "CHOICE"):
        raise ExportError(f"Children are not valid on {field.kind}")
    children = [_acn_node(child, field, level=level + 1) for child in field.children]
    if not children:
        return first + " {}"
    return first + " {\n" + ",\n".join(children) + "\n" + indent + "}"


def _generated_acn_assignment(type_def: TypeDefinition) -> str:
    name = _identifier(type_def.name, "type name")
    root = type_def.root
    props = _acn_properties(root)
    first = f"{name}{_parameters(type_def)} {props}"
    if root.kind == "SEQUENCE_OF":
        if len(root.children) != 1:
            raise ExportError("SEQUENCE_OF needs exactly one child")
        element = _acn_node(root.children[0], root, anonymous=True, level=1)
        return first + " {\n" + element + "\n}"
    if root.kind in ("SEQUENCE", "CHOICE") and root.children:
        children = [_acn_node(child, root, level=1) for child in root.children]
        return first + " {\n" + ",\n".join(children) + "\n}"
    if root.kind in ("SEQUENCE", "CHOICE"):
        return first + " {}"
    if root.kind == "ENUMERATED":
        assignment = _acn_node(root, anonymous=True, level=0)
        return name + _parameters(type_def) + " " + assignment.lstrip()
    if root.kind == "RAW":
        raise ExportError(f"RAW type {name} requires its retained ACN assignment")
    return first


def export_module_acn(project: Project, module: ModuleDefinition | str | None = None) -> str:
    """Export ACN, retaining untouched compiler input assignment by assignment."""
    if not isinstance(project, Project):
        raise ExportError("export_module_acn expects a Project")
    selected = _module(project, module)
    if selected.preserves_raw_module("acn"):
        return selected.raw_acn_module
    view = _module_view(project, selected, acn=True)
    view_types = {item.id: item for item in view.types}
    assignments: list[str] = []
    for kind, item, _entry in selected.ordered_acn_assignments():
        if kind == "type":
            if item.root.kind == "RAW" and not item.raw_acn.strip():
                continue  # ASN.1-only advanced type has no ACN assignment.
            text = item.raw_acn.strip() if item.preserves_raw("acn") \
                else _generated_acn_assignment(view_types[item.id])
        else:
            text = item.acn_text.strip()
        if text:
            assignments.append(text)
    module_name = _identifier(selected.name, "module name")
    return f"{module_name} DEFINITIONS ::= BEGIN\n\n" + "\n\n".join(assignments) + "\n\nEND\n"


def export_acn(project: Project) -> str:
    """Export the active ACN module; use export_modules for every file."""
    return export_module_acn(project, project.current_module)


def export_modules(project: Project) -> list[dict[str, str]]:
    """Return every module's generated source and safe output filenames."""
    if not isinstance(project, Project):
        raise ExportError("export_modules expects a Project")
    rendered = []
    filenames: set[str] = set()
    for module in project.modules:
        asn1_name, acn_name = module.output_filenames()
        for filename, suffix in ((asn1_name, ".asn1"), (acn_name, ".acn")):
            valid_suffixes = (".asn1", ".asn") if suffix == ".asn1" else (suffix,)
            if Path(filename).name != filename or Path(filename).suffix.lower() not in valid_suffixes \
                    or filename in filenames:
                raise ExportError(f"Unsafe or duplicate {suffix} filename for {module.name}: {filename!r}")
            filenames.add(filename)
        rendered.append({
            "id": module.id, "name": module.name,
            "asn1": export_module_asn1(project, module),
            "acn": export_module_acn(project, module),
            "asn1_filename": asn1_name, "acn_filename": acn_name,
        })
    return rendered


def export_all(project: Project, directory: str | Path) -> list[tuple[Path, Path]]:
    """Validate and write every module to its own ASN.1/ACN file pair."""
    issues = validate_project(project)
    errors = [issue for issue in issues if issue.severity == ERROR]
    if errors:
        raise ExportError("Project has validation errors; files were not written", issues)
    rendered = export_modules(project)
    target = Path(directory)
    target.mkdir(parents=True, exist_ok=True)
    paths = []
    for item in rendered:
        asn1_path = target / item["asn1_filename"]
        acn_path = target / item["acn_filename"]
        asn1_path.write_text(item["asn1"], encoding="utf-8", newline="\n")
        acn_path.write_text(item["acn"], encoding="utf-8", newline="\n")
        paths.append((asn1_path, acn_path))
    return paths


def export_pair(project: Project, directory: str | Path) -> tuple[Path, Path]:
    """Validate and write ``<module>.asn1`` and ``<module>.acn`` atomically enough
    for editor use (both are rendered before either file is opened).
    """
    issues = validate_project(project)
    errors = [issue for issue in issues if issue.severity == ERROR]
    if errors:
        raise ExportError("Project has validation errors; files were not written", issues)
    asn1 = export_asn1(project)
    acn = export_acn(project)
    target = Path(directory)
    target.mkdir(parents=True, exist_ok=True)
    module = _identifier(project.module_name, "module name")
    asn1_path, acn_path = target / f"{module}.asn1", target / f"{module}.acn"
    asn1_path.write_text(asn1, encoding="utf-8", newline="\n")
    acn_path.write_text(acn, encoding="utf-8", newline="\n")
    return asn1_path, acn_path


@dataclass
class LayoutNode:
    """One estimated canvas node.  Offsets and sizes are measured in bits.

    ``None`` means not statically computable.  ``variable`` is true for ranges,
    external/deduced lengths, cycles, unknown encodings, and dependent offsets.
    """

    field_id: str
    name: str
    kind: str
    path: str
    min_bits: int | None
    max_bits: int | None
    min_offset: int | None
    max_offset: int | None
    variable: bool = False
    notes: list[str] = dc_field(default_factory=list)
    children: list[LayoutNode] = dc_field(default_factory=list)
    depth: int = 0
    parent_id: str | None = None

    @property
    def offset_min(self) -> int | None:
        return self.min_offset

    @property
    def offset_max(self) -> int | None:
        return self.max_offset

    @property
    def exact(self) -> bool:
        return not self.variable and self.min_bits is not None and self.min_bits == self.max_bits and self.min_offset == self.max_offset

    def to_dict(self) -> dict[str, Any]:
        return {
            "field_id": self.field_id, "name": self.name, "kind": self.kind,
            "path": self.path, "min_bits": self.min_bits, "max_bits": self.max_bits,
            "min_offset": self.min_offset, "max_offset": self.max_offset,
            "offset_min": self.min_offset, "offset_max": self.max_offset,
            "variable": self.variable, "exact": self.exact,
            "notes": list(self.notes), "depth": self.depth, "parent_id": self.parent_id,
            "children": [child.to_dict() for child in self.children],
        }


@dataclass
class LayoutInfo(dict):
    type_id: str
    type_name: str
    root: LayoutNode
    nodes: list[LayoutNode] = dc_field(default_factory=list)
    estimated: bool = True

    def __post_init__(self) -> None:
        # Dict compatibility lets simple UI adapters consume rows/totals while
        # callers can still use the typed attributes above.
        rows: list[dict[str, Any]] = []
        for node in self.nodes:
            row = node.to_dict()
            row.pop("children", None)
            row["offset"] = node.min_offset
            row["constraint"] = ""
            rows.append(row)
        dict.__init__(self, rows=rows, totals={"min_bits": self.min_bits, "max_bits": self.max_bits})

    @property
    def min_bits(self) -> int | None:
        return self.root.min_bits

    @property
    def max_bits(self) -> int | None:
        return self.root.max_bits

    @property
    def total_min_bits(self) -> int | None:
        return self.root.min_bits

    @property
    def total_max_bits(self) -> int | None:
        return self.root.max_bits

    @property
    def variable(self) -> bool:
        return self.root.variable

    @property
    def exact(self) -> bool:
        return self.root.exact

    def to_dict(self) -> dict[str, Any]:
        return {
            "type_id": self.type_id, "type_name": self.type_name,
            "min_bits": self.min_bits, "max_bits": self.max_bits,
            "total_min_bits": self.total_min_bits, "total_max_bits": self.total_max_bits,
            "variable": self.variable, "exact": self.exact, "estimated": True,
            "disclaimer": "Planning estimate only; final asn1scc/compiler ICD validation required",
            "root": self.root.to_dict(), "nodes": [node.to_dict() for node in self.nodes],
        }


def _add(a: int | None, b: int | None) -> int | None:
    return None if a is None or b is None else a + b


def _mul(a: int | None, b: int | None) -> int | None:
    return None if a is None or b is None else a * b


def _range_bits(minimum: int, maximum: int) -> int:
    """Bits for an offset within an inclusive integer range."""
    difference = maximum - minimum
    return 0 if difference <= 0 else difference.bit_length()


def _count_bounds(field: Field) -> tuple[int | None, int | None]:
    minimum, maximum = numeric_bounds(field)
    if minimum is None or maximum is None:
        return None, None
    return int(minimum), int(maximum)


def _pattern_bits(field: Field, key: str = "termination_pattern", default: str = "") -> int:
    value = str(field.get(key, "") or default)
    return pattern_bit_length(value) or 0


def _char_bits(field: Field) -> int:
    if field.get_encoding() == "ASCII":
        return 8
    if field.kind == "NumericString":
        default = 4
        alphabet_size = 10
    else:
        default = 7
        alphabet_size = 128
    alphabet = str(field.get("alphabet", "") or "")
    if alphabet:
        alphabet_size = len(set(alphabet))
    return ceil_log2(max(0, alphabet_size - 1)) if alphabet else default


class _LayoutBuilder:
    def __init__(self, project: Project):
        self.project = project
        qualified = project.with_qualified_references()
        self.types = qualified.type_map()

    def build(self, type_def: TypeDefinition) -> LayoutInfo:
        qualified_name = self.project.qualified_type_name(type_def)
        target = self.types.get(qualified_name)
        if target is None:  # Defensive fallback for externally constructed models.
            target = next(item for item in self.types.values() if item.id == type_def.id)
            qualified_name = self.project.qualified_type_name(target)
        root = self.eval(target.root, 0, 0, qualified_name, (qualified_name,), None)
        nodes = flatten_layout(root)
        return LayoutInfo(type_def.id, type_def.name, root, nodes)

    def eval(self, field: Field, offset_min: int | None, offset_max: int | None, path: str, stack: tuple[str, ...], parent: Field | None) -> LayoutNode:
        align = {"none": 1, "byte": 8, "word": 16, "dword": 32}.get(field.get_alignment(), 1)
        pad_min = (-offset_min) % align if offset_min is not None else None
        pad_max = (-offset_max) % align if offset_max is not None else None
        if pad_min is None:
            pad_min = 0
        if pad_max is None:
            pad_max = align - 1
        optional = field.optional and parent is not None and parent.kind == "SEQUENCE"
        if optional:
            # An absent optional writes neither its alignment padding nor its
            # payload.  Its presence bit belongs to the SEQUENCE-wide mask,
            # which container() accounts for before all ordinary children.
            content_min = offset_min
            content_max = _add(offset_max, pad_max)
            node = self.content(field, content_min, content_max, path, stack, parent)
            node.min_offset, node.max_offset = offset_min, offset_max
            node.min_bits = 0
            node.max_bits = _add(node.max_bits, pad_max)
            node.variable = True
            node.notes.append("optional payload: absent minimum is zero; presence is in the SEQUENCE mask")
            if pad_max:
                node.notes.append(f"alignment padding when present: 0..{pad_max} bits")
            return node
        content_min = _add(offset_min, pad_min)
        content_max = _add(offset_max, pad_max)
        node = self.content(field, content_min, content_max, path, stack, parent)
        node.min_bits = _add(node.min_bits, pad_min)
        node.max_bits = _add(node.max_bits, pad_max)
        if pad_min != pad_max:
            node.variable = True
            node.notes.append(f"alignment padding ranges {pad_min}..{pad_max} bits")
        return node

    def content(self, field: Field, offset_min: int | None, offset_max: int | None, path: str, stack: tuple[str, ...], parent: Field | None) -> LayoutNode:
        base = dict(field_id=field.id, name=field.name, kind=field.kind, path=path, min_offset=offset_min, max_offset=offset_max)
        kind = field.kind
        if kind == "RAW":
            return LayoutNode(**base, min_bits=None, max_bits=None, variable=True,
                              notes=["advanced compiler-backed assignment; no structured bit estimate"])
        if kind == "REFERENCE":
            target = self.types.get(field.reference_name)
            if target is None:
                return LayoutNode(**base, min_bits=None, max_bits=None, variable=True, notes=["unresolved reference"])
            if field.reference_name in stack:
                return LayoutNode(**base, min_bits=None, max_bits=None, variable=True, notes=["reference cycle; layout stopped"])
            target_node = self.eval(target.root, offset_min, offset_max, path, stack + (field.reference_name,), parent)
            target_node.field_id = field.id
            target_node.name = field.name
            target_node.kind = "REFERENCE"
            target_node.path = path
            target_node.notes.insert(0, f"resolved {field.reference_name}; site overrides may alter estimate")
            return target_node
        if kind in ("SEQUENCE", "CHOICE"):
            return self.container(field, offset_min, offset_max, path, stack, parent, base)
        if kind == "SEQUENCE_OF":
            return self.sequence_of(field, offset_min, offset_max, path, stack, base)
        if kind in ("IA5String", "NumericString", "ACN_STRING", "OCTET_STRING", "BIT_STRING"):
            return self.sizeable(field, offset_min, offset_max, base)
        return self.primitive(field, base)

    def container(self, field: Field, offset_min: int | None, offset_max: int | None, path: str, stack: tuple[str, ...], parent: Field | None, base: dict[str, Any]) -> LayoutNode:
        notes: list[str] = []
        variable = offset_min != offset_max
        if field.kind == "CHOICE":
            children = [self.eval(child, offset_min, offset_max, f"{path}.{child.name or index}", stack, field) for index, child in enumerate(field.children)]
            for child in children:
                variable = variable or child.variable
            external = bool(field.get("determinant")) or any(child.get("present_when") or child.get("condition") for child in field.children)
            index_bits = 0 if external else ceil_log2(max(0, len(children) - 1))
            if external:
                notes.append("external/present-when CHOICE selection: no index overhead")
            known_min = [c.min_bits for c in children if c.min_bits is not None]
            known_max = [c.max_bits for c in children if c.max_bits is not None]
            min_child = min(known_min) if len(known_min) == len(children) and children else 0
            min_bits = _add(index_bits, min_child) if len(known_min) == len(children) else None
            max_bits = _add(index_bits, max(known_max)) if len(known_max) == len(children) and children else None
            # Child offsets include the index where it is present.  Re-evaluate
            # the model fields, not the LayoutNode objects computed above.
            if index_bits:
                children = [
                    self.eval(child, _add(offset_min, index_bits), _add(offset_max, index_bits),
                              f"{path}.{child.name or index}", stack, field)
                    for index, child in enumerate(field.children)
                ]
            return LayoutNode(**base, min_bits=min_bits, max_bits=max_bits, variable=variable or min_bits != max_bits, notes=notes, children=children)

        masked = [
            child for child in field.children
            if child.optional and not child.acn_only
            and not (child.get("present_when") or child.get("condition"))
        ]
        presence_bits = len(masked)
        if presence_bits:
            names = ", ".join(child.name for child in masked)
            notes.append(f"Presence Mask: {presence_bits} bit(s) before children ({names})")
        children: list[LayoutNode] = []
        running_min = _add(offset_min, presence_bits)
        running_max = _add(offset_max, presence_bits)
        content_min_bits = presence_bits
        content_max_bits = presence_bits
        for index, child in enumerate(field.children):
            child_path = f"{path}.{child.name or index}"
            node = self.eval(child, running_min, running_max, child_path, stack, field)
            children.append(node)
            variable = variable or node.variable
            content_min_bits = _add(content_min_bits, node.min_bits)  # type: ignore[assignment]
            content_max_bits = _add(content_max_bits, node.max_bits)  # type: ignore[assignment]
            running_min = _add(running_min, node.min_bits)
            running_max = _add(running_max, node.max_bits)
        min_bits = content_min_bits
        max_bits = content_max_bits
        return LayoutNode(**base, min_bits=min_bits, max_bits=max_bits, variable=variable or min_bits != max_bits, notes=notes, children=children)

    def sequence_of(self, field: Field, offset_min: int | None, offset_max: int | None, path: str, stack: tuple[str, ...], base: dict[str, Any]) -> LayoutNode:
        if len(field.children) != 1:
            return LayoutNode(**base, min_bits=None, max_bits=None, variable=True, notes=["SEQUENCE_OF needs one element"])
        minimum, maximum = _count_bounds(field)
        mode = effective_length_mode(field)
        overhead = 0
        notes: list[str] = []
        if mode == "embedded" and minimum is not None and maximum is not None and minimum != maximum:
            overhead = ceil_log2(maximum - minimum)
            notes.append(f"embedded length determinant estimate: {overhead} bits")
        elif mode == "null_terminated":
            overhead = _pattern_bits(field)
            notes.append("termination pattern counted once")
        elif mode in ("external", "deduced"):
            notes.append(f"{mode} length: no length overhead; actual count is dynamic")
        element_offset_min = _add(offset_min, overhead)
        element_offset_max = _add(offset_max, overhead)
        element_path = base["path"] + ".element"
        # The element is never an OPTIONAL member of a SEQUENCE mask, so it must
        # contribute its full width to the minimum.  Passing the container as
        # parent would let eval() zero it when it carries a stray ``optional``
        # flag; evaluate it standalone and keep only the site's offset.
        element = self.eval(field.children[0], element_offset_min, element_offset_max, element_path, stack, None)
        element.min_offset, element.max_offset = element_offset_min, element_offset_max
        min_bits = _add(overhead, _mul(minimum, element.min_bits))
        max_bits = _add(overhead, _mul(maximum, element.max_bits))
        variable = element.variable or minimum != maximum or mode in ("external", "deduced", "null_terminated") or min_bits != max_bits
        return LayoutNode(**base, min_bits=min_bits, max_bits=max_bits, variable=variable, notes=notes, children=[element])

    def sizeable(self, field: Field, offset_min: int | None, offset_max: int | None, base: dict[str, Any]) -> LayoutNode:
        minimum, maximum = _count_bounds(field)
        unit = _char_bits(field) if field.kind in ("IA5String", "NumericString", "ACN_STRING") else 8 if field.kind == "OCTET_STRING" else 1
        mode = effective_length_mode(field)
        overhead = 0
        notes: list[str] = []
        if mode == "embedded" and minimum is not None and maximum is not None and minimum != maximum:
            overhead = ceil_log2(maximum - minimum)
            notes.append(f"embedded length determinant estimate: {overhead} bits")
        elif mode == "null_terminated":
            overhead = _pattern_bits(field)
            notes.append(f"terminator: {overhead} bits")
        elif mode in ("external", "deduced"):
            notes.append(f"{mode} length: no length overhead; actual length is dynamic")
        min_bits = _add(overhead, _mul(minimum, unit))
        max_bits = _add(overhead, _mul(maximum, unit))
        variable = minimum != maximum or mode in ("external", "deduced", "null_terminated") or min_bits != max_bits or minimum is None
        return LayoutNode(**base, min_bits=min_bits, max_bits=max_bits, variable=variable, notes=notes)

    def primitive(self, field: Field, base: dict[str, Any]) -> LayoutNode:
        kind = field.kind
        encoding = field.get_encoding()
        notes: list[str] = []
        variable = False
        minimum_count, maximum_count = _count_bounds(field)
        size = parse_number(field.get_size(), True)
        fixed: int | None = None
        if kind in ("INTEGER", "ACN_INTEGER", "ENUMERATED", "REAL"):
            if encoding in ("pos-int", "twos-complement", "ASCII", "BCD") and size is not None:
                fixed = int(size)
            elif encoding in ("IEEE754-1985-32", "IEEE754-1985-64"):
                fixed = 32 if encoding.endswith("32") else 64
            elif encoding in ("ASCII", "BCD") and field.get_size() == "null-terminated":
                pattern = _pattern_bits(field, default="'00'H")
                unit = 8 if encoding == "ASCII" else 4
                if maximum_count is not None:
                    digits = len(str(abs(maximum_count))) + (1 if minimum_count is not None and minimum_count < 0 else 0)
                    return LayoutNode(**base, min_bits=pattern, max_bits=pattern + digits * unit, variable=True, notes=["null-terminated numeric estimate"])
                return LayoutNode(**base, min_bits=pattern, max_bits=None, variable=True, notes=["null-terminated numeric estimate"])
            elif kind == "ENUMERATED":
                values = field.get("enum_values", [])
                numbers = [item.get("value") for item in values if isinstance(item, Mapping) and isinstance(item.get("value"), int) and not isinstance(item.get("value"), bool)]
                overrides = field.get("enum_acn_values", {})
                if isinstance(overrides, Mapping):
                    numbers = [overrides.get(item.get("name"), item.get("value")) for item in values if isinstance(item, Mapping)]
                    numbers = [value for value in numbers if isinstance(value, int) and not isinstance(value, bool)]
                if field.get("encode_values", False) and numbers:
                    fixed = ceil_log2(max(numbers) - min(numbers))
                    notes.append("encode-values default width derived from enumerant range")
                else:
                    fixed = ceil_log2(max(0, len(numbers) - 1))
                    notes.append("default ENUMERATED index width")
            elif kind == "REAL":
                return LayoutNode(**base, min_bits=8, max_bits=None, variable=True, notes=["default REAL/uPER width is variable"])
            elif minimum_count is not None and maximum_count is not None:
                fixed = _range_bits(minimum_count, maximum_count)
                notes.append("default constrained INTEGER/uPER width")
            else:
                return LayoutNode(**base, min_bits=0, max_bits=None, variable=True, notes=["unbounded or named INTEGER range"])
        elif kind in ("BOOLEAN", "ACN_BOOLEAN"):
            fixed = max(_pattern_bits(field, "true_value"), _pattern_bits(field, "false_value"), 1)
        elif kind in ("NULL", "ACN_NULL"):
            fixed = _pattern_bits(field, "pattern")
        if fixed is None:
            return LayoutNode(**base, min_bits=None, max_bits=None, variable=True, notes=["encoding width is not statically computable"])
        return LayoutNode(**base, min_bits=fixed, max_bits=fixed, variable=variable, notes=notes)


def estimate_layout(type_def: TypeDefinition | Project, project: Project | TypeDefinition | None = None) -> LayoutInfo | dict[str, Any]:
    """Estimate one named type recursively, with reference cycle protection.

    The canonical call is ``estimate_layout(type_def, project)``.  For compatibility
    with early UI adapters, ``estimate_layout(project, type_def)`` is also accepted.
    ``estimate_layout(project)`` returns a dict with combined rows and totals for
    all named types; new code should request one type explicitly.
    """
    if isinstance(type_def, Project):
        actual_project = type_def
        if isinstance(project, TypeDefinition):
            return _LayoutBuilder(actual_project).build(project)
        if project is not None:
            raise ExportError("estimate_layout(project, type_def) received invalid arguments")
        builder = _LayoutBuilder(actual_project)
        rows: list[dict[str, Any]] = []
        total_min = 0
        total_max = 0
        variable = False
        for definition in actual_project.all_types():
            info = builder.build(definition)
            rows.extend(info["rows"])
            variable = variable or info.variable
            if info.min_bits is None or info.max_bits is None:
                total_min = total_max = None  # type: ignore[assignment]
            elif total_min is not None and total_max is not None:
                total_min += info.min_bits
                total_max += info.max_bits
        return {"rows": rows, "totals": {"min_bits": total_min, "max_bits": total_max}, "variable": variable, "estimated": True}
    if not isinstance(type_def, TypeDefinition) or not isinstance(project, Project):
        raise ExportError("estimate_layout expects (TypeDefinition, Project)")
    return _LayoutBuilder(project).build(type_def)


def flatten_layout(layout: LayoutInfo | LayoutNode) -> list[LayoutNode]:
    """Return shallow node copies in depth-first order for a Qt canvas/table.

    Copies have ``depth`` and ``parent_id`` set and no children; the original
    tree remains available through ``LayoutInfo.root``.
    """
    root = layout.root if isinstance(layout, LayoutInfo) else layout
    result: list[LayoutNode] = []

    def visit(node: LayoutNode, depth: int, parent_id: str | None) -> None:
        flat = LayoutNode(
            field_id=node.field_id, name=node.name, kind=node.kind, path=node.path,
            min_bits=node.min_bits, max_bits=node.max_bits,
            min_offset=node.min_offset, max_offset=node.max_offset,
            variable=node.variable, notes=list(node.notes), children=[],
            depth=depth, parent_id=parent_id,
        )
        result.append(flat)
        for child in node.children:
            visit(child, depth + 1, node.field_id)

    visit(root, 0, None)
    return result


__all__ = [
    "ExportError", "export_asn1", "export_acn", "export_pair",
"ModuleDefinition", "export_module_asn1", "export_module_acn", "export_modules", "export_all",
    "LayoutNode", "LayoutInfo", "estimate_layout", "flatten_layout", "demo_project",
]
