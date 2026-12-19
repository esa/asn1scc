# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Recursive ASN.1 value assignments used by the visual constants editor.

This module is independent of the packet Field model and of PySide6.  Imported
assignments may retain their original raw text because asn1scc's XML normalizes
some lexical forms (REAL, strings, named bits, TIME and references).
"""
from __future__ import annotations

import copy
import re
import uuid
import xml.etree.ElementTree as ET
from dataclasses import dataclass, field as dc_field
from typing import Any, Iterator, Mapping

VALUE_KINDS = (
    "INTEGER", "REAL", "BOOLEAN", "ENUMERATED", "STRING", "BIT_STRING",
    "OCTET_STRING", "NULL", "SEQUENCE", "SEQUENCE_OF", "CHOICE",
    "REFERENCE", "OID", "RELATIVE_OID", "TIME", "RAW",
)
_VALUE_KIND_SET = frozenset(VALUE_KINDS)
_IDENTIFIER = re.compile(r"^[A-Za-z][A-Za-z0-9]*(?:-[A-Za-z0-9]+)*$")


class ValueModelError(ValueError):
    """Malformed value-model or JSON data."""


def new_value_id(prefix: str = "value") -> str:
    safe = re.sub(r"[^A-Za-z0-9_-]", "_", prefix) or "value"
    return f"{safe}_{uuid.uuid4().hex}"


def _string(value: Any, label: str) -> str:
    if not isinstance(value, str):
        raise ValueModelError(f"{label} must be a string")
    return value


@dataclass
class ValueNode:
    """One recursively editable ASN.1 value.

    ``name`` is a SEQUENCE component or CHOICE alternative name.  For a
    REFERENCE, ``value`` is the value-assignment name and ``reference_module``
    optionally qualifies it.  OID/RELATIVE_OID and RAW store source-like text in
    ``value``; structured children are used for SEQUENCE/SEQUENCE_OF/CHOICE.
    """

    kind: str = "INTEGER"
    value: str = ""
    name: str = ""
    children: list["ValueNode"] = dc_field(default_factory=list)
    reference_module: str = ""
    id: str = dc_field(default_factory=new_value_id)

    def __post_init__(self) -> None:
        self.kind = _string(self.kind, "value kind").upper()
        if self.kind not in _VALUE_KIND_SET:
            raise ValueModelError(f"unknown value kind {self.kind!r}")
        self.id = _string(self.id, "value id")
        if not self.id:
            raise ValueModelError("value id must not be empty")
        self.value = _string(self.value, "value text")
        self.name = _string(self.name, "component name")
        self.reference_module = _string(self.reference_module, "reference module")
        self.children = list(self.children)
        if not all(isinstance(child, ValueNode) for child in self.children):
            raise ValueModelError("value children must be ValueNode objects")

    def walk(self) -> Iterator["ValueNode"]:
        yield self
        for child in self.children:
            yield from child.walk()

    def clone(self, new_ids: bool = False) -> "ValueNode":
        result = copy.deepcopy(self)
        if new_ids:
            for node in result.walk():
                node.id = new_value_id("value")
        return result

    copy = clone

    def to_dict(self) -> dict[str, Any]:
        return {
            "id": self.id, "kind": self.kind, "value": self.value,
            "name": self.name, "reference_module": self.reference_module,
            "children": [child.to_dict() for child in self.children],
        }

    @classmethod
    def from_dict(cls, data: Mapping[str, Any]) -> "ValueNode":
        if not isinstance(data, Mapping):
            raise ValueModelError("value node must be an object")
        known = {"id", "kind", "value", "name", "reference_module", "children"}
        if set(data) - known:
            raise ValueModelError(f"unknown value-node keys: {sorted(set(data) - known)}")
        for key in ("id", "kind"):
            if key not in data:
                raise ValueModelError(f"value node is missing {key!r}")
        children = data.get("children", [])
        if not isinstance(children, list):
            raise ValueModelError("value children must be a list")
        try:
            result = cls(
                id=data["id"], kind=data["kind"], value=data.get("value", ""),
                name=data.get("name", ""),
                reference_module=data.get("reference_module", ""),
                children=[cls.from_dict(child) for child in children],
            )
        except (TypeError, ValueError) as exc:
            if isinstance(exc, ValueModelError):
                raise
            raise ValueModelError(f"invalid value node: {exc}") from exc
        ids = [node.id for node in result.walk()]
        if len(ids) != len(set(ids)):
            raise ValueModelError("value tree contains duplicate ids")
        return result


@dataclass
class ValueAssignment:
    """A module-level ASN.1 value assignment (commonly called a constant)."""

    name: str = "value"
    type_name: str = "INTEGER"
    value: ValueNode = dc_field(default_factory=lambda: ValueNode("INTEGER", "0"))
    comment: str = ""
    raw_assignment: str = ""
    raw_value: str = ""
    raw_override: bool = False
    raw_explicit: bool = False
    raw_value_explicit: bool = False
    structured_edit: bool = False
    type_expression: str = ""
    type_edited: bool = False
    id: str = dc_field(default_factory=lambda: new_value_id("constant"))

    def __post_init__(self) -> None:
        self.id = _string(self.id, "constant id")
        self.name = _string(self.name, "constant name")
        self.type_name = _string(self.type_name, "constant type")
        self.comment = _string(self.comment, "constant comment")
        self.raw_assignment = _string(self.raw_assignment, "raw assignment")
        self.raw_value = _string(self.raw_value, "raw value")
        for key in ("raw_override", "raw_explicit", "raw_value_explicit", "structured_edit", "type_edited"):
            if not isinstance(getattr(self, key), bool):
                raise ValueModelError(f"{key} must be boolean")
        self.type_expression = _string(self.type_expression, "constant type expression")
        if not self.id:
            raise ValueModelError("constant id must not be empty")
        if not isinstance(self.value, ValueNode):
            raise ValueModelError("constant value must be a ValueNode")

    def clone(self, new_ids: bool = False) -> "ValueAssignment":
        result = copy.deepcopy(self)
        if new_ids:
            result.id = new_value_id("constant")
            for node in result.value.walk():
                node.id = new_value_id("value")
            result.raw_assignment = ""
            result.raw_value = ""
            result.raw_override = result.raw_explicit = False
            result.raw_value_explicit = False
            result.structured_edit = True
        return result

    copy = clone

    def to_dict(self) -> dict[str, Any]:
        return {
            "id": self.id, "name": self.name, "type_name": self.type_name,
            "value": self.value.to_dict(), "comment": self.comment,
            "raw_assignment": self.raw_assignment,
            "raw_value": self.raw_value,
            "raw_override": self.raw_override,
            "raw_explicit": self.raw_explicit,
            "raw_value_explicit": self.raw_value_explicit,
            "structured_edit": self.structured_edit,
            "type_expression": self.type_expression,
            "type_edited": self.type_edited,
        }

    @classmethod
    def from_dict(cls, data: Mapping[str, Any]) -> "ValueAssignment":
        if not isinstance(data, Mapping):
            raise ValueModelError("constant must be an object")
        known = {"id", "name", "type_name", "value", "comment", "raw_assignment", "raw_value", "raw_override", "raw_explicit", "raw_value_explicit", "structured_edit", "type_expression", "type_edited"}
        if set(data) - known:
            raise ValueModelError(f"unknown constant keys: {sorted(set(data) - known)}")
        for key in ("id", "name", "type_name", "value"):
            if key not in data:
                raise ValueModelError(f"constant is missing {key!r}")
        return cls(
            id=data["id"], name=data["name"], type_name=data["type_name"],
            value=ValueNode.from_dict(data["value"]),
            comment=data.get("comment", ""),
            raw_assignment=data.get("raw_assignment", ""),
            raw_value=data.get("raw_value", ""),
            raw_override=data.get("raw_override", False),
            raw_explicit=data.get("raw_explicit", False),
            raw_value_explicit=data.get("raw_value_explicit", False),
            structured_edit=data.get("structured_edit", False),
            type_expression=data.get("type_expression", ""),
            type_edited=data.get("type_edited", False),
        )

    def to_asn1(self, level: int = 0) -> str:
        if not self.structured_edit and self.raw_assignment.strip():
            # Imported and legacy raw assignments remain lossless until a
            # structured edit explicitly switches this assignment to generated
            # output. raw_explicit is the raw-editor mode.
            return self.raw_assignment.strip()
        if self.raw_value_explicit and self.raw_value.strip():
            value = self.raw_value.strip()
        else:
            value = value_to_asn1(self.value, level)
        type_name = self.type_name if self.type_edited or not self.type_expression else self.type_expression
        return f"{self.name} {type_name} ::= {value}"

    def mark_structured_edit(self, *, type_edited: bool = False) -> None:
        """Regenerate this assignment from its structured value on export."""
        self.structured_edit = True
        self.raw_override = False
        self.raw_explicit = False
        self.raw_value_explicit = False
        self.raw_assignment = ""
        self.raw_value = ""
        if type_edited:
            self.type_edited = True

    def mark_raw_assignment(self, text: str) -> None:
        self.raw_assignment = text
        self.raw_explicit = True
        self.raw_override = True
        self.raw_value_explicit = False
        self.structured_edit = False
        self.type_edited = False

    def mark_raw_value(self, text: str) -> None:
        self.raw_value = text
        self.raw_value_explicit = True
        self.raw_explicit = False
        self.raw_override = False
        self.raw_assignment = ""
        self.structured_edit = True

    def mark_type_edit(self, type_name: str, type_expression: str = "") -> None:
        self.type_name = type_name
        self.type_expression = type_expression
        self.type_edited = True
        self.raw_assignment = ""
        self.raw_value = ""
        self.raw_value_explicit = False
        self.structured_edit = True

    def mark_metadata_edit(self) -> None:
        """Regenerate the header while preserving an imported value expression."""
        self.structured_edit = True
        self.raw_assignment = ""
        self.raw_override = False
        self.raw_explicit = False
        self.raw_value_explicit = bool(self.raw_value.strip())
        self.type_edited = False


def default_value(kind: str) -> ValueNode:
    kind = kind.upper()
    if kind not in _VALUE_KIND_SET:
        raise ValueModelError(f"unknown value kind {kind!r}")
    defaults = {
        "INTEGER": "0", "REAL": "0.0", "BOOLEAN": "TRUE", "ENUMERATED": "value0",
        "STRING": "", "BIT_STRING": "", "OCTET_STRING": "", "NULL": "NULL",
        "REFERENCE": "value", "OID": "1", "RELATIVE_OID": "1",
        "TIME": '"1970-01-01T00:00:00Z"', "RAW": "NULL",
    }
    node = ValueNode(kind=kind, value=defaults.get(kind, ""))
    if kind == "CHOICE":
        node.children = [ValueNode(kind="NULL", value="NULL", name="alternative")]
    return node


def _xml_text(element: ET.Element) -> str:
    return (element.text or "").strip()


def value_from_xml(element: ET.Element, module_name: str = "", raw_text: str = "") -> ValueNode:
    """Convert asn1scc generic-value XML without inlining referenced types."""
    tag = element.tag
    simple = {
        "IntegerValue": "INTEGER", "RealValue": "REAL", "BooleanValue": "BOOLEAN",
        "EnumValue": "ENUMERATED", "StringValue": "STRING",
        "BitStringValue": "BIT_STRING", "OctetStringValue": "OCTET_STRING",
    }
    if tag in simple:
        value = _xml_text(element)
        if tag == "BooleanValue":
            value = "TRUE" if value.lower() == "true" else "FALSE"
        return ValueNode(kind=simple[tag], value=value)
    if tag == "NullValue":
        return ValueNode(kind="NULL", value="NULL")
    if tag == "NamedValue":
        if len(element) != 1:
            raise ValueModelError("NamedValue must contain exactly one value")
        child = value_from_xml(element[0], module_name, raw_text)
        child.name = element.attrib.get("Name", "")
        return child
    if tag in {"SequenceValue", "SequenceOfValue"}:
        kind = "SEQUENCE" if tag == "SequenceValue" else "SEQUENCE_OF"
        return ValueNode(kind=kind, children=[
            value_from_xml(child, module_name, raw_text) for child in element
        ])
    if tag == "ChoiceValue":
        named = [child for child in element if child.tag == "NamedValue"]
        if len(named) != 1 or len(element) != 1:
            raise ValueModelError("ChoiceValue must contain exactly one NamedValue")
        alternative = value_from_xml(named[0], module_name, raw_text)
        return ValueNode(kind="CHOICE", children=[alternative])
    if tag == "ReferenceValue":
        name = element.attrib.get("Name", "")
        reference_module = element.attrib.get("Module", "")
        if reference_module == module_name:
            reference_module = ""
        # The nested value is the compiler-resolved value, not the source
        # expression. Preserve the reference identity instead of inlining it.
        return ValueNode(kind="REFERENCE", value=name, reference_module=reference_module)
    if tag == "ObjectIdentifierValue":
        arcs: list[str] = []
        for component in element:
            if component.tag != "ObjIdComponent":
                continue
            label = component.attrib.get("label", "")
            number = component.attrib.get("IntValue", "")
            ref_module = component.attrib.get("Module", "")
            ref_name = component.attrib.get("TypeAssignment", "")
            reference = f"{ref_module}.{ref_name}" if ref_module else ref_name
            if label and number:
                arcs.append(f"{label}({number})")
            elif label and reference:
                arcs.append(f"{label}({reference})")
            elif number:
                arcs.append(number)
            elif reference:
                arcs.append(reference)
        return ValueNode(kind="OID", value=" ".join(arcs))
    return ValueNode(kind="RAW", value=raw_text or ET.tostring(element, encoding="unicode").strip())


def _quote_string(value: str) -> str:
    return '"' + value.replace('"', '""') + '"'


def value_to_asn1(node: ValueNode, level: int = 0) -> str:
    """Render a ValueNode as ASN.1 value notation."""
    kind = node.kind
    indent = " " * (level * 4)
    child_indent = " " * ((level + 1) * 4)
    if kind == "INTEGER":
        return node.value.strip() or "0"
    if kind == "REAL":
        return node.value.strip() or "0.0"
    if kind == "BOOLEAN":
        value = node.value.strip().upper()
        if value not in {"TRUE", "FALSE"}:
            raise ValueModelError("BOOLEAN value must be TRUE or FALSE")
        return value
    if kind in {"ENUMERATED", "REFERENCE"}:
        # ASN.1 value references use the unqualified name introduced by
        # IMPORTS; ``Module.value`` is not valid ASN.1 value syntax.
        value = node.value.strip()
        if not value:
            raise ValueModelError(f"{kind} value requires a name")
        return value
    if kind == "STRING":
        return _quote_string(node.value)
    if kind == "BIT_STRING":
        bits = re.sub(r"\s+", "", node.value)
        if bits and not re.fullmatch(r"[01]+", bits):
            # Accept an already formatted literal in the raw editor.
            if re.fullmatch(r"'[01\s]+'B", node.value.strip()):
                return node.value.strip()
            raise ValueModelError("BIT STRING value must contain only 0 and 1")
        return f"'{bits}'B"
    if kind == "OCTET_STRING":
        digits = re.sub(r"\s+", "", node.value).upper()
        if digits and not re.fullmatch(r"[0-9A-F]+", digits):
            if re.fullmatch(r"'[0-9A-Fa-f\s]+'H", node.value.strip()):
                return node.value.strip().upper()
            raise ValueModelError("OCTET STRING value must be hexadecimal")
        if len(digits) % 2:
            digits = "0" + digits
        return f"'{digits}'H"
    if kind == "NULL":
        return "NULL"
    if kind in {"OID", "RELATIVE_OID", "TIME", "RAW"}:
        value = node.value.strip()
        if not value:
            raise ValueModelError(f"{kind} value is empty")
        if kind in {"OID", "RELATIVE_OID"} and not (value.startswith("{") and value.endswith("}")):
            return "{ " + value + " }"
        return value
    if kind == "SEQUENCE_OF":
        if not node.children:
            return "{ }"
        rendered = [value_to_asn1(child, level + 1) for child in node.children]
        return "{\n" + ",\n".join(child_indent + item for item in rendered) + "\n" + indent + "}"
    if kind == "SEQUENCE":
        if not node.children:
            return "{ }"
        parts = []
        for child in node.children:
            if not child.name:
                raise ValueModelError("SEQUENCE components require names")
            parts.append(child_indent + child.name + " " + value_to_asn1(child, level + 1))
        return "{\n" + ",\n".join(parts) + "\n" + indent + "}"
    if kind == "CHOICE":
        if len(node.children) != 1 or not node.children[0].name:
            raise ValueModelError("CHOICE requires exactly one named alternative")
        child = node.children[0]
        return f"{child.name} : {value_to_asn1(child, level)}"
    raise ValueModelError(f"unsupported value kind {kind!r}")


def validate_value(node: ValueNode) -> list[str]:
    """Return structural errors; type/semantic checks belong to the compiler."""
    errors: list[str] = []
    ids: set[str] = set()
    for current in node.walk():
        if current.id in ids:
            errors.append(f"duplicate value id {current.id}")
        ids.add(current.id)
        if current.kind not in _VALUE_KIND_SET:
            errors.append(f"unknown value kind {current.kind!r}")
        if current.kind == "CHOICE" and (
            len(current.children) != 1 or not current.children[0].name
        ):
            errors.append("CHOICE requires exactly one named alternative")
        if current.kind == "SEQUENCE" and any(not child.name for child in current.children):
            errors.append("SEQUENCE components require names")
        if current.kind not in {"SEQUENCE", "SEQUENCE_OF", "CHOICE"} and current.children:
            errors.append(f"{current.kind} cannot have child values")
        try:
            value_to_asn1(current)
        except ValueModelError as exc:
            errors.append(str(exc))
    return errors


__all__ = [
    "VALUE_KINDS", "ValueModelError", "ValueNode", "ValueAssignment",
    "new_value_id", "default_value", "value_from_xml", "value_to_asn1", "validate_value",
]
