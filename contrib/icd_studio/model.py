# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Dataclass model for the standalone ASN.1/ACN editor.

The model deliberately has no PySide dependency.  IDs are opaque strings and are
preserved by JSON round trips and :meth:`clone`; use ``clone(new_ids=True)`` when
pasting a subtree into the same document.

This module implements an editor model, not an ASN.1 compiler.  In particular,
free-form ACN expressions are checked for safe, single-line syntax here and must
still be checked by asn1scc before generated code is used.
"""

from __future__ import annotations

import copy
import json
import re
import uuid
from dataclasses import dataclass, field as dc_field
from typing import Any, Iterable, Iterator, Mapping

try:
    from .values import ValueAssignment
except ImportError:  # Direct sys.path execution.
    from values import ValueAssignment

SCHEMA_VERSION = 2
LEGACY_SCHEMA_VERSION = 1
FIELD_KINDS = (
    "INTEGER", "REAL", "BOOLEAN", "ENUMERATED", "IA5String",
    "NumericString", "OCTET_STRING", "BIT_STRING", "NULL", "SEQUENCE",
    "SEQUENCE_OF", "CHOICE", "REFERENCE", "ACN_INTEGER", "ACN_BOOLEAN",
    "ACN_STRING", "ACN_NULL", "RAW",
)
CONTAINER_KINDS = frozenset(("SEQUENCE", "SEQUENCE_OF", "CHOICE"))
SIZEABLE_KINDS = frozenset(("IA5String", "NumericString", "OCTET_STRING", "BIT_STRING", "SEQUENCE_OF"))
ACN_ONLY_KINDS = frozenset(("ACN_INTEGER", "ACN_BOOLEAN", "ACN_STRING", "ACN_NULL"))
LENGTH_MODES = frozenset(("embedded", "fixed", "external", "null_terminated", "deduced"))
ALIGNMENTS = frozenset(("none", "byte", "word", "dword"))
ENCODINGS = frozenset(("", "pos-int", "twos-complement", "ASCII", "BCD", "IEEE754-1985-32", "IEEE754-1985-64"))


class ModelError(ValueError):
    """Raised for malformed JSON/model data (semantic issues use validation.Issue)."""


def new_id(prefix: str = "node") -> str:
    """Return a new opaque, stable identifier."""
    safe_prefix = re.sub(r"[^A-Za-z0-9_-]", "_", prefix) or "node"
    return f"{safe_prefix}_{uuid.uuid4().hex}"


def _enum_default() -> list[dict[str, Any]]:
    return []


def default_properties(kind: str) -> dict[str, Any]:
    """Return fresh property defaults for *kind*.

    ``size`` is the ACN size expression (bits for integer/enum, characters or
    elements for sizeable types).  ``fixed_size`` is accepted as a UI alias for
    a numeric ``size``.  Sizeable types additionally have ``length_mode`` and
    ``external_field``.  Unknown keys are retained by the model for UI plugins.
    """
    canonical = canonical_kind(kind)
    props: dict[str, Any] = {
        "encoding": "",
        "size": "",
        "fixed_size": "",
        "endianness": "big",
        "termination_pattern": "",
        "pattern": "",
        "mapping_function": "",
        "encode_values": False,
        "align": "none",
        "present_when": "",
        "determinant": "",
        "condition": "",
        "min": "",
        "max": "",
        "alphabet": "",
        "enum_values": _enum_default(),
        "enum_acn_values": {},
        "length_mode": "embedded",
        "external_field": "",
        "true_value": "",
        "false_value": "",
        "post_encoding": "",
        "pre_decoding": "",
        "save_position": False,
        "advanced_properties": "",
        "raw_acn_properties": "",
        "raw_acn_block": "",
        "raw_acn_override": False,
    }
    if canonical in ("INTEGER", "ACN_INTEGER"):
        props.update(min="0", max="255")
    elif canonical == "REAL":
        props.update(min="0.0", max="255.0")
    elif canonical in ("IA5String", "NumericString", "ACN_STRING"):
        props.update(min_length=0, max_length=255)
    elif canonical in ("OCTET_STRING", "BIT_STRING", "SEQUENCE_OF"):
        props.update(min_count=0, max_count=255 if canonical != "SEQUENCE_OF" else 16)
    if canonical == "ACN_INTEGER":
        props.update(encoding="pos-int", size="8")
    elif canonical == "ACN_STRING":
        props.update(encoding="ASCII", size="null-terminated", length_mode="null_terminated", termination_pattern="'00'H")
    elif canonical == "ACN_NULL":
        props.update(pattern="'00'H")
    return props


def canonical_kind(kind: str) -> str:
    """Return the spelling used by the public model, or raise ``ModelError``."""
    if not isinstance(kind, str):
        raise ModelError("field kind must be a string")
    aliases = {k.upper(): k for k in FIELD_KINDS}
    aliases.update({"OCTET-STRING": "OCTET_STRING", "BIT-STRING": "BIT_STRING", "SEQUENCE-OF": "SEQUENCE_OF", "IA5STRING": "IA5String", "NUMERICSTRING": "NumericString"})
    try:
        return aliases[kind.upper()]
    except KeyError as exc:
        raise ModelError(f"unknown field kind: {kind!r}") from exc


def create_field(kind: str, name: str = "", **kwargs: Any) -> Field:
    """Create a field with fresh defaults.

    Keyword arguments are dataclass fields (for example ``optional=True`` or
    ``properties={"size": "16"}``).  Supplied properties override defaults.
    """
    canonical = canonical_kind(kind)
    properties = default_properties(canonical)
    supplied = kwargs.pop("properties", None)
    if supplied is not None:
        if not isinstance(supplied, Mapping):
            raise ModelError("properties must be a mapping")
        properties.update(copy.deepcopy(dict(supplied)))
    if canonical in ACN_ONLY_KINDS:
        kwargs.setdefault("acn_only", True)
        kwargs.setdefault("declared_type", {"ACN_INTEGER": "INTEGER", "ACN_BOOLEAN": "BOOLEAN", "ACN_STRING": "IA5String", "ACN_NULL": "NULL"}[canonical])
    return Field(name=name, kind=canonical, properties=properties, **kwargs)


@dataclass
class Field:
    """A node in a type's field tree.

    ``properties`` is intentionally a dictionary for UI flexibility.  Use the
    typed helpers below rather than relying on a particular UI widget.  For a
    REFERENCE, ``reference_name`` is the named type and ``arguments`` contains
    ACN argument expressions.  ACN-only nodes have ``acn_only=True`` and a
    ``declared_type`` such as INTEGER, BOOLEAN, IA5String, or NULL.
    """

    id: str = dc_field(default_factory=lambda: new_id("field"))
    name: str = ""
    kind: str = "INTEGER"
    comment: str = ""
    unit: str = ""
    optional: bool = False
    acn_only: bool = False
    reference_name: str = ""
    declared_type: str = ""
    arguments: list[str] = dc_field(default_factory=list)
    children: list[Field] = dc_field(default_factory=list)
    properties: dict[str, Any] = dc_field(default_factory=dict)
    element_arguments: list[str] = dc_field(default_factory=list)

    def __post_init__(self) -> None:
        self.kind = canonical_kind(self.kind)
        if not isinstance(self.id, str) or not self.id:
            raise ModelError("field id must be a non-empty string")
        if not isinstance(self.name, str):
            raise ModelError("field name must be a string")
        defaults = default_properties(self.kind)
        supplied = self.properties
        if not isinstance(supplied, dict):
            raise ModelError("field properties must be a dict")
        # Accept generic min/max as aliases without leaving stale typed defaults.
        min_key = "min_length" if self.kind in ("IA5String", "NumericString", "ACN_STRING") else "min_count" if self.kind in ("OCTET_STRING", "BIT_STRING", "SEQUENCE_OF") else "min"
        max_key = "max_length" if self.kind in ("IA5String", "NumericString", "ACN_STRING") else "max_count" if self.kind in ("OCTET_STRING", "BIT_STRING", "SEQUENCE_OF") else "max"
        if min_key != "min" and "min" in supplied and min_key not in supplied:
            defaults[min_key] = copy.deepcopy(supplied["min"])
        if max_key != "max" and "max" in supplied and max_key not in supplied:
            defaults[max_key] = copy.deepcopy(supplied["max"])
        merged = defaults
        merged.update(copy.deepcopy(supplied))
        self.properties = merged
        self.children = list(self.children)
        self.arguments = list(self.arguments)
        self.element_arguments = list(self.element_arguments)
        if self.kind in ACN_ONLY_KINDS:
            self.acn_only = True
            defaults = {"ACN_INTEGER": "INTEGER", "ACN_BOOLEAN": "BOOLEAN", "ACN_STRING": "IA5String", "ACN_NULL": "NULL"}
            if not self.declared_type:
                self.declared_type = defaults[self.kind]
        if self.kind == "REFERENCE" and self.acn_only and not self.declared_type:
            self.declared_type = self.reference_name

    # Typed property helpers.  They never expose the mutable defaults dictionary.
    def get(self, key: str, default: Any = None) -> Any:
        return self.properties.get(key, default)

    def set(self, key: str, value: Any) -> None:
        self.properties[key] = value

    def get_encoding(self) -> str:
        return str(self.get("encoding", "") or "")

    def set_encoding(self, value: str) -> None:
        self.set("encoding", value)

    def get_size(self) -> str:
        fixed = self.get("fixed_size", "")
        return str(fixed if fixed not in (None, "") else self.get("size", "") or "")

    def set_size(self, value: Any) -> None:
        self.set("size", "" if value is None else str(value))
        self.set("fixed_size", "")

    def get_length_mode(self) -> str:
        return str(self.get("length_mode", "embedded") or "embedded")

    def get_alignment(self) -> str:
        return str(self.get("align", "none") or "none")

    def get_min(self) -> str:
        key = "min_length" if self.kind in ("IA5String", "NumericString", "ACN_STRING") else "min_count" if self.kind in ("OCTET_STRING", "BIT_STRING", "SEQUENCE_OF") else "min"
        value = self.get(key, "") if key != "min" else self.get("min", "")
        return "" if value is None else str(value)

    def get_max(self) -> str:
        key = "max_length" if self.kind in ("IA5String", "NumericString", "ACN_STRING") else "max_count" if self.kind in ("OCTET_STRING", "BIT_STRING", "SEQUENCE_OF") else "max"
        value = self.get(key, "") if key != "max" else self.get("max", "")
        return "" if value is None else str(value)

    def set_min(self, value: Any) -> None:
        key = "min_length" if self.kind in ("IA5String", "NumericString", "ACN_STRING") else "min_count" if self.kind in ("OCTET_STRING", "BIT_STRING", "SEQUENCE_OF") else "min"
        self.set(key, "" if value is None else str(value))

    def set_max(self, value: Any) -> None:
        key = "max_length" if self.kind in ("IA5String", "NumericString", "ACN_STRING") else "max_count" if self.kind in ("OCTET_STRING", "BIT_STRING", "SEQUENCE_OF") else "max"
        self.set(key, "" if value is None else str(value))

    def get_enum_values(self) -> list[dict[str, Any]]:
        return copy.deepcopy(self.get("enum_values", []))

    def set_enum_values(self, values: list[dict[str, Any]]) -> None:
        self.set("enum_values", copy.deepcopy(values))

    def clone(self, new_ids: bool = False) -> Field:
        result = copy.deepcopy(self)
        if new_ids:
            for node in result.walk():
                node.id = new_id("field")
        return result

    copy = clone

    def walk(self) -> Iterator[Field]:
        yield self
        for child in self.children:
            yield from child.walk()

    def to_dict(self) -> dict[str, Any]:
        return {
            "id": self.id, "name": self.name, "kind": self.kind,
            "comment": self.comment, "unit": self.unit,
            "optional": bool(self.optional), "acn_only": bool(self.acn_only),
            "reference_name": self.reference_name, "declared_type": self.declared_type,
            "arguments": copy.deepcopy(self.arguments),
            "element_arguments": copy.deepcopy(self.element_arguments),
            "children": [child.to_dict() for child in self.children],
            "properties": copy.deepcopy(self.properties),
        }

    @classmethod
    def from_dict(cls, data: Mapping[str, Any]) -> Field:
        if not isinstance(data, Mapping):
            raise ModelError("field must be a JSON object")
        required = ("id", "name", "kind")
        for key in required:
            if key not in data:
                raise ModelError(f"field is missing {key!r}")
        known = {"id", "name", "kind", "comment", "unit", "optional", "acn_only", "reference_name", "declared_type", "arguments", "element_arguments", "children", "properties"}
        unknown = set(data) - known
        if unknown:
            raise ModelError(f"unknown field keys: {sorted(unknown)}")
        children = data.get("children", [])
        arguments = data.get("arguments", [])
        element_arguments = data.get("element_arguments", [])
        if not isinstance(children, list) or not isinstance(arguments, list) or not isinstance(element_arguments, list):
            raise ModelError("field children and arguments must be lists")
        if not all(isinstance(x, str) for x in arguments + element_arguments):
            raise ModelError("field arguments must be strings")
        props = data.get("properties", {})
        if not isinstance(props, Mapping):
            raise ModelError("field properties must be an object")
        for key in ("name", "comment", "unit", "reference_name", "declared_type"):
            if not isinstance(data.get(key, ""), str):
                raise ModelError(f"field {key} must be a string")
        for key in ("optional", "acn_only"):
            if not isinstance(data.get(key, False), bool):
                raise ModelError(f"field {key} must be boolean")
        try:
            result = cls(
                id=data["id"], name=data["name"], kind=data["kind"],
                comment=data.get("comment", ""), unit=data.get("unit", ""),
                optional=data.get("optional", False), acn_only=data.get("acn_only", False),
                reference_name=data.get("reference_name", ""), declared_type=data.get("declared_type", ""),
                arguments=list(arguments), element_arguments=list(element_arguments),
                children=[cls.from_dict(x) for x in children],
                properties=copy.deepcopy(dict(props)),
            )
        except (TypeError, ValueError) as exc:
            if isinstance(exc, ModelError):
                raise
            raise ModelError(f"invalid field: {exc}") from exc
        ids = [node.id for node in result.walk()]
        if len(ids) != len(set(ids)):
            raise ModelError("field tree contains duplicate node ids")
        return result

    def to_json(self, **kwargs: Any) -> str:
        return json.dumps(self.to_dict(), **kwargs)

    @classmethod
    def from_json(cls, text: str) -> Field:
        try:
            value = json.loads(text)
        except (TypeError, json.JSONDecodeError) as exc:
            raise ModelError(f"invalid field JSON: {exc}") from exc
        return cls.from_dict(value)


@dataclass
class TypeDefinition:
    """A named type assignment.  ``root`` is a Field; ``pdu`` marks a PDU."""

    id: str = dc_field(default_factory=lambda: new_id("type"))
    name: str = ""
    root: Field = dc_field(default_factory=lambda: create_field("SEQUENCE"))
    pdu: bool = False
    comment: str = ""
    parameters: list[dict[str, str]] = dc_field(default_factory=list)
    raw_asn1: str = ""
    raw_acn: str = ""
    raw_override: bool = False
    raw_explicit: bool = False
    asn1_edited: bool = False
    acn_edited: bool = False

    def preserves_raw(self, syntax: str) -> bool:
        """Whether retained compiler input is used for this syntax.

        ASN.1 and ACN edit state is independent. An empty retained ACN string is
        meaningful: it suppresses an invented ACN assignment for an ASN.1-only
        type. New types have both raw flags false and are generated normally.
        """
        if syntax not in ("asn1", "acn", "both"):
            raise ModelError(f"unknown source syntax {syntax!r}")
        if syntax == "both":
            return self.preserves_raw("asn1") and self.preserves_raw("acn")
        if self.root.kind == "RAW":
            return True
        edited = self.asn1_edited if syntax == "asn1" else self.acn_edited
        if edited:
            return False
        return bool(self.raw_override or self.raw_explicit)

    def mark_structured_edit(self, syntax: str = "both") -> None:
        if syntax in ("asn1", "both"):
            self.asn1_edited = True
        if syntax in ("acn", "both"):
            self.acn_edited = True

    def mark_raw_assignment(self, asn1: str, acn: str) -> None:
        self.raw_asn1, self.raw_acn = asn1, acn
        self.raw_override = self.raw_explicit = True
        self.asn1_edited = self.acn_edited = False

    def __post_init__(self) -> None:
        if not isinstance(self.id, str) or not self.id:
            raise ModelError("type id must be a non-empty string")
        if not isinstance(self.name, str):
            raise ModelError("type name must be a string")
        if not isinstance(self.root, Field):
            raise ModelError("type root must be a Field")
        if not self.root.name:
            self.root.name = self.name
        self.parameters = copy.deepcopy(list(self.parameters))
        for value in (self.raw_asn1, self.raw_acn):
            if not isinstance(value, str):
                raise ModelError("raw source and snapshots must be strings")
        for key in ("raw_override", "raw_explicit", "asn1_edited", "acn_edited"):
            if not isinstance(getattr(self, key), bool):
                raise ModelError(f"{key} must be boolean")
        if self.root.kind == "RAW" and not (self.raw_asn1.strip() or self.raw_acn.strip()):
            raise ModelError("a RAW type requires raw ASN.1 or ACN assignment text")
        if self.root.kind == "RAW":
            # Advanced compiler-backed types are edited as complete assignments,
            # not as packet fields and not through ASN.1 reference/layout walks.
            self.root.children = []

    @property
    def kind(self) -> str:
        return self.root.kind

    @kind.setter
    def kind(self, value: str) -> None:
        self.root.kind = canonical_kind(value)
        self.root.properties = default_properties(self.root.kind) | self.root.properties

    @property
    def root_field(self) -> Field:
        return self.root

    @property
    def is_root(self) -> bool:
        return self.pdu

    @is_root.setter
    def is_root(self, value: bool) -> None:
        self.pdu = bool(value)

    @property
    def is_pdu(self) -> bool:
        return self.pdu

    @property
    def acn_parameters(self) -> list[dict[str, str]]:
        return self.parameters

    @acn_parameters.setter
    def acn_parameters(self, value: list[dict[str, str]]) -> None:
        self.parameters = value

    def clone(self, new_ids: bool = False) -> TypeDefinition:
        result = copy.deepcopy(self)
        if new_ids:
            result.id = new_id("type")
            for node in result.root.walk():
                node.id = new_id("field")
            result.raw_asn1 = result.raw_acn = ""
            result.raw_override = result.raw_explicit = False
            result.asn1_edited = result.acn_edited = True
        return result

    copy = clone

    def to_dict(self) -> dict[str, Any]:
        result = {"id": self.id, "name": self.name, "root": self.root.to_dict(), "pdu": bool(self.pdu), "comment": self.comment, "parameters": copy.deepcopy(self.parameters)}
        for key in ("raw_asn1", "raw_acn"):
            value = getattr(self, key)
            if value:
                result[key] = value
        if self.raw_override:
            result["raw_override"] = True
        if self.raw_explicit:
            result["raw_explicit"] = True
        if self.asn1_edited:
            result["asn1_edited"] = True
        if self.acn_edited:
            result["acn_edited"] = True
        return result

    @classmethod
    def from_dict(cls, data: Mapping[str, Any]) -> TypeDefinition:
        if not isinstance(data, Mapping):
            raise ModelError("type definition must be an object")
        for key in ("id", "name", "root"):
            if key not in data:
                raise ModelError(f"type definition is missing {key!r}")
        known = {"id", "name", "root", "pdu", "comment", "parameters", "acn_parameters", "raw_asn1", "raw_acn", "raw_override", "raw_explicit", "asn1_edited", "acn_edited"}
        if set(data) - known:
            raise ModelError(f"unknown type definition keys: {sorted(set(data) - known)}")
        params = data.get("parameters", data.get("acn_parameters", []))
        if not isinstance(params, list):
            raise ModelError("type parameters must be a list")
        clean_params: list[dict[str, str]] = []
        for param in params:
            if not isinstance(param, Mapping) or not isinstance(param.get("type_name"), str) or not isinstance(param.get("name"), str):
                raise ModelError("each parameter needs string type_name and name")
            clean_params.append({"type_name": param["type_name"], "name": param["name"]})
        if not isinstance(data.get("pdu", False), bool):
            raise ModelError("type pdu flag must be boolean")
        if not isinstance(data.get("comment", ""), str):
            raise ModelError("type comment must be a string")
        return cls(
            id=data["id"], name=data["name"], root=Field.from_dict(data["root"]),
            pdu=data.get("pdu", False), comment=data.get("comment", ""),
            parameters=clean_params, raw_asn1=data.get("raw_asn1", ""),
            raw_acn=data.get("raw_acn", ""), raw_override=data.get("raw_override", False),
            raw_explicit=data.get("raw_explicit", False),
            asn1_edited=data.get("asn1_edited", False), acn_edited=data.get("acn_edited", False),
        )


@dataclass
class RawAssignment:
    """A top-level ASN.1/ACN assignment outside the structured visual subset."""

    id: str = dc_field(default_factory=lambda: new_id("assignment"))
    name: str = ""
    kind: str = "ASN.1"
    asn1_text: str = ""
    acn_text: str = ""

    def __post_init__(self) -> None:
        for key in ("id", "name", "kind", "asn1_text", "acn_text"):
            if not isinstance(getattr(self, key), str):
                raise ModelError(f"raw assignment {key} must be a string")
        if not self.id or not (self.asn1_text.strip() or self.acn_text.strip()):
            raise ModelError("raw assignment requires an id and ASN.1 or ACN text")

    def clone(self, new_ids: bool = False) -> RawAssignment:
        result = copy.deepcopy(self)
        if new_ids:
            result.id = new_id("assignment")
        return result

    def to_dict(self) -> dict[str, Any]:
        return {"id": self.id, "name": self.name, "kind": self.kind,
                "asn1_text": self.asn1_text, "acn_text": self.acn_text}

    @classmethod
    def from_dict(cls, data: Mapping[str, Any]) -> RawAssignment:
        if not isinstance(data, Mapping):
            raise ModelError("raw assignment must be an object")
        known = {"id", "name", "kind", "asn1_text", "acn_text"}
        if set(data) - known:
            raise ModelError(f"unknown raw assignment keys: {sorted(set(data) - known)}")
        if "id" not in data:
            raise ModelError("raw assignment is missing 'id'")
        return cls(id=data["id"], name=data.get("name", ""), kind=data.get("kind", "ASN.1"),
                   asn1_text=data.get("asn1_text", ""), acn_text=data.get("acn_text", ""))


@dataclass
class ModuleDefinition:
    """One ASN.1 module and its matching ACN module/output files.

    ``imports`` contains objects of the form ``{"module": "Common",
    "types": ["Channel"]}``.  ``exports`` is ``["ALL"]``, a list of type names,
    or empty (no EXPORTS clause, which also means all in ASN.1).
    """

    id: str = dc_field(default_factory=lambda: new_id("module"))
    name: str = "MyModule"
    types: list[TypeDefinition] = dc_field(default_factory=list)
    imports: list[dict[str, Any]] = dc_field(default_factory=list)
    exports: list[str] = dc_field(default_factory=lambda: ["ALL"])
    asn1_filename: str = ""
    acn_filename: str = ""
    value_assignments: list[ValueAssignment] = dc_field(default_factory=list)
    raw_assignments: list[RawAssignment] = dc_field(default_factory=list)
    assignment_order: list[dict[str, str]] = dc_field(default_factory=list)
    acn_assignment_order: list[dict[str, str]] = dc_field(default_factory=list)
    definition_header: str = ""
    header_body: str = ""
    raw_suffix: str = ""
    acn_definition_header: str = ""
    acn_header_body: str = ""
    raw_acn_suffix: str = ""
    raw_asn1_module: str = ""
    raw_acn_module: str = ""
    raw_module_explicit: bool = False
    source_edited: bool = False  # Legacy alias meaning both syntaxes were edited.
    asn1_module_edited: bool = False
    acn_module_edited: bool = False
    header_override: bool = False
    acn_header_override: bool = False
    value_exports: list[str] = dc_field(default_factory=list)
    # Original assignment text indexed by source name. XML source locations are
    # used to build these maps; no second ACN/ASN.1 semantic parser is involved.
    source_asn1_assignments: dict[str, str] = dc_field(default_factory=dict)
    source_acn_assignments: dict[str, str] = dc_field(default_factory=dict)
    source_asn1_spans: dict[str, list[int]] = dc_field(default_factory=dict)
    source_acn_spans: dict[str, list[int]] = dc_field(default_factory=dict)
    deleted_asn1_spans: list[list[int]] = dc_field(default_factory=list)
    deleted_acn_spans: list[list[int]] = dc_field(default_factory=list)
    # Exact text the module was imported from (comments before the module and
    # formatting included). The source tab edits this text; applying it keeps
    # every byte the structured model does not represent.
    source_snapshot_asn1: str = ""
    source_snapshot_acn: str = ""
    source_snapshot_unchanged: bool = True

    def __post_init__(self) -> None:
        if not isinstance(self.id, str) or not self.id:
            raise ModelError("module id must be a non-empty string")
        if not isinstance(self.name, str):
            raise ModelError("module name must be a string")
        self.types = list(self.types)
        self.value_assignments = list(self.value_assignments)
        self.raw_assignments = list(self.raw_assignments)
        if not all(isinstance(item, ValueAssignment) for item in self.value_assignments):
            raise ModelError("value_assignments must contain ValueAssignment objects")
        if not all(isinstance(item, RawAssignment) for item in self.raw_assignments):
            raise ModelError("raw_assignments must contain RawAssignment objects")
        self.assignment_order = [dict(item) for item in self.assignment_order]
        self.acn_assignment_order = [dict(item) for item in self.acn_assignment_order]
        for order, allowed in ((self.assignment_order, {"type", "value", "raw"}),
                               (self.acn_assignment_order, {"type", "raw"})):
            for item in order:
                if item.get("kind") not in allowed or not isinstance(item.get("id"), str):
                    raise ModelError("assignment order entries need a valid kind and string id")
                for key in ("prefix", "suffix"):
                    item.setdefault(key, "")
                    if not isinstance(item[key], str):
                        raise ModelError(f"assignment {key} must be a string")
        for key in ("definition_header", "header_body", "raw_suffix", "acn_definition_header",
                    "acn_header_body", "raw_acn_suffix", "raw_asn1_module", "raw_acn_module"):
            if not isinstance(getattr(self, key), str):
                raise ModelError(f"module {key} must be a string")
        for key in ("raw_module_explicit", "source_edited", "asn1_module_edited",
                    "acn_module_edited", "header_override", "acn_header_override"):
            if not isinstance(getattr(self, key), bool):
                raise ModelError(f"module {key} must be boolean")
        for key in ("source_asn1_assignments", "source_acn_assignments"):
            mapping = getattr(self, key)
            if not isinstance(mapping, dict) or not all(
                isinstance(name, str) and isinstance(text, str) for name, text in mapping.items()
            ):
                raise ModelError(f"{key} must map source names to assignment text")
        for key in ("source_asn1_spans", "source_acn_spans"):
            mapping = getattr(self, key)
            if not isinstance(mapping, dict) or any(
                not isinstance(name, str) or not isinstance(span, list) or len(span) != 2
                or not all(isinstance(offset, int) and offset >= 0 for offset in span)
                or span[1] < span[0]
                for name, span in mapping.items()
            ):
                raise ModelError(f"{key} must map source names to [start, end] offsets")
        for key in ("deleted_asn1_spans", "deleted_acn_spans"):
            spans = getattr(self, key)
            if not isinstance(spans, list) or any(
                not isinstance(span, list) or len(span) != 2
                or not all(isinstance(offset, int) and offset >= 0 for offset in span)
                or span[1] < span[0] for span in spans
            ):
                raise ModelError(f"{key} must contain ordered [start, end] offsets")
        self.value_exports = list(self.value_exports)
        if not all(isinstance(name, str) for name in self.value_exports):
            raise ModelError("value_exports must be a list of strings")
        self.imports = copy.deepcopy(list(self.imports))
        self.exports = list(self.exports)
        for rule in self.imports:
            if not isinstance(rule, dict) or not isinstance(rule.get("module"), str) \
                    or not isinstance(rule.get("types", []), list) \
                    or not all(isinstance(name, str) for name in rule.get("types", [])) \
                    or not isinstance(rule.get("values", []), list) \
                    or not all(isinstance(name, str) for name in rule.get("values", [])):
                raise ModelError("each import needs a module string and types/values lists")
        if not all(isinstance(name, str) for name in self.exports):
            raise ModelError("module exports must be a list of strings")
        if not isinstance(self.asn1_filename, str) or not isinstance(self.acn_filename, str):
            raise ModelError("module output filenames must be strings")

    @property
    def type_definitions(self) -> list[TypeDefinition]:
        return self.types

    def find_type(self, name: str) -> TypeDefinition | None:
        return next((item for item in self.types if item.name == name), None)

    def find_value(self, name: str) -> ValueAssignment | None:
        return next((item for item in self.value_assignments if item.name == name), None)

    def find_raw(self, name_or_id: str) -> RawAssignment | None:
        return next((item for item in self.raw_assignments
                     if item.id == name_or_id or item.name == name_or_id), None)

    def ordered_assignments(self) -> Iterator[tuple[str, Any, dict[str, str]]]:
        collections = {
            "type": {item.id: item for item in self.types},
            "value": {item.id: item for item in self.value_assignments},
            "raw": {item.id: item for item in self.raw_assignments},
        }
        seen: set[str] = set()
        for entry in self.assignment_order:
            kind, item_id = entry["kind"], entry["id"]
            item = collections[kind].get(item_id)
            if item is not None:
                seen.add(item_id)
                yield kind, item, entry
        for kind, items in collections.items():
            for item_id, item in items.items():
                if item_id not in seen:
                    yield kind, item, {"kind": kind, "id": item_id, "prefix": "", "suffix": ""}

    def ordered_acn_assignments(self) -> Iterator[tuple[str, Any, dict[str, str]]]:
        collections = {
            "type": {item.id: item for item in self.types},
            "raw": {item.id: item for item in self.raw_assignments},
        }
        seen: set[str] = set()
        for entry in self.acn_assignment_order:
            kind, item_id = entry["kind"], entry["id"]
            item = collections[kind].get(item_id)
            if item is not None:
                seen.add(item_id)
                yield kind, item, entry
        for kind, items in collections.items():
            for item_id, item in items.items():
                if item_id not in seen and (kind != "raw" or item.acn_text.strip()):
                    yield kind, item, {"kind": kind, "id": item_id, "prefix": "", "suffix": ""}

    def forget_source_assignment(self, assignment, syntax: str) -> None:
        """Record deletion of a retained assignment for patch-only export."""
        spans = self.source_asn1_spans if syntax == "asn1" else self.source_acn_spans
        deleted = self.deleted_asn1_spans if syntax == "asn1" else self.deleted_acn_spans
        span = spans.pop(assignment.id, None)
        if span is not None:
            deleted.append(list(span))

    def describe_snapshot(self) -> str:
        """One-line state of the editable source snapshot (for status bars)."""
        if not self.source_snapshot_asn1 and not self.source_snapshot_acn:
            return "no source snapshot"
        return "source snapshot kept" if self.source_snapshot_unchanged else "source edited"

    def set_source_snapshot(self, asn1: str | None = None, acn: str | None = None) -> None:
        """Adopt text edited in the source tab (newline-normalised)."""
        if asn1 is not None:
            self.source_snapshot_asn1 = re.sub(r"\r\n?", "\n", asn1)
        if acn is not None:
            self.source_snapshot_acn = re.sub(r"\r\n?", "\n", acn)
        self.source_snapshot_unchanged = False

    def preserves_raw_module(self, syntax: str) -> bool:
        if syntax not in ("asn1", "acn"):
            raise ModelError(f"unknown module syntax {syntax!r}")
        raw = self.raw_asn1_module if syntax == "asn1" else self.raw_acn_module
        if not raw:
            return False
        if self.raw_module_explicit:
            return True
        edited = (self.source_edited or self.asn1_module_edited) if syntax == "asn1" \
            else (self.source_edited or self.acn_module_edited)
        return not edited

    def mark_structured_edit(self, syntax: str = "both") -> None:
        """Regenerate only the edited syntax; retained assignments stay raw."""
        if syntax in ("asn1", "both"):
            self.asn1_module_edited = True
        if syntax in ("acn", "both"):
            self.acn_module_edited = True
        if syntax == "both":
            self.source_edited = True  # Backward-compatible serialized alias.
        self.raw_module_explicit = False
        # A visual edit supersedes the imported/applied text: the source tab
        # must show the regenerated module instead of a stale snapshot.
        self.source_snapshot_unchanged = False

    def output_filenames(self) -> tuple[str, str]:
        """Effective ASN.1/ACN filenames, including module-name defaults."""
        return (self.asn1_filename or f"{self.name}.asn1",
                self.acn_filename or f"{self.name}.acn")

    def allows_export(self, type_name: str) -> bool:
        """Whether ASN.1 EXPORTS permits another module to import a type."""
        return not self.exports or "ALL" in self.exports or type_name in self.exports

    def allows_value_export(self, value_name: str) -> bool:
        """ASN.1 has one EXPORTS clause shared by types and values."""
        if not self.exports and not self.value_exports:
            return True
        return ("ALL" in self.exports or "ALL" in self.value_exports
                or value_name in self.exports or value_name in self.value_exports)

    def iter_type_references(self) -> Iterator[str]:
        """Yield named types used by ASN.1 references and ACN type sites."""
        for type_def in self.types:
            for param in type_def.parameters:
                if param.get("type_name"):
                    yield param["type_name"]
            for node in type_def.root.walk():
                if node.kind == "REFERENCE" and node.reference_name:
                    yield node.reference_name
                if node.kind == "REFERENCE" and node.acn_only and node.declared_type:
                    yield node.declared_type

    def ensure_import(self, module_name: str, type_name: str = "", value_name: str = "") -> None:
        if not module_name or module_name == self.name:
            return
        name = value_name or type_name
        if not name:
            return
        rule = next((item for item in self.imports if item["module"] == module_name), None)
        if rule is None:
            rule = {"module": module_name, "types": []}
            if value_name:
                rule["values"] = []
            self.imports.append(rule)
        key = "values" if value_name else "types"
        rule.setdefault(key, [])
        if name not in rule[key]:
            rule[key].append(name)

    def clone(self, new_ids: bool = False) -> ModuleDefinition:
        result = copy.deepcopy(self)
        if new_ids:
            result.id = new_id("module")
            type_map = {item.id: new_id("type") for item in result.types}
            raw_map = {item.id: new_id("assignment") for item in result.raw_assignments}
            value_map = {item.id: new_id("constant") for item in result.value_assignments}
            for item in result.types:
                item.id = type_map[item.id]
                for node in item.root.walk():
                    node.id = new_id("field")
            for item in result.raw_assignments:
                item.id = raw_map[item.id]
            for item in result.value_assignments:
                item.id = value_map[item.id]
                for node in item.value.walk():
                    node.id = new_id("value")
            for order in (result.assignment_order, result.acn_assignment_order):
                for entry in order:
                    mapping = {"type": type_map, "raw": raw_map, "value": value_map}[entry["kind"]]
                    if entry["id"] in mapping:
                        entry["id"] = mapping[entry["id"]]
            for attribute, mapping in (("source_asn1_spans", {**type_map, **raw_map, **value_map}),
                                       ("source_acn_spans", {**type_map, **raw_map})):
                spans = getattr(result, attribute)
                setattr(result, attribute, {
                    mapping.get(item_id, item_id): span for item_id, span in spans.items()
                })
        return result

    def to_dict(self) -> dict[str, Any]:
        def order(items):
            return [{key: item.get(key, "") for key in ("kind", "id", "prefix", "suffix")} for item in items]
        result = {
            "id": self.id, "name": self.name,
            "types": [item.to_dict() for item in self.types],
            "imports": copy.deepcopy(self.imports),
            "exports": list(self.exports),
            "asn1_filename": self.asn1_filename,
            "acn_filename": self.acn_filename,
            "value_assignments": [item.to_dict() for item in self.value_assignments],
            "raw_assignments": [item.to_dict() for item in self.raw_assignments],
            "assignment_order": order(self.assignment_order),
            "acn_assignment_order": order(self.acn_assignment_order),
            "definition_header": self.definition_header,
            "header_body": self.header_body,
            "raw_suffix": self.raw_suffix,
            "acn_definition_header": self.acn_definition_header,
            "acn_header_body": self.acn_header_body,
            "raw_acn_suffix": self.raw_acn_suffix,
            "raw_asn1_module": self.raw_asn1_module,
            "raw_acn_module": self.raw_acn_module,
            "raw_module_explicit": self.raw_module_explicit,
            "source_edited": self.source_edited,
            "asn1_module_edited": self.asn1_module_edited,
            "acn_module_edited": self.acn_module_edited,
            "header_override": self.header_override,
            "acn_header_override": self.acn_header_override,
            "value_exports": list(self.value_exports),
            "source_asn1_assignments": dict(self.source_asn1_assignments),
            "source_acn_assignments": dict(self.source_acn_assignments),
            "source_asn1_spans": copy.deepcopy(self.source_asn1_spans),
            "source_acn_spans": copy.deepcopy(self.source_acn_spans),
            "deleted_asn1_spans": copy.deepcopy(self.deleted_asn1_spans),
            "deleted_acn_spans": copy.deepcopy(self.deleted_acn_spans),
            "source_snapshot_asn1": self.source_snapshot_asn1,
            "source_snapshot_acn": self.source_snapshot_acn,
            "source_snapshot_unchanged": self.source_snapshot_unchanged,
        }
        return result

    @classmethod
    def from_dict(cls, data: Mapping[str, Any]) -> ModuleDefinition:
        if not isinstance(data, Mapping):
            raise ModelError("module must be a JSON object")
        for key in ("id", "name", "types"):
            if key not in data:
                raise ModelError(f"module is missing {key!r}")
        known = {"id", "name", "types", "imports", "exports", "asn1_filename", "acn_filename",
                 "value_assignments", "raw_assignments", "assignment_order", "acn_assignment_order",
                 "definition_header", "header_body", "raw_suffix", "acn_definition_header",
                 "acn_header_body", "raw_acn_suffix", "raw_asn1_module", "raw_acn_module",
                 "raw_module_explicit", "source_edited", "asn1_module_edited", "acn_module_edited",
                 "header_override", "acn_header_override", "value_exports",
                 "source_asn1_assignments", "source_acn_assignments",
                 "source_asn1_spans", "source_acn_spans",
                 "deleted_asn1_spans", "deleted_acn_spans",
                 "source_snapshot_asn1", "source_snapshot_acn", "source_snapshot_unchanged"}
        if set(data) - known:
            raise ModelError(f"unknown module keys: {sorted(set(data) - known)}")
        raw_types = data["types"]
        raw_imports = data.get("imports", [])
        raw_exports = data.get("exports", ["ALL"])
        list_keys = ("value_assignments", "raw_assignments", "assignment_order", "acn_assignment_order",
                     "value_exports", "deleted_asn1_spans", "deleted_acn_spans")
        for key in list_keys:
            if not isinstance(data.get(key, []), list):
                raise ModelError(f"module {key} must be a list")
        return cls(
            id=data["id"], name=data["name"],
            types=[TypeDefinition.from_dict(item) for item in raw_types],
            imports=copy.deepcopy(raw_imports), exports=list(raw_exports),
            asn1_filename=data.get("asn1_filename", ""),
            acn_filename=data.get("acn_filename", ""),
            value_assignments=[ValueAssignment.from_dict(item) for item in data.get("value_assignments", [])],
            raw_assignments=[RawAssignment.from_dict(item) for item in data.get("raw_assignments", [])],
            assignment_order=copy.deepcopy(data.get("assignment_order", [])),
            acn_assignment_order=copy.deepcopy(data.get("acn_assignment_order", [])),
            definition_header=data.get("definition_header", ""),
            header_body=data.get("header_body", ""),
            raw_suffix=data.get("raw_suffix", ""),
            acn_definition_header=data.get("acn_definition_header", ""),
            acn_header_body=data.get("acn_header_body", ""),
            raw_acn_suffix=data.get("raw_acn_suffix", ""),
            raw_asn1_module=data.get("raw_asn1_module", ""),
            raw_acn_module=data.get("raw_acn_module", ""),
            source_snapshot_asn1=data.get("source_snapshot_asn1", ""),
            source_snapshot_acn=data.get("source_snapshot_acn", ""),
            source_snapshot_unchanged=data.get("source_snapshot_unchanged", True),
            raw_module_explicit=data.get("raw_module_explicit", False),
            source_edited=data.get("source_edited", False),
            asn1_module_edited=data.get("asn1_module_edited", False),
            acn_module_edited=data.get("acn_module_edited", False),
            header_override=data.get("header_override", False),
            acn_header_override=data.get("acn_header_override", False),
            value_exports=data.get("value_exports", []),
            source_asn1_assignments=dict(data.get("source_asn1_assignments", {})),
            source_acn_assignments=dict(data.get("source_acn_assignments", {})),
            source_asn1_spans=copy.deepcopy(data.get("source_asn1_spans", {})),
            source_acn_spans=copy.deepcopy(data.get("source_acn_spans", {})),
            deleted_asn1_spans=copy.deepcopy(data.get("deleted_asn1_spans", [])),
            deleted_acn_spans=copy.deepcopy(data.get("deleted_acn_spans", [])),
        )


@dataclass(init=False)
class Project:
    """Top-level editable document containing one or more ASN.1 modules.

    The original ``Project(name, types)`` constructor and ``module_name`` /
    ``types`` properties remain aliases for the active module.  Existing
    single-module callers therefore do not need to change.
    """

    modules: list[ModuleDefinition]
    active_module_id: str

    def __init__(self, module_name: str = "MyModule",
                 types: Iterable[TypeDefinition] | None = None, *,
                 modules: Iterable[ModuleDefinition] | None = None,
                 active_module_id: str = "") -> None:
        if modules is None:
            modules = [ModuleDefinition(name=module_name, types=list(types or []))]
        elif types:
            raise ModelError("pass either legacy types or modules, not both")
        self.modules = list(modules)
        if not self.modules:
            raise ModelError("project needs at least one module")
        if not all(isinstance(module, ModuleDefinition) for module in self.modules):
            raise ModelError("project modules must be ModuleDefinition objects")
        self.active_module_id = active_module_id or self.modules[0].id
        if self.current_module is None:
            self.active_module_id = self.modules[0].id
        # Source text last applied through the source tab, per module name.
        # It outranks regeneration until the module is visually edited again,
        # so applying an unchanged model keeps the exact applied bytes visible.
        self.applied_source: dict[str, dict[str, str]] = {}

    @property
    def current_module(self) -> ModuleDefinition | None:
        return next((module for module in self.modules if module.id == self.active_module_id), None)

    def set_current_module(self, module_id_or_name: str) -> ModuleDefinition | None:
        module = next((item for item in self.modules
                       if item.id == module_id_or_name or item.name == module_id_or_name), None)
        if module is not None:
            self.active_module_id = module.id
        return module

    @property
    def module_name(self) -> str:
        return self.current_module.name if self.current_module else ""

    @module_name.setter
    def module_name(self, value: str) -> None:
        if not isinstance(value, str):
            raise ModelError("module_name must be a string")
        if self.current_module is None:
            raise ModelError("project has no active module")
        self.current_module.name = value

    @property
    def types(self) -> list[TypeDefinition]:
        return self.current_module.types if self.current_module else []

    @types.setter
    def types(self, value: list[TypeDefinition]) -> None:
        if self.current_module is None:
            raise ModelError("project has no active module")
        self.current_module.types = list(value)

    @property
    def type_definitions(self) -> list[TypeDefinition]:
        return self.types

    @type_definitions.setter
    def type_definitions(self, value: list[TypeDefinition]) -> None:
        self.types = value

    def all_types(self) -> Iterator[TypeDefinition]:
        for module in self.modules:
            yield from module.types

    def module_for_type(self, type_def_or_id: TypeDefinition | str | None) -> ModuleDefinition | None:
        if type_def_or_id is None:
            return None
        type_id = type_def_or_id.id if isinstance(type_def_or_id, TypeDefinition) else type_def_or_id
        return next((module for module in self.modules
                     if any(item.id == type_id for item in module.types)), None)

    def module_for_field(self, field_or_id: Field | str | None) -> ModuleDefinition | None:
        if field_or_id is None:
            return None
        field_id = field_or_id.id if isinstance(field_or_id, Field) else field_or_id
        return next((module for module in self.modules
                     if any(node.id == field_id for item in module.types
                            for node in item.root.walk())), None)

    def qualified_type_name(self, type_def: TypeDefinition) -> str:
        module = self.module_for_type(type_def)
        return f"{module.name}.{type_def.name}" if module else type_def.name

    def type_map(self) -> dict[str, TypeDefinition]:
        return {self.qualified_type_name(item): item for item in self.all_types()}

    def find_module(self, name_or_id: str) -> ModuleDefinition | None:
        return next((module for module in self.modules
                     if module.name == name_or_id or module.id == name_or_id), None)

    def find_type(self, name: str, module: ModuleDefinition | str | None = None) -> TypeDefinition | None:
        if "." in name:
            module_name, type_name = name.rsplit(".", 1)
            owner = self.find_module(module_name)
            return owner.find_type(type_name) if owner else None
        if module is not None:
            owner = module if isinstance(module, ModuleDefinition) else self.find_module(module)
            return owner.find_type(name) if owner else None
        local = self.current_module.find_type(name) if self.current_module else None
        if local is not None:
            return local
        matches = [item for item in self.all_types() if item.name == name]
        return matches[0] if len(matches) == 1 else None

    def find_value(self, name: str, module: ModuleDefinition | str | None = None) -> ValueAssignment | None:
        """Resolve an ASN.1 value assignment in local/qualified namespaces."""
        module_name, value_name = name.rsplit(".", 1) if "." in name else ("", name)
        if module_name:
            owner = self.find_module(module_name)
            return owner.find_value(value_name) if owner else None
        if module is not None:
            owner = module if isinstance(module, ModuleDefinition) else self.find_module(module)
            return owner.find_value(value_name) if owner else None
        if self.current_module is not None:
            local = self.current_module.find_value(value_name)
            if local is not None:
                return local
        matches = [item for module in self.modules for item in module.value_assignments
                   if item.name == value_name]
        return matches[0] if len(matches) == 1 else None

    def resolve_value_reference(self, node, from_module: ModuleDefinition | str | None = None):
        """Return (owner module, value assignment, qualified name) for a ValueNode."""
        if getattr(node, "kind", "") != "REFERENCE":
            return None
        module_name = getattr(node, "reference_module", "")
        value_name = getattr(node, "value", "")
        qualified = f"{module_name}.{value_name}" if module_name else value_name
        owner = self.find_module(module_name) if module_name else (
            from_module if isinstance(from_module, ModuleDefinition)
            else self.find_module(from_module or "") or self.current_module
        )
        assignment = owner.find_value(value_name) if owner else None
        return (owner, assignment, qualified) if assignment is not None else None

    def external_value_references(self, module: ModuleDefinition):
        """Yield (owner module, value assignment) used outside *module*."""
        for assignment in module.value_assignments:
            for node in assignment.value.walk():
                resolved = self.resolve_value_reference(node, module)
                if resolved is None:
                    continue
                owner, target, _ = resolved
                if owner is not None and owner.id != module.id:
                    yield owner, target

    def resolve_reference(self, reference_name: str,
                          from_module: ModuleDefinition | str | None = None
                          ) -> tuple[ModuleDefinition, TypeDefinition] | None:
        if "." in reference_name:
            module_name, type_name = reference_name.rsplit(".", 1)
            module = self.find_module(module_name)
        else:
            module = from_module if isinstance(from_module, ModuleDefinition) else self.find_module(from_module or "")
            module = module or self.current_module
            type_name = reference_name
        if module is None:
            return None
        target = module.find_type(type_name)
        return (module, target) if target is not None else None

    def find_field(self, field_id: str) -> Field | None:
        for type_def in self.all_types():
            for node in type_def.root.walk():
                if node.id == field_id:
                    return node
        return None

    def walk_fields(self) -> Iterator[Field]:
        for type_def in self.all_types():
            yield from type_def.root.walk()

    def with_qualified_references(self) -> Project:
        """Deep copy with every local type reference made module-qualified.

        Validation and layout use this view so nested references in imported
        types resolve in the declaring module, even when names are duplicated.
        """
        result = copy.deepcopy(self)
        for module in result.modules:
            local_names = {item.name for item in module.types}
            for type_def in module.types:
                for param in type_def.parameters:
                    type_name = param.get("type_name", "")
                    if type_name in local_names:
                        param["type_name"] = f"{module.name}.{type_name}"
                for node in type_def.root.walk():
                    if node.kind == "REFERENCE" and node.reference_name \
                            and "." not in node.reference_name:
                        node.reference_name = f"{module.name}.{node.reference_name}"
                    if node.kind == "REFERENCE" and node.acn_only and node.declared_type \
                            and "." not in node.declared_type:
                        node.declared_type = f"{module.name}.{node.declared_type}"
        return result

    def external_type_references(self, module: ModuleDefinition):
        """Yield (owner, target) for resolvable types used outside *module*."""
        for reference in module.iter_type_references():
            resolved = self.resolve_reference(reference, module)
            if resolved is None:
                continue
            owner, target = resolved
            if owner.id != module.id:
                yield owner, target

    def ensure_import(self, reference_name: str, from_module: ModuleDefinition | None = None) -> None:
        module = from_module or self.current_module
        resolved = self.resolve_reference(reference_name, module)
        if module is not None and resolved is not None:
            owner, target = resolved
            if owner.id != module.id:
                module.ensure_import(owner.name, target.name)

    def sync_imports(self, module: ModuleDefinition | None = None) -> None:
        """Add missing IMPORTS metadata for external type and value sites."""
        module = module or self.current_module
        if module is None:
            return
        for owner, target in self.external_type_references(module):
            module.ensure_import(owner.name, target.name)
        for owner, target in self.external_value_references(module):
            module.ensure_import(owner.name, value_name=target.name)
        # Named types used by value assignments also need ASN.1 IMPORTS.
        for assignment in module.value_assignments:
            expression = assignment.type_expression or assignment.type_name
            if "." not in expression:
                continue
            module_name, type_name = expression.rsplit(".", 1)
            owner = self.find_module(module_name)
            if owner is not None and owner.find_type(type_name) is not None and owner.id != module.id:
                module.ensure_import(owner.name, type_name)

    def clone(self, new_ids: bool = False) -> Project:
        result = copy.deepcopy(self)
        if new_ids:
            old_active = result.active_module_id
            result.modules = [module.clone(new_ids=True) for module in result.modules]
            if old_active:
                index = next((i for i, module in enumerate(self.modules)
                              if module.id == old_active), 0)
                result.active_module_id = result.modules[index].id
        return result

    copy = clone

    def _legacy_default_module(self) -> bool:
        if len(self.modules) != 1:
            return False
        module = self.modules[0]
        return not module.imports and module.exports == ["ALL"] \
            and not module.asn1_filename and not module.acn_filename \
            and not module.value_assignments and not module.raw_assignments \
            and not module.raw_asn1_module and not module.raw_acn_module \
            and not module.definition_header and not module.header_body

    def to_dict(self) -> dict[str, Any]:
        if self._legacy_default_module():
            # Keep existing version-1 files and API consumers unchanged.
            return {"version": LEGACY_SCHEMA_VERSION, "module_name": self.module_name,
                    "types": [item.to_dict() for item in self.types]}
        return {
            "version": SCHEMA_VERSION,
            "active_module_id": self.active_module_id,
            "modules": [module.to_dict() for module in self.modules],
        }

    @classmethod
    def from_dict(cls, data: Mapping[str, Any]) -> Project:
        if not isinstance(data, Mapping):
            raise ModelError("project must be a JSON object")
        version = data.get("version")
        if version == LEGACY_SCHEMA_VERSION:
            if not isinstance(data.get("module_name"), str):
                raise ModelError("project module_name must be a string")
            raw_types = data.get("types", data.get("type_definitions"))
            if not isinstance(raw_types, list):
                raise ModelError("project types must be a list")
            if set(data) - {"version", "module_name", "types", "type_definitions"}:
                raise ModelError("unknown project keys")
            project = cls(module_name=data["module_name"],
                          types=[TypeDefinition.from_dict(item) for item in raw_types])
        elif version == SCHEMA_VERSION:
            if set(data) - {"version", "active_module_id", "modules"}:
                raise ModelError("unknown project keys")
            raw_modules = data.get("modules")
            if not isinstance(raw_modules, list) or not raw_modules:
                raise ModelError("project modules must be a non-empty list")
            project = cls(
                modules=[ModuleDefinition.from_dict(item) for item in raw_modules],
                active_module_id=data.get("active_module_id", ""),
            )
        else:
            raise ModelError(f"unsupported project version: {version!r}")
        ids = [module.id for module in project.modules]
        ids += [item.id for item in project.all_types()]
        ids += [node.id for node in project.walk_fields()]
        for module in project.modules:
            ids += [item.id for item in module.value_assignments]
            ids += [item.id for item in module.raw_assignments]
            for assignment in module.value_assignments:
                ids += [node.id for node in assignment.value.walk()]
        if len(ids) != len(set(ids)):
            raise ModelError("project contains duplicate node ids")
        return project

    def to_json(self, **kwargs: Any) -> str:
        kwargs.setdefault("indent", 2)
        try:
            return json.dumps(self.to_dict(), **kwargs)
        except (TypeError, ValueError) as exc:
            raise ModelError(f"project is not JSON serializable: {exc}") from exc

    @classmethod
    def from_json(cls, text: str) -> Project:
        try:
            value = json.loads(text)
        except (TypeError, json.JSONDecodeError) as exc:
            raise ModelError(f"invalid project JSON: {exc}") from exc
        return cls.from_dict(value)

    @classmethod
    def load(cls, path: str) -> Project:
        with open(path, "r", encoding="utf-8") as handle:
            return cls.from_json(handle.read())

    def save(self, path: str) -> None:
        with open(path, "w", encoding="utf-8") as handle:
            handle.write(self.to_json())
            handle.write("\n")


def demo_project() -> Project:
    """Build a small, valid TelemetryPacket example for the UI and tests.

    The example intentionally uses only ordinary ACN (not ACN-v2) constructs.
    The inserted payload length is an ACN integer and is absent from ASN.1.
    """
    project = Project("Telemetry")

    mode = create_field("ENUMERATED", "OperationMode")
    mode.set_enum_values([{"name": "idle", "value": 0}, {"name": "active", "value": 1}, {"name": "debug", "value": 2}])
    mode.set("encoding", "pos-int")
    mode.set_size(2)
    project.types.append(TypeDefinition(name="OperationMode", root=mode))

    channel = create_field("SEQUENCE", "Channel")
    channel.children = [
        create_field("INTEGER", "channelId", properties={"min": "0", "max": "15", "encoding": "pos-int", "size": "4"}),
        create_field("INTEGER", "value", properties={"min": "0", "max": "65535", "encoding": "pos-int", "size": "16"}),
    ]
    project.types.append(TypeDefinition(name="Channel", root=channel))

    header = create_field("SEQUENCE", "PacketHeader")
    header.children = [
        create_field("INTEGER", "source", properties={"min": "0", "max": "255", "encoding": "pos-int", "size": "8"}),
        create_field("INTEGER", "sequence", properties={"min": "0", "max": "65535", "encoding": "pos-int", "size": "16"}),
    ]

    payload = create_field("CHOICE", "PayloadChoice")
    # Alternatives use present-when; ACN forbids combining those with determinant.
    text = create_field("IA5String", "text", properties={"min_length": 0, "max_length": 16, "encoding": "ASCII", "length_mode": "null_terminated", "size": "null-terminated", "termination_pattern": "'00'H", "condition": "mode==2"})
    reading = create_field("INTEGER", "reading", properties={"min": "0", "max": "1023", "encoding": "pos-int", "size": "10", "condition": "mode==1"})
    payload.children = [reading, text]

    packet = create_field("SEQUENCE", "TelemetryPacket")
    sync = create_field("NULL", "sync", properties={"pattern": "'A5'H"})
    version = create_field("INTEGER", "version", properties={"min": "0", "max": "3", "encoding": "pos-int", "size": "2"})
    mode_ref = create_field("REFERENCE", "modeValue", reference_name="OperationMode")
    payload_selector = create_field("ACN_INTEGER", "mode", properties={"min": "0", "max": "2", "encoding": "pos-int", "size": "2"})
    payload_length = create_field("ACN_INTEGER", "payloadLength", properties={"min": "0", "max": "4", "encoding": "pos-int", "size": "3"})
    channels = create_field("SEQUENCE_OF", "channels", properties={"min_count": 0, "max_count": 4, "length_mode": "external", "external_field": "payloadLength", "size": "payloadLength"})
    channels.children = [create_field("REFERENCE", "element", reference_name="Channel")]
    flag = create_field("BOOLEAN", "optionalFlag", optional=True)
    extended = create_field("ACN_BOOLEAN", "extended", properties={"true_value": "'1'B", "false_value": "'0'B"})
    payload_ref = create_field("REFERENCE", "payload", reference_name="PayloadChoice", arguments=["mode"], optional=True, properties={"present_when": "extended"})
    crc = create_field("INTEGER", "crc", properties={"min": "0", "max": "65535", "encoding": "pos-int", "size": "16"})
    header_ref = create_field("REFERENCE", "header", reference_name="PacketHeader")
    packet.children = [sync, version, mode_ref, payload_selector, payload_length, header_ref, channels, flag, extended, payload_ref, crc]
    project.types.append(TypeDefinition(name="PacketHeader", root=header))
    payload_type = TypeDefinition(name="PayloadChoice", root=payload, parameters=[{"type_name": "INTEGER", "name": "mode"}])
    project.types.append(payload_type)
    project.types.append(TypeDefinition(name="TelemetryPacket", root=packet, pdu=True))
    return project


__all__ = [
    "SCHEMA_VERSION", "LEGACY_SCHEMA_VERSION", "FIELD_KINDS", "CONTAINER_KINDS", "SIZEABLE_KINDS",
    "ACN_ONLY_KINDS", "LENGTH_MODES", "ALIGNMENTS", "ENCODINGS", "ModelError",
    "Field", "TypeDefinition", "ModuleDefinition", "RawAssignment", "Project", "new_id", "canonical_kind",
    "default_properties", "create_field", "demo_project",
]
