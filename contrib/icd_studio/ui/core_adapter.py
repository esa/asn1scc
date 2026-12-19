# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Lazy boundary between Qt widgets and the dependency-free editor core.

The model is imported only when a document operation is requested.  Exporter and
validator calls are normalized here so a missing optional core module produces a
useful preview/diagnostic instead of preventing the application from starting.
"""
from __future__ import annotations

import importlib
import math
from dataclasses import dataclass
from typing import Any


def _module(name: str):
    try:
        return importlib.import_module(f"..{name}", package=__package__)
    except (ImportError, ValueError):
        return importlib.import_module(name)


def model():
    return _module("model")


def new_project(module_name: str = "Untitled"):
    return model().Project(module_name=module_name)


def demo_project():
    return model().demo_project()


def create_field(kind: str, name: str = "", **kwargs):
    return model().create_field(kind, name, **kwargs)


def create_type(name: str = "NewType", kind: str = "SEQUENCE", pdu: bool = False):
    m = model()
    return m.TypeDefinition(name=name, root=create_field(kind, name), pdu=pdu)


def clone_project(project, new_ids: bool = False):
    return project.clone(new_ids=new_ids)


def project_from_json(text: str):
    return model().Project.from_json(text)


def project_to_json(project) -> str:
    return project.to_json(indent=2) + "\n"


def export_asn1(project) -> str:
    return str(_module("exporter").export_asn1(project))


def export_acn(project) -> str:
    return str(_module("exporter").export_acn(project))


def validate_project(project) -> list[Any]:
    try:
        result = _module("validation").validate_project(project)
    except (ImportError, ModuleNotFoundError):
        return [{
            "severity": "info", "field_id": "", "type_name": "",
            "message": "Core validation module is not available yet.",
        }]
    if result is None:
        return []
    if isinstance(result, dict):
        return result.get("issues", [result])
    return list(result)


def _value(record: Any, key: str, default=None):
    if isinstance(record, dict):
        return record.get(key, default)
    return getattr(record, key, default)


def issue_dict(issue: Any) -> dict[str, Any]:
    """Normalize current and anticipated validator issue spellings."""
    result = {key: _value(issue, key, "") for key in
              ("severity", "message", "field_id", "type_name", "line")}
    result["field_id"] = result["field_id"] or _value(issue, "node_id", "") or _value(issue, "id", "")
    result["message"] = result["message"] or _value(issue, "text", "") or str(issue)
    result["severity"] = str(result["severity"] or "warning").lower()
    return result


def _number(value: Any) -> float | None:
    try:
        if value is None or str(value).strip() == "":
            return None
        number = float(value)
        return number if math.isfinite(number) else None
    except (TypeError, ValueError):
        return None


def _field_bits(field: Any) -> tuple[float | None, float | None]:
    """Conservative local estimate used until exporter.estimate_layout is present."""
    kind = str(getattr(field, "kind", ""))
    props = getattr(field, "properties", {}) or {}
    explicit_min = _number(props.get("min_bits", props.get("bits")))
    explicit_max = _number(props.get("max_bits", props.get("bits")))
    size = _number(props.get("fixed_size") or props.get("size"))
    if explicit_min is not None or explicit_max is not None or size is not None:
        low = explicit_min if explicit_min is not None else size
        high = explicit_max if explicit_max is not None else size
        return low, high
    if kind in ("BOOLEAN", "ACN_BOOLEAN", "NULL", "ACN_NULL"):
        if kind in ("NULL", "ACN_NULL"):
            pattern = str(props.get("pattern", ""))
            digits = sum(ch in "01" for ch in pattern)
            hexes = sum(ch in "0123456789abcdefABCDEF" for ch in pattern)
            bits = digits or hexes * 4
            return (float(bits), float(bits)) if bits else (0.0, 0.0)
        return 1.0, 1.0
    if kind in ("INTEGER", "ACN_INTEGER", "ENUMERATED"):
        low, high = _number(props.get("min")), _number(props.get("max"))
        if low is not None and high is not None and high >= low >= 0:
            return float(max(0, math.ceil(math.log2(high + 1)) if high else 0)), float(max(0, math.ceil(math.log2(high + 1)) if high else 0))
        return 0.0, 64.0
    if kind == "REAL":
        return 32.0, 64.0
    if kind in ("IA5String", "NumericString", "ACN_STRING"):
        low = _number(props.get("min_length", props.get("min"))) or 0.0
        high = _number(props.get("max_length", props.get("max")))
        high = high if high is not None else 255.0
        return low * 8.0, high * 8.0
    if kind in ("OCTET_STRING", "BIT_STRING"):
        low = _number(props.get("min_count", props.get("min"))) or 0.0
        high = _number(props.get("max_count", props.get("max")))
        high = high if high is not None else 255.0
        width = 1.0 if kind == "BIT_STRING" else 8.0
        return low * width, high * width
    if kind == "REFERENCE":
        return 0.0, 0.0
    return 0.0, 0.0


def _constraint(field: Any) -> str:
    if hasattr(field, "get_min"):
        low, high = field.get_min(), field.get_max()
        return f"{low}..{high}" if str(low) != str(high) else str(low)
    props = getattr(field, "properties", {}) or {}
    return str(props.get("constraint", ""))


def estimate_layout(project, type_definition=None) -> tuple[list[dict[str, Any]], dict[str, float]]:
    """Return display rows and totals; prefer the core estimator when available.

    Core estimator results are normalized rather than assumed to be dictionaries.
    The fallback is explicitly an estimate, not compiler-computed wire layout.
    """
    try:
        exporter = _module("exporter")
        raw = exporter.estimate_layout(project, type_definition) if type_definition is not None else exporter.estimate_layout(project)
    except (ImportError, ModuleNotFoundError, AttributeError, TypeError):
        raw = None
    if raw is not None:
        if isinstance(raw, dict) and "rows" in raw:
            rows = list(raw.get("rows", []))
            totals = dict(raw.get("totals", {}))
        elif isinstance(raw, tuple) and len(raw) == 2:
            rows, totals = list(raw[0]), dict(raw[1])
        else:
            rows, totals = list(raw), {}
        normalized = []
        for index, row in enumerate(rows):
            item = issue_dict(row) if not isinstance(row, dict) else dict(row)
            if not isinstance(row, dict):
                item = {key: _value(row, key, "") for key in
                        ("field_id", "name", "offset", "min_bits", "max_bits", "kind", "constraint")}
            item.setdefault("field_id", "")
            item.setdefault("name", item.get("field", item.get("field_id", "")))
            item.setdefault("offset", index)
            item.setdefault("min_bits", item.get("min", 0))
            item.setdefault("max_bits", item.get("max", item.get("min_bits", 0)))
            item.setdefault("kind", item.get("type", ""))
            item.setdefault("constraint", "")
            normalized.append(item)
        return normalized, totals

    definitions = [type_definition] if type_definition is not None else list(getattr(project, "types", []))
    rows: list[dict[str, Any]] = []
    totals = {"min_bits": 0.0, "max_bits": 0.0}

    def visit(field, offset_min: float, offset_max: float, type_name: str, depth: int = 0):
        low, high = _field_bits(field)
        children = list(getattr(field, "children", []) or [])
        kind = str(getattr(field, "kind", ""))
        if children and kind in ("SEQUENCE", "SEQUENCE_OF", "CHOICE"):
            low = high = 0.0
            child_min, child_max = offset_min, offset_max
            alternatives = []
            for child in children:
                before = (child_min, child_max)
                visit(child, child_min, child_max, type_name, depth + 1)
                # Find this child's just-appended aggregate from its subtree rows.
                child_rows = [r for r in rows if r.get("field_id") == child.id]
                if child_rows:
                    crow = child_rows[0]
                    cmin = _number(crow.get("min_bits")) or 0.0
                    cmax = _number(crow.get("max_bits")) or 0.0
                    if kind == "CHOICE":
                        alternatives.append((cmin, cmax))
                    else:
                        child_min += cmin
                        child_max += cmax
                if kind != "CHOICE":
                    # Offsets of following siblings use aggregate widths below.
                    pass
            if kind == "CHOICE" and alternatives:
                low = min(x[0] for x in alternatives)
                high = max(x[1] for x in alternatives)
            else:
                low, high = child_min - offset_min, child_max - offset_max
            if kind == "SEQUENCE_OF":
                count_low = _number((getattr(field, "properties", {}) or {}).get("min_count")) or 1.0
                count_high = _number((getattr(field, "properties", {}) or {}).get("max_count")) or count_low
                low, high = low * count_low, high * count_high
        rows.append({
            "field_id": getattr(field, "id", ""), "name": getattr(field, "name", ""),
            "offset": int(offset_min) if float(offset_min).is_integer() else offset_min,
            "min_bits": low or 0, "max_bits": high or 0, "kind": kind,
            "constraint": _constraint(field), "type_name": type_name, "depth": depth,
        })
        return low or 0.0, high or 0.0

    # A separate recursive implementation keeps sibling offsets straightforward.
    rows.clear()
    def walk(field, start_min: float, start_max: float, type_name: str, depth: int = 0):
        kind = str(getattr(field, "kind", ""))
        children = list(getattr(field, "children", []) or [])
        own_low, own_high = _field_bits(field)
        if children and kind in ("SEQUENCE", "SEQUENCE_OF", "CHOICE"):
            spans = []
            cursor_min, cursor_max = start_min, start_max
            for child in children:
                cmin, cmax = walk(child, cursor_min, cursor_max, type_name, depth + 1)
                spans.append((cmin, cmax))
                if kind != "CHOICE":
                    cursor_min += cmin
                    cursor_max += cmax
            if kind == "CHOICE" and spans:
                own_low = min(s[0] for s in spans)
                own_high = max(s[1] for s in spans)
            else:
                own_low, own_high = cursor_min - start_min, cursor_max - start_max
            if kind == "SEQUENCE_OF":
                props = getattr(field, "properties", {}) or {}
                count_low = _number(props.get("min_count")) or 1.0
                count_high = _number(props.get("max_count")) or count_low
                own_low, own_high = own_low * count_low, own_high * count_high
        rows.append({"field_id": getattr(field, "id", ""), "name": getattr(field, "name", ""),
                     "offset": start_min, "min_bits": own_low, "max_bits": own_high,
                     "kind": kind, "constraint": _constraint(field),
                     "type_name": type_name, "depth": depth})
        return own_low, own_high

    for definition in definitions:
        root = getattr(definition, "root", None)
        if root is not None:
            low, high = walk(root, 0.0, 0.0, getattr(definition, "name", ""))
            totals["min_bits"] += low
            totals["max_bits"] += high
    return rows, totals


@dataclass(frozen=True)
class PaletteItem:
    kind: str
    label: str
    group: str
    icon: str
    tooltip: str


PALETTE_ITEMS = (
    PaletteItem("INTEGER", "Integer", "Scalar", "integer", "Constrained ASN.1 INTEGER; set range, size and integer encoding."),
    PaletteItem("REAL", "Real", "Scalar", "real", "ASN.1 REAL with uPER or IEEE-754/scaled ACN encodings."),
    PaletteItem("BOOLEAN", "Boolean", "Scalar", "boolean", "ASN.1 BOOLEAN; optionally encode true/false patterns."),
    PaletteItem("ENUMERATED", "Enum", "Scalar", "enum", "Enumerated values with names, numeric values and encoding size."),
    PaletteItem("IA5String", "IA5 string", "Scalar", "string", "IA5String with embedded, fixed, external or terminated length."),
    PaletteItem("NumericString", "Numeric string", "Scalar", "string", "NumericString for digits and spaces with selectable length mode."),
    PaletteItem("OCTET_STRING", "Octet string", "Scalar", "octet", "OCTET STRING with size/count constraints and ACN length."),
    PaletteItem("BIT_STRING", "Bit string", "Scalar", "bit", "BIT STRING with bit count constraints and wire length."),
    PaletteItem("NULL", "Null", "Scalar", "null", "ASN.1 NULL, commonly used with an ACN fixed pattern."),
    PaletteItem("SEQUENCE", "Sequence", "Structure", "sequence", "Ordered container; drop or add child fields inside it."),
    PaletteItem("SEQUENCE_OF", "Sequence Of", "Structure", "sequence", "Repeated container; configure count and child element."),
    PaletteItem("CHOICE", "Choice", "Structure", "choice", "Alternative container with determinant and present-when conditions."),
    PaletteItem("REFERENCE", "Reference", "Structure", "reference", "Reference another named type and optionally pass ACN arguments."),
    PaletteItem("ACN_INTEGER", "Wire integer", "ACN wire fields", "acn", "ACN-only integer inserted into the wire but omitted from ASN.1."),
    PaletteItem("ACN_BOOLEAN", "Wire boolean", "ACN wire fields", "acn", "ACN-only boolean/presence marker with configurable patterns."),
    PaletteItem("ACN_STRING", "Wire string", "ACN wire fields", "acn", "ACN-only string or length/termination wire field."),
    PaletteItem("ACN_NULL", "Fixed pattern", "ACN wire fields", "acn", "ACN-only fixed bit/byte pattern such as a sync word."),
)


__all__ = ["PALETTE_ITEMS", "PaletteItem", "model", "new_project", "demo_project",
           "create_field", "create_type", "clone_project", "project_from_json",
           "project_to_json", "export_asn1", "export_acn", "validate_project",
           "issue_dict", "estimate_layout"]
