# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Child-process encoder/decoder for asn1scc's Python backend.

Executed by :mod:`codec_service` in a separate interpreter; it never imports the
editor. The child is started with the compiled ``asn1pylib`` directory first on
``sys.path``. One JSON request on stdin describes an encode or decode; one JSON
object is printed on stdout.

Generated classes are recognised by shape:

* ``val``                              ENUMERATED wrapper
* ``kind`` + ``data``                  CHOICE (``kind`` is ``<Type>InUse``)
* ``arr`` (with optional ``n_count``)  BIT STRING, OCTET STRING, SEQUENCE OF
* int/float subclass                   constrained INTEGER/REAL
* any other dataclass                  SEQUENCE

Nodes use the editor's recursive value format (kind, value, name, children).
"""
from __future__ import annotations

import dataclasses
import enum
import importlib
import json
import re
import sys
import typing

_OCTET = re.compile(r"Octet|Byte|Id$|Data$|Image")
_STRING = re.compile(r"IA5String|NumericString|String$")
_SEQUENCE_OF = re.compile(r"List\[")
_BIT = re.compile(r"Bit|Flag")


def _fields(cls):
    return [item.name for item in dataclasses.fields(cls)] if dataclasses.is_dataclass(cls) else []


def _hints(cls):
    try:
        return typing.get_type_hints(cls)
    except Exception:  # pragma: no cover - defensive for unusual generated code
        return {}


def _present(hint):
    return [item for item in typing.get_args(hint) if item is not type(None)]


def _optional(hint):
    return type(None) in typing.get_args(hint) or str(hint).endswith("| None")


def _field_type(hint):
    args = _present(hint)
    return args[0] if args else hint


def _matches(cls, alternative):
    name = re.sub(r"[^a-z0-9]", "", str(alternative).lower())
    return bool(name) and re.sub(r"[^a-z0-9]", "", cls.__name__.lower()).endswith(name)


def _bit_bytes(bits):
    return [int(bits[index:index + 8].ljust(8, "0"), 2) for index in range(0, len(bits), 8)]


def _chars(values, kind):
    text = "".join(chr(int(value) & 0xFF) for value in values)
    return text.rstrip("\x00") if kind == "IA5String" else text.rstrip("\x00")


def _bits(values, count):
    """Render packed bytes as a bit text; *count* is a number of bits (or 0)."""
    text = "".join(f"{int(value) & 0xFF:08b}" for value in values)
    return text[:count] if count else text


def _enum_member(enum_type, name):
    for member in enum_type:
        if member.name == name:
            return member
    if name in enum_type.__members__:
        return enum_type[name]
    try:
        return enum_type(int(name))
    except (TypeError, ValueError):
        return next(iter(enum_type))


def build(cls, node):
    """Build a generated instance from one value-node dict."""
    if cls is None:
        raise ValueError("Cannot construct a value for an unresolved generated type")
    node = node if isinstance(node, dict) else {}
    node_kind = str(node.get("kind", "")).upper()
    text = str(node.get("value", "")).strip()
    children = node.get("children") or []

    if _fields(cls) == ["val"]:
        return cls(_enum_member(_hints(cls)["val"], text))
    if issubclass(cls, enum.IntEnum):
        return _enum_member(cls, text)
    if issubclass(cls, bool):
        return cls(text.upper() != "FALSE")
    if issubclass(cls, int):
        return cls(int(text or "0"))
    if issubclass(cls, float):
        return cls(float(text or "0"))

    # Inspect annotations, not dataclasses.fields(): enum members such as
    # ``BodyInUse.num`` make some generated fields resolve to plain int, and a
    # CHOICE must be recognised before relying on dataclass metadata.
    hints = _hints(cls)
    fields = _fields(cls)
    choice_name = str(node.get("name", ""))
    if "kind" in hints and "data" in hints:
        # ``choice_name`` is the alternative label carried by the node; it must
        # not overwrite the ``kind`` discriminator used by the rest of build().
        # A CHOICE node may itself carry the alternative as its kind (raw
        # node), or be a wrapper whose single child is the alternative.
        node_kind = str(node.get("kind", "")).upper()
        if node_kind == "CHOICE" or node_kind == "SEQUENCE":
            # Wrapper node: its single child names the alternative.
            choice_name = str(children[0].get("name", "")) if children else ""
        elif not choice_name:
            # Raw shape: "kind" is the alternative itself.
            choice_name = str(node.get("kind", ""))
        in_use_type = hints.get("kind")
        in_use = getattr(cls, choice_name, None)
        if in_use is None:
            in_use = getattr(in_use_type, choice_name, None)
        if in_use is None:
            names = ", ".join(item.name for item in in_use_type) if isinstance(in_use_type, type) else "?"
            raise ValueError(f"Unknown {cls.__name__} alternative {choice_name!r}; expected one of {names}")
        data_hint = hints.get("data")
        candidates = [item for item in _present(data_hint)]
        payload_cls = next((item for item in candidates if _matches(item, choice_name)), None)
        data_hint = _field_type(hints.get("data"))
        if payload_cls is None and data_hint is not None and data_hint is not type(None):
            payload_cls = data_hint
        payload = children[0] if children else {}
        data = build(payload_cls, payload) if payload else None
        return cls(kind=in_use, data=data)

    if "arr" in fields:
        n_count = "n_count" in fields
        if node_kind == "STRING" and "arr" in fields:
            encoded = text.encode("ascii", "replace")[:255]
            return cls(n_count=len(encoded), arr=list(encoded)) if "n_count" in fields else cls(arr=list(encoded))
        if node_kind == "OCTET_STRING":
            digits = re.sub(r"\s+", "", text)
            digits = digits if len(digits) % 2 == 0 else "0" + digits
            values = list(bytes.fromhex(digits))
            return cls(n_count=len(values), arr=values) if n_count else cls(arr=values)
        if node_kind == "BIT_STRING":
            bits = re.sub(r"[^01]", "", text)
            values = _bit_bytes(bits)
            return cls(n_count=len(bits), arr=values) if n_count else cls(arr=values)
        element = _field_type(hints.get("arr"))
        values = [build(element, child) for child in children]
        return cls(n_count=len(values), arr=values) if n_count else cls(arr=values)

    if not fields:
        return cls()
    by_name = {str(child.get("name", "")): child for child in children}
    optional = {name for name, hint in hints.items() if _optional(hint)}
    arguments = {}
    for name in fields:
        child = by_name.get(name)
        if child is None:
            if name in optional:
                arguments[name] = None
            continue
        arguments[name] = build(_field_type(hints.get(name)), child)
    return cls(**arguments)


DECLARED_BITS = None
DECLARED_KINDS: dict = {}
_STRING = None


def _has_variable_bits(instance):
    fields = _fields(type(instance))
    return "n_count" in fields and _BIT.search(str(_hints(type(instance)).get("arr", "")))


def to_node(instance, declared=None, variant="", hint=None, path=""):
    """Convert a decoded generated instance into a value-node dict."""
    if instance is None:
        return None
    cls = type(instance)
    if isinstance(instance, enum.IntEnum):
        return {"kind": "ENUMERATED", "value": instance.name, "children": []}
    if isinstance(instance, bool):
        return {"kind": "BOOLEAN", "value": "TRUE" if instance else "FALSE", "children": []}
    if isinstance(instance, int):
        return {"kind": "INTEGER", "value": str(int(instance)), "children": []}
    if isinstance(instance, float):
        return {"kind": "REAL", "value": repr(float(instance)), "children": []}
    if isinstance(instance, (bytes, bytearray)):
        return {"kind": "OCTET_STRING", "value": bytes(instance).hex().upper(), "children": []}
    if isinstance(instance, str):
        return {"kind": "STRING", "value": instance, "children": []}
    if not dataclasses.is_dataclass(instance):
        return {"kind": "NULL", "value": "NULL", "children": []}

    hints = _hints(cls)
    fields = _fields(cls)
    if fields == ["val"]:
        return {"kind": "ENUMERATED", "value": instance.val.name, "children": []}
    if "kind" in hints and "data" in hints:
        alternative = instance.kind.name
        payload = to_node(instance.data, None, alternative)
        payload = payload or {"kind": "NULL", "value": "NULL", "children": []}
        payload["name"] = alternative
        return {"kind": "CHOICE", "value": "", "children": [payload]}
    if "arr" in fields:
        values = list(instance.arr)
        path_kind = path or ""
        fixed = "n_count" not in fields
        # n_count is a bit count for BIT STRING but an element count otherwise.
        bit_count = int(getattr(instance, "n_count", 0)) if _BIT.search(str(hint or "")) \
            or variant == "bit" else 0
        count = len(values) if fixed else int(getattr(instance, "n_count", len(values)))
        if path_kind in ("IA5String", "NumericString"):
            return {"kind": "STRING", "value": _chars(values, path_kind), "children": []}
        if variant == "bit" or path_kind == "BIT_STRING" or _BIT.search(str(hint or "")) and not path_kind:
            bits = _bits(values, bit_count)
            # Variable BIT STRINGs carry their exact bit count; fixed ones carry
            # no metadata, so the editor passes the declared SIZE as bit_length.
            if bit_count:
                bits = bits[:bit_count]
            elif DECLARED_BITS:
                bits = bits[:DECLARED_BITS]
            return {"kind": "BIT_STRING", "value": bits, "children": []}
        if variant == "octet" or path_kind == "OCTET_STRING":
            return {"kind": "OCTET_STRING", "value": bytes(values).hex().upper(), "children": []}
        if not path_kind and not _SEQUENCE_OF.search(str(hint or "")) and fixed:
            return {"kind": "OCTET_STRING", "value": bytes(values).hex().upper(), "children": []}
        if fixed and path_kind not in ("SEQUENCE_OF",):
            return {"kind": "OCTET_STRING", "value": bytes(values).hex().upper(), "children": []}
        return {"kind": "SEQUENCE_OF", "value": "",
                "children": [to_node(item) for item in values[:count]]}
    if not fields:
        return {"kind": "NULL", "value": "NULL", "children": []}

    result = []
    for name in fields:
        item = getattr(instance, name)
        if item is None:
            continue
        hint = str(hints.get(name, ""))
        child_kind = DECLARED_KINDS.get(name, "")
        variant = "bit" if child_kind == "BIT_STRING" or (not child_kind and _BIT.search(hint)) \
            else "octet" if child_kind == "OCTET_STRING" or (not child_kind and _OCTET.search(hint)) else ""
        # A VARIABLE SIZE BIT STRING requires FIELD-TYPE; a fixed one does not.
        bit_length = DECLARED_BITS if _has_variable_bits(item) else None
        child = to_node(item, bit_length, variant, hint, child_kind)
        if child is not None:
            child["name"] = name
            result.append(child)
    return {"kind": "SEQUENCE", "value": "", "children": result}


def _load(payload):
    sys.path.insert(0, payload["out"])
    module = importlib.import_module(payload["module_path"])
    runtime = importlib.import_module("asn1pylib.asn1python")
    return getattr(module, payload["root_class"]), runtime


def encode(payload):
    cls, runtime = _load(payload)
    instance = build(cls, payload["value"])
    rules = payload["encoding"]
    if rules == "uper":
        encoder = runtime.UPEREncoder.empty()
        instance.encode_uper(encoder)
        data, bits = bytes(encoder.get_bitstream_buffer()), encoder.bit_index
    elif rules == "acn":
        encoder = runtime.ACNEncoder.empty()
        instance.encode_acn(encoder)
        data, bits = bytes(encoder.get_bitstream_buffer()), encoder.bit_index
    elif rules == "xer":
        encoder = runtime.XEREncoder.empty()
        instance.encode_xer(encoder)
        data = encoder.get_xml().encode("utf-8")
        bits = len(data) * 8
    else:
        raise ValueError(f"Unknown encoding {rules!r}")
    return {"ok": True, "hex": data.hex(), "bits": bits, "encoding": rules,
            "text": data.decode("utf-8", "replace") if rules == "xer" else ""}


def decode(payload):
    cls, runtime = _load(payload)
    data = bytes.fromhex(payload["hex"])
    rules = payload["encoding"]
    if rules == "uper":
        decoder = runtime.UPERDecoder.from_buffer(bytearray(data))
        instance = cls.decode_uper(decoder)
        consumed, remaining = decoder.bit_index, decoder.remaining_bits
    elif rules == "acn":
        decoder = runtime.ACNDecoder.from_buffer(bytearray(data))
        instance = cls.decode_acn(decoder)
        consumed, remaining = decoder.bit_index, decoder.remaining_bits
    elif rules == "xer":
        decoder = runtime.XERDecoder.from_buffer(bytearray(data))
        instance = cls.decode_xer(decoder)
        consumed, remaining = len(data) * 8, 0
    else:
        raise ValueError(f"Unknown encoding {rules!r}")
    global DECLARED_BITS, DECLARED_KINDS
    DECLARED_BITS = payload.get("bit_length")
    DECLARED_KINDS = payload.get("declared_kinds") or {}
    return {"ok": True, "value": to_node(instance, None, payload.get("root_variant", "")),
            "encoding": rules, "bits": consumed, "remaining_bits": remaining}


def main():
    request = json.loads(sys.stdin.read())
    try:
        result = encode(request) if request.get("action") == "encode" else decode(request)
    except Exception as exc:  # Return generated code errors verbatim to the editor.
        import traceback
        message = f"{type(exc).__name__}: {exc}"
        if isinstance(exc, NameError):
            message += (" — asn1scc's generated Python code refers to a type it did "
                        "not generate; change the model or use the generated C backend.")
        result = {"ok": False, "error": message, "trace": traceback.format_exc(limit=6)}
    sys.stdout.write(json.dumps(result))


if __name__ == "__main__":
    main()
