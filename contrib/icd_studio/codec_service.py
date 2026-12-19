# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Encode/decode messages with asn1scc's generated Python backend.

The service renders a self-contained ASN.1/ACN pair for one root type, compiles
it with ``asn1scc -python -uPER -ACN -XER`` into a private temporary directory,
and runs :mod:`codec_runner` in a child interpreter. Nothing is downloaded and
the editor never imports generated code into its own process.

Supported example scripts: uPER (``uper``), ACN (``acn``) and XER (``xer``).
"""
from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
import tempfile
from dataclasses import dataclass
from pathlib import Path

try:
    from .model import (
        ACN_ONLY_KINDS, Field, ModuleDefinition, Project, TypeDefinition,
        demo_project,
    )
    from .ui.compiler import find_compiler
    from .values import ValueModelError, ValueNode
except ImportError:  # pragma: no cover - direct script imports
    from model import (  # type: ignore
        ACN_ONLY_KINDS, Field, ModuleDefinition, Project, TypeDefinition,
        demo_project,
    )
    from ui.compiler import find_compiler  # type: ignore
    from values import ValueModelError, ValueNode  # type: ignore

ENCODINGS = ("uper", "acn", "xer")
ENCODING_LABELS = {
    "uper": "uPER (unaligned PER)",
    "acn": "ACN",
    "xer": "XER (XML)",
}
_SUFFIXES = {"uper": "", "acn": "", "xer": ""}


class CodecError(RuntimeError):
    """A message could not be compiled, encoded or decoded."""


@dataclass(frozen=True)
class CodecResult:
    ok: bool
    encoding: str
    hex: str = ""
    bits: int = 0
    text: str = ""
    value: ValueNode | None = None
    remaining_bits: int = 0
    error: str = ""
    compiler: str = ""


class MessageCodec:
    """Generated Python backend for one root type, cached per model revision."""

    def __init__(self, timeout: int = 120):
        self.timeout = timeout
        self._cache: dict[tuple, Path] = {}

    # ------------------------------------------------------------ rendering
    @staticmethod
    def _safe_module_name(name: str) -> str:
        return "".join(char if char.isascii() and char.isalnum() else "_" for char in name)

    def _render(self, project: Project, module: ModuleDefinition,
                definition: TypeDefinition) -> tuple[str, str, str, str]:
        """Return (module_path, root_class, asn1_text, acn_text)."""
        view = Project(modules=[_detached(project, module)])
        selected = view.modules[0]
        selected.name = self._safe_module_name(selected.name) or "Root"
        selected.imports = []
        selected.exports = ["ALL"]
        selected.value_exports = []
        selected.value_assignments = []
        selected.assignment_order = [entry for entry in selected.assignment_order
                                     if entry.get("kind") == "type" and entry.get("id") == definition.id]
        selected.acn_assignment_order = [entry for entry in selected.acn_assignment_order
                                         if entry.get("kind") == "type" and entry.get("id") == definition.id]
        target = next((item for item in selected.types if item.name == definition.name), None)
        if target is None:
            raise CodecError(f"Type {definition.name} is not in module {module.name}")
        # Keep the root and every type it transitively references so the
        # generated module still compiles without unrelated assignments.
        keep = {id(target)}
        pending = [target]
        while pending:
            current = pending.pop()
            for node in current.root.walk():
                if node.kind != "REFERENCE":
                    continue
                referenced = next((item for item in selected.types
                                   if item.name == node.reference_name.rsplit(".", 1)[-1]
                                   and "." not in node.reference_name), None)
                if referenced is not None and id(referenced) not in keep:
                    keep.add(id(referenced))
                    pending.append(referenced)
        selected.types = [item for item in selected.types if id(item) in keep]
        target.parameters = []
        for active in view.modules:
            active.mark_structured_edit("both")
        view.set_current_module(selected.id)

        from exporter import export_module_acn, export_module_asn1
        asn1 = export_module_asn1(view, selected)
        acn = export_module_acn(view, selected)
        module_path = f"asn1pylib.asn1src.{selected.name}"
        return module_path, _generated_class_name(target.root, target.name), asn1, acn

    # ------------------------------------------------------------- compile
    def _compile(self, key: tuple, asn1: str, acn: str) -> Path:
        cached = self._cache.get(key)
        if cached is not None and (cached / "asn1pylib").is_dir():
            return cached
        compiler = find_compiler()
        if compiler is None:
            raise CodecError("asn1scc was not found; message encoding needs the local compiler")
        directory = Path(tempfile.mkdtemp(prefix="asn1-editor-codec-"))
        module_name = key[2]
        source = directory / f"{module_name}.asn1"
        source.write_text(asn1, encoding="utf-8")
        command = [str(compiler), "-python", "-o", str(directory),
                   "-uPER", "-ACN", "-XER", str(source)]
        if acn.strip() and key[3]:
            acn_path = directory / f"{module_name}.acn"
            acn_path.write_text(acn, encoding="utf-8")
            # Regenerate now that ACN exists so ACN functions use its encoding.
            source_acn = directory / f"{module_name}.acn"
            command.append(str(source_acn))
        result = subprocess.run(command, capture_output=True, text=True, timeout=self.timeout)
        if result.returncode != 0 or not (directory / "asn1pylib").is_dir():
            detail = (result.stderr or result.stdout or "").strip()
            shutil.rmtree(directory, ignore_errors=True)
            raise CodecError(f"asn1scc Python backend failed: {detail[:2000]}")
        self._cache[key] = directory
        return directory

    def _request(self, request: dict, compiler: str) -> dict:
        request["out"] = str(compiler)
        runner = Path(__file__).with_name("codec_runner.py")
        environment = dict(os.environ)
        environment["PYTHONPATH"] = os.pathsep.join(
            [str(compiler)] + ([environment["PYTHONPATH"]] if environment.get("PYTHONPATH") else [])
        )
        env_python = environment.get("PYTHONDONTWRITEBYTECODE")
        environment["PYTHONDONTWRITEBYTECODE"] = "1"
        try:
            result = subprocess.run(
                [sys.executable, "-B", str(runner)],
                input=json.dumps(request), capture_output=True, text=True,
                timeout=self.timeout, env=environment,
            )
        except subprocess.TimeoutExpired as exc:
            raise CodecError(f"Python backend timed out after {self.timeout}s") from exc
        finally:
            if env_python is None:
                environment.pop("PYTHONDONTWRITEBYTECODE", None)
            else:
                environment["PYTHONDONTWRITEBYTECODE"] = env_python
        try:
            data = json.loads(result.stdout)
        except json.JSONDecodeError as exc:
            detail = (result.stderr or result.stdout or "").strip()
            raise CodecError(f"Python backend returned no result: {detail[:2000]}") from exc
        return data

    def _prepare(self, project: Project, module: ModuleDefinition,
                 definition: TypeDefinition):
        module_path, root_class, asn1, acn = self._render(project, module, definition)
        key = (module.id, definition.id, module_path.rsplit(".", 1)[-1], bool(acn.strip()),
               asn1, acn)
        compiler = self._compile(key, asn1, acn)
        return compiler, module_path, root_class

    # ---------------------------------------------------------------- API
    def encode(self, project: Project, module: ModuleDefinition, definition: TypeDefinition,
               value: ValueNode, encoding: str) -> CodecResult:
        if encoding not in ENCODINGS:
            raise CodecError(f"Unknown encoding {encoding!r}")
        try:
            compiler, module_path, root_class = self._prepare(project, module, definition)
            data = self._request({
                "action": "encode", "module_path": module_path, "root_class": root_class,
                "encoding": encoding, "value": value.to_dict(),
            }, compiler)
        except CodecError as exc:
            return CodecResult(False, encoding, error=str(exc))
        if not data.get("ok"):
            return CodecResult(False, encoding, error=data.get("error", "encoding failed"))
        return CodecResult(True, encoding, hex=data.get("hex", ""), bits=int(data.get("bits", 0)),
                           text=data.get("text", ""))

    def decode(self, project: Project, module: ModuleDefinition, definition: TypeDefinition,
               encoded: str, encoding: str) -> CodecResult:
        if encoding not in ENCODINGS:
            raise CodecError(f"Unknown encoding {encoding!r}")
        payload = _hex_bytes(encoded, encoding)
        try:
            compiler, module_path, root_class = self._prepare(project, module, definition)
            data = self._request({
                "action": "decode", "module_path": module_path, "root_class": root_class,
                "encoding": encoding, "hex": payload.hex(),
                "root_variant": _root_variant(definition.root),
                "bit_length": _bit_length(definition.root),
                "declared_kinds": _declared_kinds(definition.root),
            }, compiler)
        except CodecError as exc:
            return CodecResult(False, encoding, error=str(exc))
        if not data.get("ok"):
            return CodecResult(False, encoding, error=data.get("error", "decoding failed"))
        try:
            node = _value_node(data["value"])
        except (KeyError, TypeError, ValueError) as exc:
            return CodecResult(False, encoding, error=f"Decoded value is not editable: {exc}")
        return CodecResult(True, encoding, hex=payload.hex(), bits=int(data.get("bits", 0)),
                           value=node, remaining_bits=int(data.get("remaining_bits", 0)))


def _generated_class_name(root: Field, fallback: str) -> str:
    """Top-level class name in the generated Python module.

    A named type compiles to a class of the same name, but an inline
    SEQUENCE OF (or similar) gets a type-assignment wrapper class; for an
    anonymous root asn1scc uses the wrapper class name derived from the root.
    """
    name = root.name or fallback
    return "".join(char if char.isascii() and (char.isalnum() or char == "_") else "_"
                   for char in name)


def _value_node(raw: dict) -> ValueNode:
    """Build editor ValueNodes (with fresh ids) from the runner's plain dicts."""
    node = ValueNode(
        kind=str(raw.get("kind", "NULL")),
        value=str(raw.get("value", "")),
        name=str(raw.get("name", "")),
        reference_module=str(raw.get("reference_module", "")),
    )
    node.children = [_value_node(child) for child in raw.get("children") or []]
    return node


def _detached(project: Project, module: ModuleDefinition) -> ModuleDefinition:
    import copy
    return copy.deepcopy(module)


def _declared_kinds(root: Field) -> dict:
    """Map each top-level component to the ASN.1 kind declared by the editor.

    Generated string, BIT STRING and OCTET STRING classes all expose
    ``arr: List[int]``; this map lets the runner restore the right value kind.
    """
    kinds = {}
    for child in root.children:
        target = child
        kind = target.kind
        if kind == "REFERENCE":
            # The generated class is the referenced one; keep the declared kind
            # by name only when it is a primitive. Containers are inferred.
            kind = ""
        kinds[child.name] = kind if kind else ""
    return kinds


def _root_variant(field: Field) -> str:
    return "bit" if field.kind == "BIT_STRING" else "octet" if field.kind == "OCTET_STRING" else ""


def _bit_length(field: Field) -> int:
    """Declared SIZE of the root when it is a BIT STRING (0 when not fixed)."""
    if field.kind != "BIT_STRING":
        return 0
    minimum, maximum = field.get_min().strip(), field.get_max().strip()
    if minimum and minimum == maximum and minimum.isdigit():
        return int(minimum)
    return 0


def _hex_bytes(text: str, encoding: str) -> bytes:
    value = text.strip()
    if encoding == "xer":
        # XER is text; accept either XML or a hex dump. A leading '<' means XML.
        if value.startswith("<"):
            return value.encode("utf-8")
        value = "".join(value.split())
        try:
            return bytes.fromhex(value)
        except ValueError as exc:
            raise CodecError("Enter XER as XML text or hexadecimal bytes") from exc
    value = value.replace("0x", "").replace("0X", "")
    value = "".join(char for char in value if not char.isspace())
    if value.startswith(("<",)):
        raise CodecError(f"{encoding.upper()} expects hexadecimal bytes")
    try:
        data = bytes.fromhex(value)
    except ValueError as exc:
        raise CodecError("Encoded data must be hexadecimal (whitespace is ignored)") from exc
    if not data:
        raise CodecError("Encoded data is empty")
    return data


__all__ = [
    "CodecError", "CodecResult", "ENCODINGS", "ENCODING_LABELS", "MessageCodec",
]
