# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
#!/usr/bin/env python3
"""Optional integration check: compile representative editor exports with asn1scc.

Run from the repository root:
    PYTHONPATH=contrib/icd_studio python3 contrib/icd_studio/tests/compiler_matrix.py

Set ASN1SCC to override compiler discovery. No network or package installation.
"""
from __future__ import annotations

import os
from pathlib import Path
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[1]
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

from exporter import export_acn, export_asn1, estimate_layout  # noqa: E402
from model import Project, TypeDefinition, create_field, demo_project  # noqa: E402
from ui.compiler import find_compiler  # noqa: E402
from validation import ERROR, validate_project  # noqa: E402


def compile_project(compiler: Path, project: Project, directory: Path, name: str, acn_v2: bool = False) -> None:
    errors = [i.message for i in validate_project(project) if i.severity == ERROR]
    if errors:
        raise AssertionError(f"{name}: editor validation errors: {errors}")
    asn1 = directory / f"{name}.asn1"
    acn = directory / f"{name}.acn"
    asn1.write_text(export_asn1(project), encoding="utf-8")
    acn.write_text(export_acn(project), encoding="utf-8")
    out = directory / f"{name}-out"
    command = [str(compiler), "-c", "-ACN", "-fp", "AUTO"]
    if acn_v2:
        command.append("--acn-v2")
    command.extend(["-o", str(out), str(asn1), str(acn)])
    result = subprocess.run(command, capture_output=True, text=True, timeout=60)
    if result.returncode:
        raise AssertionError(
            f"{name}: asn1scc exited {result.returncode}\n{result.stdout}\n{result.stderr}\n"
            f"--- {asn1} ---\n{asn1.read_text()}\n--- {acn} ---\n{acn.read_text()}"
        )
    print(f"PASS {name}")


def scalar_matrix() -> Project:
    root = create_field("SEQUENCE", "ScalarMatrix")
    root.children = [
        create_field("NULL", "sync", properties={"pattern": "'A5 5A'H"}),
        create_field("INTEGER", "unsigned", properties={"min": "0", "max": "65535", "encoding": "pos-int", "size": "16", "endianness": "little"}),
        create_field("INTEGER", "signed", properties={"min": "-32768", "max": "32767", "encoding": "twos-complement", "size": "16"}),
        create_field("INTEGER", "decimal", properties={"min": "0", "max": "9999", "encoding": "BCD", "size": "16"}),
        create_field("INTEGER", "ascii", properties={"min": "-999", "max": "999", "encoding": "ASCII", "size": "32"}),
        create_field("REAL", "voltage", properties={"min": "0.0", "max": "15.5", "encoding": "IEEE754-1985-32", "endianness": "little"}),
        create_field("REAL", "scaled", properties={"min": "0.0", "max": "10.0", "encoding": "pos-int", "size": "16"}),
        create_field("BOOLEAN", "enabled", properties={"true_value": "'1'B", "false_value": "'0'B"}),
    ]
    enum = create_field("ENUMERATED", "mode", properties={"encoding": "pos-int", "size": "8", "encode_values": True})
    enum.set_enum_values([{"name": "idle", "value": 0}, {"name": "active", "value": 5}, {"name": "debug", "value": 10}])
    root.children.append(enum)
    root.children.extend([
        create_field("IA5String", "label", properties={"min_length": 1, "max_length": 8, "encoding": "ASCII", "length_mode": "null_terminated", "size": "null-terminated"}),
        create_field("NumericString", "digits", properties={"min_length": 2, "max_length": 2}),
        create_field("OCTET_STRING", "payload", properties={"min_count": 0, "max_count": 16}),
        create_field("BIT_STRING", "flags", properties={"min_count": 3, "max_count": 3}),
    ])
    return Project("ScalarMatrix", [TypeDefinition(name="ScalarMatrix", root=root, pdu=True)])


def structure_matrix() -> Project:
    element = create_field("SEQUENCE", "Element")
    element.children = [
        create_field("INTEGER", "id", properties={"min": "0", "max": "15", "encoding": "pos-int", "size": "4"}),
        create_field("INTEGER", "value", properties={"min": "0", "max": "255", "encoding": "pos-int", "size": "8"}),
    ]
    repeated = create_field("SEQUENCE_OF", "elements", properties={"min_count": 1, "max_count": 3})
    repeated.children = [create_field("REFERENCE", "element", reference_name="Element")]
    choice = create_field("CHOICE", "body")
    choice.children = [
        create_field("NULL", "none"),
        create_field("INTEGER", "number", properties={"min": "0", "max": "255", "encoding": "pos-int", "size": "8"}),
        create_field("BOOLEAN", "flag"),
    ]
    root = create_field("SEQUENCE", "StructureMatrix")
    root.children = [
        create_field("INTEGER", "small", properties={"min": "0", "max": "3", "encoding": "pos-int", "size": "2"}),
        repeated,
        create_field("BOOLEAN", "optionalFlag", optional=True),
        create_field("INTEGER", "aligned", properties={"min": "0", "max": "65535", "encoding": "pos-int", "size": "16", "align": "byte"}),
        choice,
        create_field("ACN_NULL", "trailer", properties={"pattern": "'FF'H"}),
    ]
    return Project("StructureMatrix", [
        TypeDefinition(name="Element", root=element),
        TypeDefinition(name="StructureMatrix", root=root, pdu=True),
    ])


def advanced_matrix() -> Project:
    enum = create_field("ENUMERATED", "Mode", properties={
        "encoding": "pos-int", "size": "8", "encode_values": True,
        "enum_acn_values": {"idle": 7, "active": 8},
    })
    enum.set_enum_values([
        {"name": "idle", "value": 0}, {"name": "active", "value": 1}, {"name": "debug", "value": 2},
    ])
    item_root = create_field("SEQUENCE", "Item", children=[
        create_field("OCTET_STRING", "data", properties={
            "min_count": 1, "max_count": 4, "length_mode": "external", "external_field": "len", "size": "len",
        })
    ])
    item = TypeDefinition(name="Item", root=item_root, parameters=[{"type_name": "INTEGER", "name": "len"}])
    repeated = create_field("SEQUENCE_OF", "items", properties={
        "min_count": 0, "max_count": 4, "length_mode": "external", "external_field": "count", "size": "count",
    }, element_arguments=["len"])
    repeated.children = [create_field("REFERENCE", "", reference_name="Item")]
    root = create_field("SEQUENCE", "AdvancedMatrix", children=[
        create_field("REFERENCE", "mode", reference_name="Mode"),
        create_field("ACN_INTEGER", "len", properties={"min": "1", "max": "4", "encoding": "pos-int", "size": "8"}),
        create_field("ACN_INTEGER", "count", properties={"min": "0", "max": "4", "encoding": "pos-int", "size": "8"}),
        repeated,
    ])
    return Project("AdvancedMatrix", [
        TypeDefinition(name="Mode", root=enum), item,
        TypeDefinition(name="AdvancedMatrix", root=root, pdu=True),
    ])


def main() -> int:
    compiler = find_compiler()
    if compiler is None:
        print("SKIP: asn1scc not found; set ASN1SCC or add it to PATH")
        return 2
    print(f"Compiler: {compiler}")
    with tempfile.TemporaryDirectory(prefix="asn1-editor-matrix-") as tmp:
        directory = Path(tmp)
        for name, project in (
            ("Telemetry", demo_project()),
            ("ScalarMatrix", scalar_matrix()),
            ("StructureMatrix", structure_matrix()),
        ):
            compile_project(compiler, project, directory, name)
        compile_project(compiler, advanced_matrix(), directory, "AdvancedMatrix", acn_v2=True)
        # Compare a simple fixed packet's estimate with compiler ICD metadata.
        project = structure_matrix()
        definition = project.find_type("StructureMatrix")
        info = estimate_layout(definition, project)
        print(f"StructureMatrix editor estimate: {info.min_bits}..{info.max_bits} bits (planning estimate)")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
