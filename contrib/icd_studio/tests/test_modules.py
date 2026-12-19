# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Multi-module model, IMPORTS/EXPORTS, export and compiler integration."""
from __future__ import annotations

import copy
import json
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))
TESTS = Path(__file__).resolve().parent
if str(TESTS) not in sys.path:
    sys.path.insert(0, str(TESTS))

from exporter import (  # noqa: E402
    ExportError, estimate_layout, export_all, export_module_acn,
    export_module_asn1, export_modules,
)
from model import ModuleDefinition, Project, TypeDefinition, create_field, demo_project  # noqa: E402
from module_fixtures import compiler_available, two_module_project  # noqa: E402
from ui.compiler import find_compiler, run_validation  # noqa: E402
from validation import ERROR, validate_project  # noqa: E402


def errors(project):
    return [issue.message for issue in validate_project(project) if issue.severity == ERROR]


class MultiModuleTests(unittest.TestCase):
    def test_legacy_single_module_schema_is_preserved(self):
        project = demo_project()
        data = project.to_dict()
        self.assertEqual(data["version"], 1)
        self.assertIn("module_name", data)
        self.assertNotIn("modules", data)
        loaded = Project.from_json(project.to_json())
        self.assertEqual(loaded.to_dict(), data)
        self.assertEqual(len(loaded.modules), 1)

    def test_two_module_json_roundtrip_and_active_module(self):
        project = two_module_project()
        data = project.to_dict()
        self.assertEqual(data["version"], 2)
        self.assertEqual(len(data["modules"]), 2)
        self.assertEqual(data["active_module_id"], project.current_module.id)
        loaded = Project.from_json(project.to_json())
        self.assertEqual(loaded.to_dict(), data)
        self.assertEqual(loaded.module_name, "Packet")
        self.assertIs(loaded.find_type("Common.Channel"), loaded.modules[0].types[0])
        clone = loaded.clone(new_ids=True)
        self.assertEqual(clone.module_name, "Packet")
        self.assertNotEqual(clone.current_module.id, loaded.current_module.id)

    def test_imports_exports_and_unqualified_asn1_reference(self):
        project = two_module_project()
        common = export_module_asn1(project, "Common")
        packet = export_module_asn1(project, "Packet")
        self.assertIn("EXPORTS Channel;", common)
        self.assertIn("Channel FROM Common;", packet)
        self.assertIn("channel Channel", packet)
        self.assertNotIn("channel Common.Channel", packet)
        self.assertNotIn("IMPORTS", common)
        self.assertIn("Msg []", export_module_acn(project, "Packet"))
        self.assertEqual(errors(project), [])

    def test_import_is_derived_even_without_explicit_metadata(self):
        project = two_module_project()
        project.current_module.imports.clear()
        packet = export_module_asn1(project, "Packet")
        self.assertIn("Channel FROM Common;", packet)
        project.ensure_import("Common.Channel", project.current_module)
        self.assertEqual(project.current_module.imports,
                         [{"module": "Common", "types": ["Channel"]}])
        project.ensure_import("Common.Channel", project.current_module)
        self.assertEqual(len(project.current_module.imports[0]["types"]), 1)

    def test_cross_module_layout_and_duplicate_local_type_names(self):
        project = two_module_project()
        other = ModuleDefinition(name="Other", types=[
            TypeDefinition(name="Channel", root=create_field("SEQUENCE", "Channel", children=[
                create_field("INTEGER", "wide", properties={
                    "min": "0", "max": "65535", "encoding": "pos-int", "size": "16",
                }),
            ])),
        ])
        project.modules.append(other)
        self.assertEqual(errors(project), [])
        self.assertEqual(estimate_layout(project.current_module.types[0], project).min_bits, 8)
        project.current_module.types[0].root.children[0].reference_name = "Other.Channel"
        self.assertEqual(estimate_layout(project.current_module.types[0], project).min_bits, 16)

    def test_invalid_import_export_and_duplicate_default_filename(self):
        project = two_module_project()
        project.current_module.imports = [{"module": "Missing", "types": ["Nope"]}]
        project.modules[0].exports = ["MissingType"]
        messages = errors(project)
        self.assertTrue(any("Unknown imported module" in message for message in messages))
        self.assertTrue(any("Unknown exported type" in message for message in messages))
        project = two_module_project()
        project.modules[1].name = "Common"
        self.assertTrue(any("Module names must be unique" in message for message in errors(project)))
        project = two_module_project()
        project.modules[1].asn1_filename = "Common.asn1"
        self.assertTrue(any("Duplicate or invalid output filename" in message for message in errors(project)))
        with self.assertRaises(ExportError):
            export_modules(project)

    def test_duplicate_imports_are_merged_and_invalid_exports_rejected(self):
        project = two_module_project()
        project.current_module.imports.append({"module": "Common", "types": ["Channel"]})
        packet = export_module_asn1(project, "Packet")
        self.assertEqual(packet.count("Channel FROM Common"), 1)
        self.assertTrue(any("Duplicate IMPORTS rule" in issue.message
                            for issue in validate_project(project)))
        project = two_module_project()
        project.current_module.exports = ["ALL", "Msg"]
        self.assertTrue(any("EXPORTS ALL cannot be combined" in message
                            for message in errors(project)))

    def test_cross_module_cycle_is_rejected(self):
        project = two_module_project()
        project.modules[0].types[0].root.children.append(
            create_field("REFERENCE", "message", reference_name="Packet.Msg")
        )
        self.assertTrue(any("Reference cycle" in message for message in errors(project)))

    def test_export_all_uses_custom_filenames(self):
        project = two_module_project()
        project.modules[0].asn1_filename = "common-types.asn1"
        project.modules[0].acn_filename = "common-types.acn"
        with tempfile.TemporaryDirectory() as directory:
            paths = export_all(project, directory)
            self.assertEqual(len(paths), 2)
            self.assertEqual(paths[0][0].name, "common-types.asn1")
            self.assertEqual(paths[0][1].name, "common-types.acn")
            self.assertTrue(all(path.is_file() for pair in paths for path in pair))

    def test_external_acn_parameter_type_generates_qualified_syntax(self):
        project = two_module_project()
        kind = create_field("ENUMERATED", "SelectorKind")
        kind.set_enum_values([{"name": "a", "value": 0}, {"name": "b", "value": 1}])
        kind.set("encoding", "pos-int")
        kind.set_size(8)
        owner = ModuleDefinition(name="SelectorKind", types=[
            TypeDefinition(name="SelectorKind", root=kind),
        ])
        choice = create_field("CHOICE", "Window", children=[
            create_field("INTEGER", "a", properties={"min": "0", "max": "255"}),
            create_field("BOOLEAN", "b"),
        ])
        choice.set("determinant", "type")
        consumer = ModuleDefinition(name="Test", types=[
            TypeDefinition(name="Window", root=choice, parameters=[
                {"type_name": "SelectorKind.SelectorKind", "name": "type"},
            ]),
        ])
        project = Project(modules=[owner, consumer])
        self.assertEqual(errors(project), [])
        asn1 = export_module_asn1(project, consumer)
        acn = export_module_acn(project, consumer)
        self.assertIn("SelectorKind FROM SelectorKind;", asn1)
        self.assertIn("Window <SelectorKind.SelectorKind:type> [determinant type]", acn)
        if compiler_available():
            result = run_validation(project, timeout=90)
            self.assertTrue(result["ok"], result)

    def test_non_exported_type_and_import_name_collision_are_rejected(self):
        project = two_module_project()
        project.modules[0].exports = ["AnotherType"]
        self.assertTrue(any("not listed in EXPORTS" in message for message in errors(project)))
        project = two_module_project()
        project.current_module.types.append(TypeDefinition(
            name="Channel", root=create_field("SEQUENCE", "Channel", children=[
                create_field("BOOLEAN", "local"),
            ]),
        ))
        self.assertTrue(any("collides with a local type" in message for message in errors(project)))

    @unittest.skipUnless(compiler_available(), "local asn1scc unavailable")
    def test_real_compiler_validates_all_module_files_together(self):
        project = two_module_project()
        result = run_validation(project, timeout=90)
        self.assertTrue(result["ok"], result)
        self.assertEqual(len(result["modules"]), 2)
        command = result["command"]
        suffixes = [Path(part).suffix for part in command[1:] if part.startswith("/")]
        self.assertEqual(suffixes, [".asn1", ".asn1", ".acn", ".acn"])
        with tempfile.TemporaryDirectory() as directory:
            paths = export_all(project, directory)
            files = [str(path) for pair in paths for path in pair]
            ordered = [name for name in files if name.endswith(".asn1")] + [
                name for name in files if name.endswith(".acn")
            ]
            completed = subprocess.run(
                [str(find_compiler()), "-ACN", "-fp", "AUTO", *ordered],
                capture_output=True, text=True, timeout=90,
            )
            self.assertEqual(completed.returncode, 0, completed.stdout + completed.stderr)


if __name__ == "__main__":
    unittest.main()
