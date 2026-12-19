# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Verify direct reuse of contrib/icd-generator.py for HTML and Excel."""
from __future__ import annotations

import os
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[1]
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))
TESTS = Path(__file__).resolve().parent
if str(TESTS) not in sys.path:
    sys.path.insert(0, str(TESTS))

from icd_export import (  # noqa: E402
    IcdExportError, ModuleSource, export_excel, export_html, load_icd_generator,
    prepare_document, prepare_project, render_excel, render_html,
    root_names_from_project, sources_from_project,
)
from model import demo_project  # noqa: E402
from module_fixtures import (  # noqa: E402
    compiler_available, openpyxl_available, two_module_project,
)


class IcdAdapterTests(unittest.TestCase):
    def test_generator_loads_original_hyphenated_file(self):
        generator = load_icd_generator()
        self.assertTrue(callable(generator.render_document))
        self.assertTrue(callable(generator.render_excel_document))
        self.assertTrue(callable(generator.compact_diagram_html))
        self.assertTrue(callable(generator.render_excel_compact_diagram))
        self.assertTrue(generator.__file__.endswith("icd-generator.py"))

    def test_pipeline_calls_original_renderers_not_editor_html(self):
        generator = mock.Mock()
        generator.run_asn1scc.return_value = ({"tables": [], "navOrder": []}, None)
        generator.make_document.return_value = "document"
        sources = [ModuleSource("M", "M DEFINITIONS ::= BEGIN END", "M DEFINITIONS ::= BEGIN END")]
        prepared = prepare_document(sources, ["Packet"], generator=generator)
        generator.run_asn1scc.assert_called_once()
        generator.make_document.assert_called_once()
        generator.render_document.return_value = "ORIGINAL HTML"
        self.assertEqual(render_html(prepared), "ORIGINAL HTML")
        generator.render_document.assert_called_once_with("document", None, ["Packet"])
        render_excel(prepared, Path(tempfile.gettempdir()) / "unused.xlsx")
        generator.render_excel_document.assert_called_once()

    def test_system_exit_becomes_ui_exception(self):
        generator = mock.Mock()
        generator.run_asn1scc.side_effect = SystemExit("compiler diagnostic")
        with self.assertRaisesRegex(IcdExportError, "compiler diagnostic"):
            prepare_document([ModuleSource("M", "a", "c")], generator=generator)

    def test_project_sources_include_every_module(self):
        project = two_module_project()
        sources = sources_from_project(project)
        self.assertEqual([source.name for source in sources], ["Common", "Packet"])
        self.assertIn("Channel FROM Common;", sources[1].asn1)
        self.assertEqual(root_names_from_project(project), ["Msg"])

    def test_ambiguous_pdu_names_are_rejected_and_no_pdu_means_all_tables(self):
        from model import ModuleDefinition, TypeDefinition, create_field
        project = two_module_project()
        project.modules[0].types[0].pdu = True
        project.modules[0].types[0].name = "Msg"
        with self.assertRaisesRegex(IcdExportError, "same-named types"):
            root_names_from_project(project)
        # A collision with an unflagged type is ambiguous too.
        project = two_module_project()
        project.modules[0].types[0].name = "Msg"
        project.modules[0].types[0].pdu = False
        with self.assertRaisesRegex(IcdExportError, "same-named types"):
            root_names_from_project(project)
        project = two_module_project()
        for definition in project.all_types():
            definition.pdu = False
        self.assertIsNone(root_names_from_project(project))

    @unittest.skipUnless(compiler_available(), "local asn1scc unavailable")
    def test_pdu_root_render_plan_and_excel_sheets_are_restricted(self):
        project = demo_project()
        prepared = prepare_project(project, timeout=90)
        self.assertEqual(prepared.root_names, ["TelemetryPacket"])
        plan = prepared.document.render_plan(prepared.root_names)
        self.assertEqual(
            [(table.name, is_root) for table, is_root in plan],
            [("TelemetryPacket", True), ("PayloadChoice", False)],
        )
        if openpyxl_available():
            from openpyxl import load_workbook
            with tempfile.TemporaryDirectory() as directory:
                target = render_excel(prepared, Path(directory) / "roots.xlsx")
                workbook = load_workbook(target, read_only=True)
                self.assertEqual(workbook.sheetnames, ["TelemetryPacket"])

    @unittest.skipUnless(compiler_available(), "local asn1scc unavailable")
    def test_real_html_uses_original_compact_diagram_markup(self):
        project = demo_project()
        prepared = prepare_project(project, timeout=90)
        actual = render_html(prepared)
        # Independently invoke the exact original generator entry points on the
        # same prepared objects; no editor HTML renderer is involved.
        expected = prepared.generator.render_document(
            prepared.document, prepared.grammar, prepared.root_names
        )
        self.assertEqual(actual, expected)
        self.assertIn("packetDiagram", actual)
        self.assertIn("packetCell", actual)
        self.assertIn("navFilterInput", actual)
        self.assertNotIn('id="field-search"', actual)  # old editor-only renderer
        with tempfile.TemporaryDirectory() as directory:
            target = export_html(project, Path(directory) / "demo.html", timeout=90)
            self.assertEqual(target.read_text(encoding="utf-8"), actual)

    @unittest.skipUnless(compiler_available() and openpyxl_available(),
                         "local asn1scc and openpyxl required")
    def test_real_excel_is_original_compact_workbook(self):
        from openpyxl import load_workbook
        project = demo_project()
        with tempfile.TemporaryDirectory() as directory:
            target = export_excel(project, Path(directory) / "demo.xlsx", timeout=90)
            workbook = load_workbook(target)
            self.assertIn("TelemetryPacket", workbook.sheetnames)
            sheet = workbook["TelemetryPacket"]
            values = [str(cell.value) for row in sheet.iter_rows() for cell in row if cell.value is not None]
            self.assertTrue(any("Compact packet layout: TelemetryPacket" in value for value in values))
            self.assertTrue(any("Presence Mask" in value for value in values))
            self.assertGreater(len(sheet.merged_cells.ranges), 0)

    @unittest.skipUnless(compiler_available(), "local asn1scc unavailable")
    def test_acn_v2_mode_is_forwarded_to_compiler(self):
        project = demo_project()
        prepared = prepare_project(project, acn_v2=True, timeout=90)
        self.assertIn("packetDiagram", render_html(prepared))

    def test_editor_validation_errors_are_reported_before_compiler_invocation(self):
        project = two_module_project()
        project.current_module.types[0].root.children[0].reference_name = "Missing.Type"
        with self.assertRaisesRegex(IcdExportError, "Fix editor validation errors"):
            prepare_project(project)

    @unittest.skipUnless(compiler_available(), "local asn1scc unavailable")
    def test_real_multi_module_icd_html_and_excel(self):
        project = two_module_project()
        prepared = prepare_project(project, timeout=90)
        self.assertEqual(prepared.root_names, ["Msg"])
        html = render_html(prepared)
        self.assertIn("Common.Channel", html)  # transitive dependency
        self.assertIn("Packet.Msg", html)
        self.assertIn("packetDiagram", html)
        self.assertNotIn("Packet.Other", html)
        if openpyxl_available():
            from openpyxl import load_workbook
            with tempfile.TemporaryDirectory() as directory:
                target = render_excel(prepared, Path(directory) / "multi.xlsx")
                workbook = load_workbook(target)
                self.assertIn("Msg", workbook.sheetnames)


if __name__ == "__main__":
    unittest.main()
