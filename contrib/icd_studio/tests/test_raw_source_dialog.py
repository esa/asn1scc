# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Tests for compiler-backed raw ASN.1/ACN editing."""
from __future__ import annotations

import os
import sys
import unittest
from pathlib import Path
from unittest import mock

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")
ROOT = Path(__file__).resolve().parents[1]
TESTS = ROOT / "tests"
for directory in (ROOT, TESTS):
    if str(directory) not in sys.path:
        sys.path.insert(0, str(directory))

from exporter import export_module_acn, export_module_asn1  # noqa: E402
from model import ModuleDefinition, Project, TypeDefinition, create_field  # noqa: E402
from module_fixtures import compiler_available  # noqa: E402
from source_import import SourceImportError  # noqa: E402

try:
    from PySide6.QtWidgets import QApplication
    from ui.raw_source_dialog import RawSourceDialog
except ImportError as exc:
    QApplication = None
    IMPORT_ERROR = exc
else:
    IMPORT_ERROR = None


@unittest.skipIf(QApplication is None, f"PySide6 unavailable: {IMPORT_ERROR}")
class RawSourceDialogTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.app = QApplication.instance() or QApplication([])

    def setUp(self):
        self.project = Project("RawModule", [TypeDefinition(
            name="Packet", root=create_field("SEQUENCE", "Packet", children=[
                create_field("INTEGER", "value", properties={"min": "0", "max": "255"}),
            ]),
        )])
        self.module = self.project.current_module
        self.dialog = RawSourceDialog(self.project, self.module)
        self.addCleanup(self.dialog.close)

    def test_initializes_and_returns_both_editors(self):
        asn1, acn = self.dialog.texts()
        self.assertEqual(asn1, export_module_asn1(self.project, self.module))
        self.assertEqual(acn, export_module_acn(self.project, self.module))
        self.dialog.asn1_edit.setPlainText("changed ASN.1")
        self.dialog.acn_edit.setPlainText("changed ACN")
        self.assertEqual(self.dialog.texts(), ("changed ASN.1", "changed ACN"))

    def test_validation_failure_keeps_dialog_open(self):
        self.dialog.asn1_edit.setPlainText("not valid ASN.1")
        with mock.patch("ui.raw_source_dialog.import_sources", side_effect=SourceImportError("compiler error")) as importer:
            self.assertIsNone(self.dialog.validate())
        self.assertIsNone(self.dialog.result_project)
        self.assertIn("compiler error", self.dialog.output.toPlainText())
        self.assertTrue(self.dialog.validate_button.isEnabled())

    def test_validation_reimports_through_shared_pipeline(self):
        expected = Project("Expected")
        with mock.patch("ui.raw_source_dialog.import_sources", return_value=mock.Mock(project=expected)) as importer:
            # Include the expected module name in the mocked result.
            expected.current_module.name = self.module.name
            with mock.patch.object(self.dialog, "_temporary_sources", return_value=[Path("RawModule.asn1"), Path("RawModule.acn")]):
                result = self.dialog.validate()
        self.assertIs(result, expected)
        self.assertIs(self.dialog.result_project, expected)
        self.assertTrue(importer.called)
        self.assertIn("Validation passed", self.dialog.output.toPlainText())

    @unittest.skipUnless(compiler_available(), "local asn1scc unavailable")
    def test_real_compiler_accepts_standard_raw_type(self):
        self.dialog.asn1_edit.setPlainText(
            "RawModule DEFINITIONS AUTOMATIC TAGS ::= BEGIN\n"
            "Identifier ::= OBJECT IDENTIFIER\n"
            "Packet ::= SEQUENCE { value INTEGER (0..255) }\n"
            "answer INTEGER (0..255) ::= 42\nEND\n"
        )
        self.dialog.acn_edit.setPlainText(
            "RawModule DEFINITIONS ::= BEGIN\nPacket []\nEND\n"
        )
        result = self.dialog.validate()
        self.assertIsNotNone(result, self.dialog.output.toPlainText())
        self.assertIsNotNone(result.find_type("Identifier"))
        self.assertIsNotNone(result.current_module.find_value("answer"))


if __name__ == "__main__":
    unittest.main()
