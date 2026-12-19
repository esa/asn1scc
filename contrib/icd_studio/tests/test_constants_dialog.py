# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Offscreen tests for the ASN.1 constants editor."""
from __future__ import annotations

import os
import sys
import unittest
from pathlib import Path
from unittest import mock

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")
ROOT = Path(__file__).resolve().parents[1]
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

try:
    from PySide6.QtCore import Qt
    from PySide6.QtTest import QTest
    from PySide6.QtWidgets import QApplication
    from model import Project, TypeDefinition, create_field
    from values import ValueAssignment, ValueModelError, ValueNode, default_value
    from ui.constants_dialog import ConstantsDialog
except ImportError as exc:
    QApplication = None
    IMPORT_ERROR = exc
else:
    IMPORT_ERROR = None


@unittest.skipIf(QApplication is None, f"PySide6 unavailable: {IMPORT_ERROR}")
class ConstantsDialogTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.app = QApplication.instance() or QApplication([])

    def setUp(self):
        root = create_field("SEQUENCE", "Packet", children=[
            create_field("INTEGER", "x", properties={"min": "0", "max": "10"}),
            create_field("BOOLEAN", "flag"),
        ])
        self.project = Project("Values", [TypeDefinition(name="Packet", root=root)])
        self.module = self.project.current_module

    def dialog(self, assignment=None):
        dialog = ConstantsDialog(self.project, self.module, assignment)
        self.addCleanup(dialog.close)
        return dialog

    def test_create_integer_constant(self):
        dialog = self.dialog()
        dialog.name_edit.setText("answer")
        dialog.type_edit.setCurrentText("INTEGER (0..100)")
        dialog.value_edit.clear()
        QTest.keyClicks(dialog.value_edit, "42")
        result = dialog.assignment()
        self.assertEqual(result.name, "answer")
        self.assertEqual(result.type_expression, "INTEGER (0..100)")
        self.assertEqual(result.to_asn1(), "answer INTEGER (0..100) ::= 42")
        self.assertEqual(ValueAssignment.from_dict(result.to_dict()).to_dict(), result.to_dict())

    def test_recursive_sequence_and_choice_editing(self):
        assignment = ValueAssignment(
            name="nested", type_name="Packet", type_expression="Packet",
            value=ValueNode(kind="SEQUENCE", children=[
                ValueNode(kind="INTEGER", name="x", value="1"),
                ValueNode(kind="BOOLEAN", name="flag", value="FALSE"),
            ]),
            structured_edit=True,
        )
        dialog = self.dialog(assignment)
        self.assertEqual(dialog.tree.topLevelItemCount(), 1)
        self.assertEqual(dialog.tree.topLevelItem(0).childCount(), 2)
        first = dialog.tree.topLevelItem(0).child(0)
        dialog.tree.setCurrentItem(first)
        dialog.value_edit.clear()
        QTest.keyClicks(dialog.value_edit, "7")
        result = dialog.assignment()
        self.assertEqual(result.value.children[0].value, "7")
        self.assertIn("x 7", result.to_asn1())
        self.assertIn("flag FALSE", result.to_asn1())

        choice = default_value("CHOICE")
        choice.children[0].name = "x"
        assignment.value = choice
        dialog = self.dialog(assignment)
        dialog.tree.setCurrentItem(dialog.tree.topLevelItem(0))
        dialog._add_child()
        self.assertIn("exactly one", dialog.error_label.text())
        with self.assertRaisesRegex(ValueModelError, "exactly one"):
            dialog.result.value.children.append(ValueNode(kind="NULL", name="flag"))
            dialog.assignment()

    def test_raw_assignment_for_any_type(self):
        dialog = self.dialog()
        dialog.tabs.setCurrentIndex(1)
        dialog.raw_edit.setPlainText("custom TimeValue ::= \"2026-01-01T00:00:00Z\"")
        result = dialog.assignment()
        self.assertTrue(result.raw_explicit)
        self.assertEqual(result.to_asn1(), "custom TimeValue ::= \"2026-01-01T00:00:00Z\"")
        dialog.raw_edit.setPlainText("custom TIME ::= { unterminated")
        with self.assertRaises(ValueModelError):
            dialog.assignment()

    def test_invalid_name_and_choice_are_rejected(self):
        dialog = self.dialog()
        dialog.name_edit.setText("Not Valid")
        with self.assertRaisesRegex(ValueModelError, "lowercase"):
            dialog.assignment()
        dialog.name_edit.setText("valid")
        dialog.result.value = default_value("CHOICE")
        dialog.result.value.children.clear()
        with self.assertRaisesRegex(ValueModelError, "exactly one"):
            dialog.assignment()


if __name__ == "__main__":
    unittest.main()
