# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Type filter in the constants editor and message editor encode/decode tests."""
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

from model import Project, TypeDefinition, create_field  # noqa: E402
from module_fixtures import compiler_available  # noqa: E402
from test_message_codec import probe_project, probe_value  # noqa: E402

try:
    from PySide6.QtWidgets import QApplication, QMessageBox
    from ui.constants_dialog import ConstantsDialog
    from ui.message_dialog import MessageDialog
except ImportError as exc:  # pragma: no cover
    QApplication = None
    IMPORT_ERROR = exc
else:
    IMPORT_ERROR = None


@unittest.skipIf(QApplication is None, f"PySide6 unavailable: {IMPORT_ERROR}")
class ConstantsTypeFilterTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.app = QApplication.instance() or QApplication([])

    def setUp(self):
        inner = TypeDefinition(name="Inner", root=create_field("SEQUENCE", "Inner", children=[
            create_field("INTEGER", "a", properties={"min": "0", "max": "7"}),
            create_field("BOOLEAN", "ready"),
        ]))
        channel = TypeDefinition(name="Channel", root=create_field("SEQUENCE", "Channel", children=[
            create_field("INTEGER", "value"),
        ]))
        self.project = Project("Types", [inner, channel])
        self.module = self.project.current_module

    def test_filter_hides_non_matching_types_without_changing_text(self):
        dialog = ConstantsDialog(self.project, self.module)
        self.addCleanup(dialog.close)
        view = dialog.type_edit.view()
        dialog.type_filter.setText("chan")
        self.app.processEvents()
        hidden = [i for i in range(dialog.type_edit.count()) if view.isRowHidden(i)]
        shown = [dialog.type_edit.itemText(i) for i in range(dialog.type_edit.count())
                 if not view.isRowHidden(i)]
        self.assertEqual(shown, ["Channel"])
        self.assertIn("INTEGER", [dialog.type_edit.itemText(i) for i in hidden])
        dialog.type_filter.clear()
        self.app.processEvents()
        self.assertFalse(any(view.isRowHidden(i) for i in range(dialog.type_edit.count())))
        self.assertEqual(dialog.type_edit.currentText(), "INTEGER")

    def test_selecting_a_named_type_seeds_a_sequence_value(self):
        dialog = ConstantsDialog(self.project, self.module)
        self.addCleanup(dialog.close)
        with mock.patch("ui.constants_dialog.QMessageBox.question",
                        return_value=QMessageBox.StandardButton.Yes):
            dialog.type_edit.setCurrentText("Inner")
        self.assertEqual(dialog.result.value.kind, "SEQUENCE")
        self.assertEqual([child.name for child in dialog.result.value.children], ["a", "ready"])
        self.assertEqual(dialog.result.type_expression, "Inner")


@unittest.skipUnless(compiler_available(), "local asn1scc unavailable")
class MessageDialogTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.app = QApplication.instance() or QApplication([])
        cls.project = probe_project()
        cls.module = cls.project.current_module
        cls.root = cls.project.find_type("P")

    def dialog(self, encoding="uper"):
        dialog = MessageDialog(self.project, self.module, self.root, probe_value(), encoding)
        self.addCleanup(dialog.close)
        dialog.show()
        self.app.processEvents()
        return dialog

    def test_encode_then_decode_all_encodings(self):
        for encoding in ("uper", "acn", "xer"):
            with self.subTest(encoding=encoding):
                dialog = self.dialog(encoding)
                dialog.encode()
                self.assertIn("Encoded", dialog.status_label.text())
                self.assertTrue(dialog.encoded_edit.toPlainText())
                dialog.decode()
                self.assertIn("Decoded", dialog.status_label.text())
                fields = {child.name: child for child in dialog.editor.result.value.children}
                self.assertEqual(fields["x"].value, "3")
                self.assertEqual(fields["name"].value, "hi")
                self.assertIn("x 3", dialog.decoded_edit.toPlainText())

    def test_decode_error_is_shown_and_keeps_the_value(self):
        dialog = self.dialog("uper")
        dialog.encoded_edit.setPlainText("zz")
        dialog.decode()
        self.assertIn("hexadecimal", dialog.status_label.text())
        dialog.encoded_edit.setPlainText("00")
        dialog.decode()
        self.assertNotIn("Decoded", dialog.status_label.text())
        self.assertTrue(dialog.status_label.text())

    def test_editing_the_tree_changes_the_encoded_message(self):
        dialog = self.dialog("uper")
        dialog.encode()
        first = dialog.encoded_edit.toPlainText()
        value = dialog.editor.result.value
        value.children[0].value = "9"
        dialog.editor._structured_dirty = True
        dialog.encode()
        self.assertNotEqual(dialog.encoded_edit.toPlainText(), first)


if __name__ == "__main__":
    unittest.main()
