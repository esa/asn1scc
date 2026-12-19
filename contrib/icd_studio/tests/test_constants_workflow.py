# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""End-to-end constants CRUD, JSON, export and compiler tests."""
from __future__ import annotations

import os
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")
ROOT = Path(__file__).resolve().parents[1]
TESTS = ROOT / "tests"
for directory in (ROOT, TESTS):
    if str(directory) not in sys.path:
        sys.path.insert(0, str(directory))

from PySide6.QtCore import Qt  # noqa: E402

from app import MainWindow  # noqa: E402
from exporter import export_module_asn1  # noqa: E402
from model import ModuleDefinition, Project, TypeDefinition, create_field  # noqa: E402
from module_fixtures import compiler_available, two_module_project  # noqa: E402
from ui.compiler import run_validation  # noqa: E402
from values import ValueAssignment, ValueNode  # noqa: E402


class ConstantsWorkflowTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        from PySide6.QtWidgets import QApplication
        cls.app = QApplication.instance() or QApplication([])

    def setUp(self):
        root = create_field("SEQUENCE", "Packet", children=[
            create_field("INTEGER", "x", properties={"min": "0", "max": "100"}),
        ])
        self.project = Project("Values", [TypeDefinition(name="Packet", root=root)])
        self.window = MainWindow(self.project)
        self.addCleanup(self._close)

    def _close(self):
        self.window.dirty = False
        self.window.close()
        self.app.processEvents()

    def test_create_edit_delete_and_undo_redo(self):
        w = self.window
        module = w.project.current_module
        tab = w.constants_view
        created = ValueAssignment(
            name="answer", type_name="INTEGER", type_expression="INTEGER (0..100)",
            value=ValueNode(kind="INTEGER", value="42"), structured_edit=True,
        )
        # "Add…" opens the full dialog; accept its result directly here.
        with mock.patch("ui.constants_dialog.ConstantsDialog") as dialog_type:
            dialog_type.return_value.exec.return_value = dialog_type.return_value.DialogCode.Accepted
            dialog_type.return_value.result = created
            tab.create()
        self.assertEqual([item.name for item in module.value_assignments], ["answer"])
        # The sidebar no longer lists constants; the Constants tab does.
        self.assertFalse(hasattr(w.sidebar, "constant_list"))
        self.assertEqual(tab.list.count(), 1)
        item = tab.list.currentItem()
        self.assertEqual(item.data(Qt.ItemDataRole.UserRole), created.id)
        text = export_module_asn1(w.project, module)
        self.assertIn("answer INTEGER (0..100) ::= 42", text)
        # The refresh after the change selects the new constant in the tab.
        tab.set_project(w.project, created.id)

        # The embedded value editor applies a new value straight to the model.
        tab._editor.result.value = ValueNode(kind="INTEGER", value="43")
        tab.apply()
        self.assertEqual(module.value_assignments[0].value.value, "43")
        self.assertIn("::= 43", export_module_asn1(w.project, module))

        w.undo()
        self.assertEqual(w.project.current_module.value_assignments[0].value.value, "42")
        w.redo()
        self.assertEqual(w.project.current_module.value_assignments[0].value.value, "43")
        from PySide6.QtWidgets import QMessageBox
        with mock.patch("app.QMessageBox.question", return_value=QMessageBox.StandardButton.Yes):
            w.constants_view.delete_selected()
        self.assertEqual(w.project.current_module.value_assignments, [])
        w.undo()
        self.assertEqual(w.project.current_module.value_assignments[0].name, "answer")

    def test_json_preserves_constants_and_order(self):
        module = self.project.current_module
        assignment = ValueAssignment(name="answer", type_name="INTEGER", value=ValueNode(kind="INTEGER", value="42"))
        module.value_assignments.append(assignment)
        module.assignment_order.append({"kind": "value", "id": assignment.id, "prefix": "", "suffix": ""})
        restored = Project.from_json(self.project.to_json())
        self.assertEqual(restored.to_dict(), self.project.to_dict())
        self.assertEqual(restored.current_module.value_assignments[0].name, "answer")

    @unittest.skipUnless(compiler_available(), "local asn1scc unavailable")
    def test_created_constants_compile(self):
        module = self.project.current_module
        for assignment in (
            ValueAssignment(name="answer", type_name="INTEGER", type_expression="INTEGER (0..100)",
                            value=ValueNode(kind="INTEGER", value="42"), structured_edit=True),
            ValueAssignment(name="packetValue", type_name="Packet", type_expression="Packet",
                            value=ValueNode(kind="SEQUENCE", children=[
                                ValueNode(kind="INTEGER", name="x", value="7"),
                            ]), structured_edit=True),
            ValueAssignment(name="alias", type_name="INTEGER", type_expression="INTEGER (0..100)",
                            value=ValueNode(kind="REFERENCE", value="answer"), structured_edit=True),
        ):
            module.value_assignments.append(assignment)
            module.assignment_order.append({"kind": "value", "id": assignment.id, "prefix": "", "suffix": ""})
        result = run_validation(self.project, timeout=90)
        self.assertTrue(result["ok"], result)

    @unittest.skipUnless(compiler_available(), "local asn1scc unavailable")
    def test_external_value_reference_generates_imports(self):
        project = two_module_project()
        common, packet = project.modules
        common.exports = ["ALL"]  # One ASN.1 EXPORTS clause covers types and values.
        assignment = ValueAssignment(
            name="shared", type_name="INTEGER", type_expression="INTEGER (0..100)",
            value=ValueNode(kind="INTEGER", value="42"), structured_edit=True,
        )
        common.value_assignments.append(assignment)
        common.assignment_order.append({"kind": "value", "id": assignment.id, "prefix": "", "suffix": ""})
        reference = ValueAssignment(
            name="localAlias", type_name="INTEGER", type_expression="INTEGER (0..100)",
            value=ValueNode(kind="REFERENCE", value="shared", reference_module="Common"),
            structured_edit=True,
        )
        packet.value_assignments.append(reference)
        packet.assignment_order.append({"kind": "value", "id": reference.id, "prefix": "", "suffix": ""})
        project.sync_imports(packet)
        self.assertIn("shared", packet.imports[0].get("values", []))
        text = export_module_asn1(project, packet)
        self.assertIn("shared", text)
        self.assertIn("localAlias INTEGER (0..100) ::= shared", text)
        common_text = export_module_asn1(project, common)
        self.assertIn("EXPORTS ALL;", common_text)
        result = run_validation(project, timeout=90)
        self.assertTrue(result["ok"], result)


if __name__ == "__main__":
    unittest.main()
