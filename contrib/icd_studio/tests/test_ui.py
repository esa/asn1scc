# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Offscreen integration tests for the complete PySide6 editor."""
from __future__ import annotations

import os
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")
ROOT = Path(__file__).resolve().parents[1]
TESTS = Path(__file__).resolve().parent
for directory in (ROOT, TESTS):
    if str(directory) not in sys.path:
        sys.path.insert(0, str(directory))

try:
    from PySide6.QtCore import QMimeData, QPoint, QPointF, QTimer, Qt
    from PySide6.QtGui import QDropEvent
    from PySide6.QtTest import QTest
    from PySide6.QtWidgets import QApplication
    from app import MainWindow
    import ui.canvas as canvas_module
    from model import ModuleDefinition, Project, TypeDefinition, create_field
    from module_fixtures import two_module_project
    from ui.module_dialog import ModuleSettingsDialog
except ImportError as exc:  # pragma: no cover - depends on optional GUI extra
    QApplication = None
    IMPORT_ERROR = exc
else:
    IMPORT_ERROR = None


@unittest.skipIf(QApplication is None, f"PySide6 unavailable: {IMPORT_ERROR}")
class EditorUiTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.app = QApplication.instance() or QApplication([])

    def setUp(self):
        self.window = MainWindow(load_demo=True)
        self.window.show()
        self.app.processEvents()

    def tearDown(self):
        self.window.dirty = False
        self.window.close()
        self.app.processEvents()

    def test_startup_populates_workspace(self):
        w = self.window
        self.assertEqual(w.sidebar.type_list.count(), 5)
        self.assertGreater(len(w.canvas.blocks), 5)
        self.assertGreater(w.layout_view.table.rowCount(), 10)
        self.assertIn("Telemetry DEFINITIONS", w.source_view.asn1_pane.text())
        self.assertIn("payloadLength INTEGER", w.source_view.acn_pane.text())
        self.assertEqual(w.output.diagnostics.topLevelItemCount(), 0)

    def test_add_undo_redo_restores_exact_project(self):
        w = self.window
        before = w._snapshot()
        initial_count = len(w.current_type.root.children)
        w.palette_add("INTEGER")
        self.app.processEvents()
        after = w._snapshot()
        self.assertNotEqual(before, after)
        self.assertEqual(len(w.current_type.root.children), initial_count + 1)
        w.undo()
        self.app.processEvents()
        self.assertEqual(w._snapshot(), before)
        w.redo()
        self.app.processEvents()
        self.assertEqual(w._snapshot(), after)

    def test_inspector_edit_and_json_roundtrip(self):
        w = self.window
        field = w.current_type.root.children[1]
        w.edit_field(field.id, {
            "name": "renamed",
            "properties": {"min": "0", "max": "15", "encoding": "pos-int", "size": "4"},
        })
        self.app.processEvents()
        self.assertEqual(w.project.find_field(field.id).name, "renamed")
        self.assertIn("renamed INTEGER (0..15)", w.source_view.asn1_pane.text())
        loaded = Project.from_json(w.project.to_json())
        self.assertEqual(loaded.to_dict(), w.project.to_dict())
        with tempfile.TemporaryDirectory() as directory:
            path = Path(directory, "model.json")
            w.project.save(str(path))
            self.assertEqual(Project.load(str(path)).to_dict(), w.project.to_dict())

    def test_reorder_duplicate_delete_and_invalid_nesting(self):
        w = self.window
        root = w.current_type.root
        first, second = root.children[0], root.children[1]
        w.selected_id = second.id
        w.canvas_action("up", {"field_id": second.id})
        self.assertIs(w.current_type.root.children[0], second)
        w.canvas_action("duplicate", {"field_id": second.id})
        self.assertEqual(len(w.current_type.root.children), 12)
        duplicate_id = w.selected_id
        w.canvas_action("delete", {"field_id": duplicate_id})
        self.assertEqual(len(w.current_type.root.children), 11)
        before = w._snapshot()
        w._drop_field(first.id, first.id)
        self.assertEqual(w._snapshot(), before)
        w._drop_field(w.current_type.root.id, first.id)
        self.assertEqual(w._snapshot(), before)
        from model import create_field
        group = create_field("SEQUENCE", "nested")
        descendant_group = create_field("SEQUENCE", "descendant")
        group.children.append(descendant_group)
        w.current_type.root.children.append(group)
        before = w._snapshot()
        w._drop_field(group.id, descendant_group.id)
        self.assertEqual(w._snapshot(), before)
        # A valid move into a different container still works.
        other = create_field("SEQUENCE", "other")
        w.current_type.root.children.append(other)
        w._drop_field(group.id, other.id)
        self.assertIn(group, other.children)

    def test_positional_drop_reorders_within_same_sequence(self):
        w = self.window
        root = w.current_type.root
        by_name = {field.name: field for field in root.children}
        w._drop_field(by_name["version"].id, by_name["sync"].id, "before")
        self.assertEqual([f.name for f in root.children[:3]], ["version", "sync", "modeValue"])
        by_name = {field.name: field for field in root.children}
        w._drop_field(by_name["version"].id, by_name["modeValue"].id, "after")
        self.assertEqual([f.name for f in root.children[:4]], ["sync", "modeValue", "version", "mode"])
        by_name = {field.name: field for field in root.children}
        w._drop_field(by_name["sync"].id, by_name["crc"].id, "after")
        self.assertEqual(root.children[-1].name, "sync")
        by_name = {field.name: field for field in root.children}
        w._drop_field(by_name["crc"].id, by_name["version"].id, "before")
        self.assertEqual([f.name for f in root.children[:3]], ["modeValue", "crc", "version"])

    def test_positional_drop_nests_and_outdents_at_requested_position(self):
        w = self.window
        from model import create_field
        root = w.current_type.root
        group = create_field("SEQUENCE", "group")
        first = create_field("INTEGER", "first")
        group.children.append(first)
        root.children.append(group)
        w.refresh()
        version = next(f for f in root.children if f.name == "version")
        sync = next(f for f in root.children if f.name == "sync")
        w._drop_field(version.id, group.id, "inside")
        self.assertEqual([f.name for f in group.children], ["first", "version"])
        w._drop_field(sync.id, first.id, "before")
        self.assertEqual([f.name for f in group.children], ["sync", "first", "version"])
        payload = next(f for f in root.children if f.name == "payload")
        w._drop_field(payload.id, version.id, "after")
        self.assertEqual([f.name for f in group.children], ["sync", "first", "version", "payload"])
        # Dropping after the group in the root moves a nested field back out.
        w._drop_field(version.id, group.id, "after")
        group_index = root.children.index(group)
        self.assertIs(root.children[group_index + 1], version)
        self.assertNotIn(version, group.children)

    def test_palette_drop_honors_insertion_position(self):
        w = self.window
        root = w.current_type.root
        first = root.children[0]
        w.canvas_action("drop_new", {
            "kind": "BOOLEAN", "target_id": first.id, "mode": "before",
        })
        self.assertEqual(root.children[0].kind, "BOOLEAN")
        self.assertEqual(w.selected_id, root.children[0].id)
        self.assertIs(root.children[1], first)

    def test_drop_hit_testing_and_payload_include_position(self):
        w = self.window
        canvas = canvas_module.PacketCanvas()
        rows, totals = w._layout_rows(w.current_type)
        canvas.set_document(w.project, w.current_type, w.selected_id, rows, totals)
        canvas.show()
        self.app.processEvents()
        received = []
        canvas.action_requested.connect(lambda action, payload: received.append((action, payload)))
        source = w.current_type.root.children[0]
        target = w.current_type.root.children[1]
        block = canvas.blocks[target.id]
        mime = QMimeData()
        mime.setData(canvas_module.FIELD_MIME, source.id.encode())
        event = QDropEvent(
            QPointF(1, block.height() / 2), Qt.DropAction.MoveAction, mime,
            Qt.MouseButton.LeftButton, Qt.KeyboardModifier.NoModifier,
        )
        block.dropEvent(event)
        self.app.processEvents()
        self.assertEqual(received[-1][0], "drop_field")
        self.assertEqual(received[-1][1]["mode"], "before")
        self.assertEqual(received[-1][1]["target_id"], target.id)
        event = QDropEvent(
            QPointF(block.width() - 1, block.height() / 2), Qt.DropAction.MoveAction, mime,
            Qt.MouseButton.LeftButton, Qt.KeyboardModifier.NoModifier,
        )
        block.dropEvent(event)
        self.app.processEvents()
        self.assertEqual(received[-1][1]["mode"], "after")
        # Use the actual root group for the inside/header case.
        root_block = canvas.blocks[w.current_type.root.id]
        self.assertEqual(root_block.drop_mode_at(QPointF(20, 20))[0], "inside")
        canvas.set_drop_indicator(block, "before", "left")
        self.assertTrue(block.drop_indicator.isVisible())
        self.assertEqual(block.drop_indicator.width(), 4)
        canvas.clear_drop_indicator()
        self.assertFalse(block.drop_indicator.isVisible())
        canvas.close()
        canvas.deleteLater()
        self.app.processEvents()

    def test_drop_is_deferred_until_drag_event_loop_finishes(self):
        w = self.window
        root = w.current_type.root
        source = next(f for f in root.children if f.name == "version")
        target = next(f for f in root.children if f.name == "sync")
        block = w.canvas.blocks[source.id]
        original_drag = canvas_module.QDrag
        created = []
        observations = []
        class TestDrag(original_drag):
            def exec(self, *args, **kwargs):
                created.append(self)
                target_block = w.canvas.blocks[target.id]
                mime = QMimeData()
                mime.setData(canvas_module.FIELD_MIME, source.id.encode())
                event = QDropEvent(
                    QPointF(1, target_block.height() / 2),
                    Qt.DropAction.MoveAction, mime,
                    Qt.MouseButton.LeftButton, Qt.KeyboardModifier.NoModifier,
                )
                target_block.dropEvent(event)
                observations.append((
                    "during", [f.name for f in root.children[:2]],
                    w.canvas._drag_in_progress, w.canvas._pending_drop is not None,
                ))
                QApplication.processEvents()
                observations.append((
                    "nested-events", [f.name for f in root.children[:2]],
                    w.canvas._drag_in_progress, w.canvas._pending_drop is not None,
                ))
                return Qt.DropAction.MoveAction
        canvas_module.QDrag = TestDrag
        try:
            block._start_drag()
        finally:
            canvas_module.QDrag = original_drag
        observations.append((
            "after", [f.name for f in root.children[:2]],
            w.canvas._drag_in_progress, w.canvas._pending_drop is not None,
        ))
        self.assertEqual(observations[0], ("during", ["sync", "version"], True, True))
        self.assertEqual(observations[1], ("nested-events", ["sync", "version"], True, True))
        self.assertEqual(observations[2], ("after", ["sync", "version"], False, False))
        self.app.processEvents()
        self.assertEqual([f.name for f in root.children[:2]], ["version", "sync"])
        self.assertEqual(len(created), 1)
        self.assertIs(created[0].parent(), w.canvas)

    def test_root_rename_updates_existing_references(self):
        w = self.window
        packet = w.project.find_type("TelemetryPacket")
        w.current_type = packet
        old_name = packet.name
        w.edit_field(packet.root.id, {"name": "RenamedPacket"})
        self.assertEqual(packet.name, "RenamedPacket")
        self.assertTrue(all(f.reference_name != old_name for f in w.project.walk_fields()))

    def test_type_duplicate_and_reference_rename_helper(self):
        w = self.window
        original = w.current_type
        w.duplicate_type()
        self.assertEqual(len(w.project.types), 6)
        self.assertIsNot(w.current_type, original)
        self.assertNotEqual(w.current_type.id, original.id)
        old_name = original.name
        w._rename_references(old_name, "RenamedType")
        self.assertTrue(all(f.reference_name != old_name for f in w.project.walk_fields()))

    def test_new_acn_controls_roundtrip_through_inspector(self):
        w = self.window
        enum = w.project.find_type("OperationMode").root
        w.select_field(enum.id)
        self.app.processEvents()
        self.assertEqual(w.inspector.enum_table.columnCount(), 3)
        w.edit_field(enum.id, {"properties": {
            "encode_values": True, "enum_acn_values": {"idle": 7, "active": 8},
        }})
        self.app.processEvents()
        self.assertIn("idle[7]", w.source_view.acn_pane.text())
        repeated = next(f for f in w.project.walk_fields() if f.kind == "SEQUENCE_OF")
        w.select_field(repeated.id)
        self.app.processEvents()
        self.assertTrue(w.inspector.element_arguments_edit.isEnabled())

    def test_compact_click_selects_without_rebuilding_or_bubbling(self):
        w = self.window
        from model import create_field
        group = create_field("SEQUENCE", "group")
        nested = create_field("INTEGER", "nested")
        group.children.append(nested)
        w.current_type.root.children.append(group)
        w.refresh()
        self.app.processEvents()
        block = w.canvas.blocks[nested.id]
        original_set_document = w.canvas.set_document
        rebuilds = []
        def counted_set_document(*args, **kwargs):
            rebuilds.append(args)
            return original_set_document(*args, **kwargs)
        w.canvas.set_document = counted_set_document
        QTest.mouseClick(block.header, Qt.MouseButton.LeftButton, pos=QPoint(70, 10))
        self.app.processEvents()
        self.assertEqual(rebuilds, [])
        self.assertEqual(w.selected_id, nested.id)
        self.assertIs(w.canvas.blocks[nested.id], block)
        self.assertIs(w.inspector.field, nested)
        self.assertTrue(block.property("selected"))
        self.assertFalse(w.canvas.blocks[group.id].property("selected"))

    def test_drag_does_not_resize_window_dock_or_canvas(self):
        w = self.window
        for _ in range(4):
            self.app.processEvents()
        def geometry():
            return (
                w.size(), w.minimumSize(), w.output.size(),
                w.canvas.scroll.viewport().size(), w.splitter.sizes(),
                w.canvas.tool_header.minimumSizeHint(),
            )
        initial = geometry()
        block = w.canvas.blocks[w.current_type.root.children[0].id]
        w.canvas.set_drop_indicator(block, "before", "left")
        self.app.processEvents()
        self.assertEqual(geometry(), initial)
        w.canvas.clear_drop_indicator()
        original_drag = canvas_module.QDrag
        observations = []
        class TestDrag(original_drag):
            def exec(self, *args, **kwargs):
                observations.append(geometry())
                QTimer.singleShot(0, lambda: observations.append(geometry()))
                result = super().exec(*args, **kwargs)
                observations.append(geometry())
                return result
        canvas_module.QDrag = TestDrag
        source = w.canvas.blocks[w.current_type.root.children[1].id]
        try:
            QTest.mousePress(source.header, Qt.MouseButton.LeftButton, pos=QPoint(20, 10))
            QTest.mouseMove(source.header, QPoint(90, 10))
            for _ in range(3):
                self.app.processEvents()
        finally:
            canvas_module.QDrag = original_drag
        self.assertGreaterEqual(len(observations), 2)
        self.assertTrue(all(item == initial for item in observations))
        self.assertEqual(geometry(), initial)
        previous = w.size()
        w.resize(previous.width(), previous.height() - 20)
        self.app.processEvents()
        self.assertNotEqual(w.size(), previous)  # no permanent fixed-size lock

    def test_project_and_export_actions_are_explicitly_distinct(self):
        w = self.window
        self.assertEqual(w.actions["save"].text(), "Save Project…")
        self.assertIn("editable", w.actions["save"].toolTip().lower())
        self.assertEqual(w.actions["html"].text(), "ICD HTML…")
        self.assertEqual(w.actions["excel"].text(), "ICD Excel…")
        self.assertIn("icd-generator.py", w.actions["html"].toolTip())
        cache_keys = [w.actions[key].icon().cacheKey() for key in
                      ("save", "asn1", "acn", "pair", "html", "excel")]
        self.assertEqual(len(set(cache_keys)), len(cache_keys))

    def test_field_actions_menu_has_stable_parent_and_survives_click(self):
        w = self.window
        field = next(f for f in w.current_type.root.children if f.name == "version")
        block = w.canvas.blocks[field.id]
        button = next(b for b in block.header.findChildren(canvas_module.QToolButton)
                      if b.toolTip() == "Field actions")
        original_menu = canvas_module.QMenu
        menus = []
        class TestMenu(original_menu):
            def exec(self, *args, **kwargs):
                menus.append(self)
                self.show()  # offscreen stand-in for the nested menu event loop
                return None
        canvas_module.QMenu = TestMenu
        try:
            QTest.mouseClick(button, Qt.MouseButton.LeftButton)
            self.app.processEvents()
        finally:
            canvas_module.QMenu = original_menu
        self.assertEqual(len(menus), 1)
        menu = menus[0]
        self.assertIs(menu.parentWidget(), w.canvas)
        self.assertTrue(menu.isVisible())
        self.assertEqual(w.selected_id, field.id)
        self.assertIs(w.canvas.blocks[field.id], block)
        menu.close()
        menu.deleteLater()
        self.app.processEvents()

    def test_icd_toolbar_handlers_delegate_to_original_adapter(self):
        w = self.window
        with tempfile.TemporaryDirectory() as directory:
            html_path = str(Path(directory) / "actual.html")
            excel_path = str(Path(directory) / "actual.xlsx")
            with mock.patch("app.QFileDialog.getSaveFileName", side_effect=[(html_path, ""), (excel_path, "")]), \
                    mock.patch("app.write_icd_html", return_value=Path(html_path)) as html_export, \
                    mock.patch("app.write_icd_excel", return_value=Path(excel_path)) as excel_export:
                w.actions["html"].trigger()
                w.actions["excel"].trigger()
            html_export.assert_called_once_with(w.project, html_path, acn_v2=w.acn_v2)
            excel_export.assert_called_once_with(w.project, excel_path, acn_v2=w.acn_v2)

    def test_pair_export_action_writes_every_module(self):
        w = self.window
        w.project = two_module_project()
        w.project.set_current_module(w.project.modules[1].id)
        w.current_type = w.project.types[-1]
        w.selected_id = w.current_type.root.id
        w.refresh()
        with tempfile.TemporaryDirectory() as directory, \
                mock.patch("app.QFileDialog.getExistingDirectory", return_value=directory):
            w.actions["pair"].trigger()
            names = sorted(path.name for path in Path(directory).iterdir())
        self.assertEqual(names, ["Common.acn", "Common.asn1", "Packet.acn", "Packet.asn1"])

    def test_html_export_has_no_duplicate_renderer_dependency(self):
        source = (ROOT / "app.py").read_text(encoding="utf-8")
        self.assertNotIn("html_export", source)
        self.assertFalse((ROOT / "ui" / "html_export.py").exists())
        self.assertIsNotNone(self.window.export_button.menu())
        self.assertEqual(self.window.export_button.text(), "Export…")


class MultiModuleUiTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.app = QApplication.instance() or QApplication([])

    def setUp(self):
        self.project = two_module_project()
        self.window = MainWindow(self.project)
        self.window.show()
        self.app.processEvents()

    def tearDown(self):
        self.window.dirty = False
        self.window.close()
        self.app.processEvents()

    def test_module_selector_switches_types_and_field_navigation_returns(self):
        w = self.window
        packet_type = w.current_type
        reference = packet_type.root.children[0]
        self.assertEqual(w.sidebar.module_combo.count(), 2)
        self.assertEqual(w.project.module_name, "Packet")
        common = w.project.modules[0]
        w.select_module(common.id)
        self.app.processEvents()
        self.assertEqual(w.project.module_name, "Common")
        self.assertEqual(w.current_type.name, "Channel")
        self.assertEqual(w.sidebar.type_list.count(), 1)
        self.assertIn("Common DEFINITIONS", w.source_view.asn1_pane.text())
        self.assertIn("Channel ::= SEQUENCE", w.source_view.asn1_pane.text())
        w.select_field(reference.id)
        self.app.processEvents()
        self.assertEqual(w.project.module_name, "Packet")
        self.assertIs(w.current_type, packet_type)
        self.assertEqual(w.selected_id, reference.id)

    def test_refresh_never_mixes_field_and_type_from_different_modules(self):
        w = self.window
        other_root = w.project.modules[0].types[0].root
        # Simulate a diagnostic/programmatic selection from another module.
        w.selected_id = other_root.id
        w.refresh()
        self.app.processEvents()
        self.assertEqual(w.project.module_name, "Common")
        self.assertEqual(w.current_type.name, "Channel")
        self.assertIs(w.inspector.field, other_root)
        self.assertEqual(w.selected_id, other_root.id)
        self.assertIs(w.canvas.definition, w.current_type)

    def test_external_reference_selection_updates_model_and_imports(self):
        w = self.window
        reference = w.current_type.root.children[0]
        w.select_field(reference.id)
        self.app.processEvents()
        combo = w.inspector.reference_combo
        self.assertFalse(combo.isEditable())
        index = combo.findData("Common.Channel")
        self.assertGreaterEqual(index, 0)
        self.assertEqual(combo.currentData(), "Common.Channel")
        w.project.current_module.imports.clear()
        combo.setCurrentIndex(combo.findData("Msg"))
        self.app.processEvents()
        self.assertEqual(reference.reference_name, "Msg")
        combo.setCurrentIndex(index)
        self.app.processEvents()
        self.assertEqual(reference.reference_name, "Common.Channel")
        self.assertEqual(w.project.current_module.imports,
                         [{"module": "Common", "types": ["Channel"]}])
        self.assertIn("Channel FROM Common;", w.source_view.asn1_pane.text())

    def test_module_settings_dialog_parses_imports_exports_and_filenames(self):
        w = self.window
        module = w.project.current_module
        dialog = ModuleSettingsDialog(module, w.project, w)
        dialog.asn1_filename.setText("messages.asn1")
        dialog.acn_filename.setText("messages.acn")
        dialog.imports_edit.setPlainText("Channel, sharedValue FROM Common;")
        dialog.exports_edit.setText("Msg, localValue;")
        imports, exports = dialog.values()
        self.assertEqual(imports, [{"module": "Common", "types": ["Channel"], "values": ["sharedValue"]}])
        self.assertEqual(exports, ["Msg", "localValue"])
        dialog.imports_edit.setPlainText("not valid")
        with self.assertRaises(ValueError):
            dialog.values()
        dialog.close()

    def test_module_and_type_renames_update_only_relevant_references(self):
        w = self.window
        w.select_module(w.project.modules[0].id)
        w.edit_module("Shared")
        reference = w.project.modules[1].types[0].root.children[0]
        self.assertEqual(reference.reference_name, "Shared.Channel")
        self.assertEqual(w.project.modules[1].imports[0]["module"], "Shared")
        w.select_module(w.project.modules[0].id)
        channel = w.current_type
        w._rename_references("Channel", "Link", w.project.current_module)
        channel.name = "Link"
        self.assertEqual(reference.reference_name, "Shared.Link")
        self.assertEqual(w.project.modules[1].imports[0]["types"], ["Link"])

    def test_module_add_and_undo_redo_restore_snapshot_active_module(self):
        w = self.window
        before = w._snapshot()
        with mock.patch("app.QInputDialog.getText", return_value=("Extra", True)):
            w.add_module()
        self.app.processEvents()
        self.assertEqual(w.project.module_name, "Extra")
        self.assertGreater(len(w.current_type.root.children), 0)
        added = w._snapshot()
        self.assertEqual([issue for issue in __import__("validation").validate_project(w.project)
                          if issue.severity == __import__("validation").ERROR], [])
        w.undo()
        self.app.processEvents()
        self.assertEqual(w._snapshot(), before)
        self.assertEqual(w.project.module_name, "Packet")
        w.redo()
        self.app.processEvents()
        self.assertEqual(w._snapshot(), added)
        self.assertEqual(w.project.module_name, "Extra")

    def test_multi_module_project_roundtrip_preserves_active_ui_module(self):
        w = self.window
        w.select_module(w.project.modules[0].id)
        snapshot = w._snapshot()
        restored = Project.from_json(snapshot)
        self.assertEqual(restored.module_name, "Common")
        self.assertEqual(restored.to_dict(), w.project.to_dict())


if __name__ == "__main__":
    unittest.main()
