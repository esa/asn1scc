# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Packet tree overview and reference navigation tests (offscreen Qt)."""
from __future__ import annotations

import os
import sys
import unittest
from pathlib import Path

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")
ROOT = Path(__file__).resolve().parents[1]
TESTS = ROOT / "tests"
for directory in (ROOT, TESTS):
    if str(directory) not in sys.path:
        sys.path.insert(0, str(directory))

from app import MainWindow  # noqa: E402
from model import Project, TypeDefinition, create_field  # noqa: E402
from ui.packet_tree import KIND_STYLE, PacketTreeView  # noqa: E402

try:
    from PySide6.QtCore import QPoint
    from PySide6.QtWidgets import QApplication
except ImportError as exc:  # pragma: no cover
    QApplication = None
    IMPORT_ERROR = exc
else:
    IMPORT_ERROR = None


@unittest.skipIf(QApplication is None, f"PySide6 unavailable: {IMPORT_ERROR}")
class PacketTreeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.app = QApplication.instance() or QApplication([])

    def setUp(self):
        self.window = MainWindow(load_demo=True)
        self.window.show()
        self.app.processEvents()
        self.addCleanup(self._close)

    def _close(self):
        self.window.dirty = False
        self.window.close()
        self.app.processEvents()

    def test_tree_shows_every_type_with_distinct_symbols(self):
        tree = self.window.packet_tree
        names = [root.label for root in tree._all_roots]
        self.assertEqual(names, [item.name for item in self.window.project.all_types()])
        kinds = {root.kind for root in tree._all_roots}
        self.assertTrue({"SEQUENCE", "CHOICE", "ENUMERATED"} <= kinds)
        symbols = {kind: KIND_STYLE[kind][0] for kind in kinds}
        self.assertEqual(len(set(symbols.values())), len(symbols))
        self.assertNotEqual(KIND_STYLE["SEQUENCE"][1], KIND_STYLE["CHOICE"][1])

    def test_tree_expands_references_and_filters(self):
        tree = self.window.packet_tree
        packet_root = next(root for root in tree._all_roots if root.label == "TelemetryPacket")
        details = [node.label for node in self._walk(packet_root)]
        self.assertIn("payload", details)
        self.assertIn("reading", details)  # PayloadChoice alternative is expanded
        tree.filter_edit.setText("Payload")
        self.app.processEvents()
        self.assertEqual([root.label for root in tree._all_roots], ["PayloadChoice"])
        tree.filter_edit.clear()
        self.app.processEvents()
        self.assertEqual(len(tree._all_roots), len(list(self.window.project.all_types())))

    def _walk(self, node):
        yield node
        for child in node.children:
            yield from self._walk(child)

    def test_tree_click_selects_the_canvas_field(self):
        tree = self.window.packet_tree
        packet = self.window.project.find_type("TelemetryPacket")
        self.window.select_type(packet.id)
        self.app.processEvents()
        crc = next(child for child in packet.root.children if child.name == "crc")
        node = tree.node_for_field(crc.id)
        self.assertIsNotNone(node)
        tree.selected_id = crc.id
        tree.rebuild()
        self.window.select_field(crc.id)
        self.app.processEvents()
        self.assertEqual(self.window.selected_id, crc.id)
        self.assertEqual(tree.selected_id, crc.id)

    def test_selection_keeps_scroll_but_model_edits_rebuild(self):
        tree = self.window.packet_tree
        packet = self.window.project.find_type("TelemetryPacket")
        self.window.select_type(packet.id)
        self.app.processEvents()
        bar = tree.view.verticalScrollBar()
        bar.setValue(min(120, bar.maximum()))
        position = bar.value()
        self.window.select_field(packet.root.children[-1].id)
        self.app.processEvents()
        self.assertEqual(bar.value(), position)
        first = packet.root.children[0]
        first.name = "renamedComponent"
        self.window.refresh()
        self.app.processEvents()
        node = tree.node_for_field(packet.root.id)
        self.assertEqual(node.children[0].label, "renamedComponent")

    def test_panels_are_tabs_and_the_window_keeps_its_size(self):
        window = self.window
        self.assertGreater(window.width(), 1000)
        self.assertEqual(window.size().height(), 950)
        self.assertIs(window.workspace, window.centre)
        self.assertEqual([window.workspace.tabText(i) for i in range(window.workspace.count())],
                         ["Packet", "Tree", "ASN.1 / ACN", "Constants", "Layout"])
        self.assertIs(window.workspace.widget(0), window.canvas)
        self.assertIs(window.workspace.widget(1), window.packet_tree)
        self.assertIs(window.workspace.widget(2), window.source_view)

    def test_reference_back_returns_to_referring_field(self):
        window = self.window
        packet = window.project.find_type("TelemetryPacket")
        window.select_type(packet.id)
        self.app.processEvents()
        payload = next(child for child in packet.root.children if child.name == "payload")
        window.open_referenced_type(payload.id)
        self.app.processEvents()
        self.assertEqual(window.current_type.name, "PayloadChoice")
        self.assertTrue(window.canvas.back_button.isVisible())
        window.canvas.back_button.click()
        self.app.processEvents()
        self.assertIs(window.current_type, packet)
        self.assertEqual(window.selected_id, payload.id)
        self.assertFalse(window.canvas.back_button.isVisible())

    def test_nested_reference_navigation_unwinds_one_level_at_a_time(self):
        inner = TypeDefinition(name="Inner", root=create_field("SEQUENCE", "Inner", children=[
            create_field("INTEGER", "value", properties={"min": "0", "max": "10"})]))
        middle = TypeDefinition(name="Middle", root=create_field("SEQUENCE", "Middle", children=[
            create_field("REFERENCE", "nested", reference_name="Inner")]))
        outer = TypeDefinition(name="Outer", root=create_field("SEQUENCE", "Outer", children=[
            create_field("REFERENCE", "linked", reference_name="Middle")]))
        project = Project("Nav", [inner, middle, outer])
        window = MainWindow(project)
        self.addCleanup(window.close)
        window.show()
        self.app.processEvents()
        window.select_type(outer.id)
        linked = outer.root.children[0]
        window.open_referenced_type(linked.id)
        window.processEvents() if hasattr(window, "processEvents") else self.app.processEvents()
        self.assertEqual(window.current_type.name, "Middle")
        nested = middle.root.children[0]
        window.open_referenced_type(nested.id)
        self.app.processEvents()
        self.assertEqual(window.current_type.name, "Inner")
        self.assertEqual(len(window._reference_navigation), 2)
        window.canvas.back_button.click()
        self.app.processEvents()
        self.assertEqual(window.current_type.name, "Middle")
        self.assertEqual(window.selected_id, nested.id)
        self.assertTrue(window.canvas.back_button.isVisible())
        window.canvas.back_button.click()
        self.app.processEvents()
        self.assertEqual(window.current_type.name, "Outer")
        self.assertEqual(window.selected_id, linked.id)
        self.assertFalse(window.canvas.back_button.isVisible())


if __name__ == "__main__":
    unittest.main()
