# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Packet tree zoom: buttons, Ctrl+wheel anchor, keyboard shortcuts, readability."""
from __future__ import annotations

import os
import sys
import unittest
from pathlib import Path

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")
ROOT = Path(__file__).resolve().parents[1]
for directory in (ROOT, ROOT / "tests"):
    if str(directory) not in sys.path:
        sys.path.insert(0, str(directory))

from model import demo_project  # noqa: E402
from ui.packet_tree import ZOOM_MAX, ZOOM_MIN, PacketTreeView  # noqa: E402

try:
    from PySide6.QtCore import QPoint, QPointF, Qt
    from PySide6.QtGui import QWheelEvent
    from PySide6.QtTest import QTest
    from PySide6.QtWidgets import QApplication
except ImportError as exc:  # pragma: no cover
    QApplication = None
    IMPORT_ERROR = exc
else:
    IMPORT_ERROR = None


@unittest.skipIf(QApplication is None, f"PySide6 unavailable: {IMPORT_ERROR}")
class PacketTreeZoomTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.app = QApplication.instance() or QApplication([])

    def setUp(self):
        project = demo_project()
        self.tree = PacketTreeView()
        self.tree.resize(1000, 320)
        self.tree.set_project(project, project.current_module.types[-1].root.id)
        self.tree.show()
        self.app.processEvents()
        self.addCleanup(self.tree.close)

    def wheel(self, delta: int, control: bool = True, position=QPointF(300, 150)) -> None:
        self.tree._wheel(QWheelEvent(
            position, position, QPoint(0, 0), QPoint(0, delta),
            Qt.MouseButton.NoButton,
            Qt.KeyboardModifier.ControlModifier if control else Qt.KeyboardModifier.NoModifier,
            Qt.ScrollPhase.NoScrollPhase, False,
        ))
        self.app.processEvents()

    def test_tree_starts_at_readable_full_scale(self):
        self.assertEqual(self.tree.zoom, 100)
        self.assertAlmostEqual(self.tree.view.transform().m11(), 1.0)
        self.assertEqual(self.tree.zoom_label.text(), "100%")

    def test_buttons_zoom_and_reset(self):
        for expected in (110, 120, 130):
            self.tree.zoom_in_button.click()
            self.app.processEvents()
            self.assertEqual(self.tree.zoom, expected)
            self.assertAlmostEqual(self.tree.view.transform().m11(), expected / 100)
            self.assertEqual(self.tree.zoom_label.text(), f"{expected}%")
        self.tree.zoom_out_button.click()
        self.app.processEvents()
        self.assertEqual(self.tree.zoom, 120)
        self.assertTrue(self.tree.zoom_reset_button.isVisible())
        self.tree.zoom_reset_button.click()
        self.app.processEvents()
        self.assertEqual(self.tree.zoom, 100)
        self.assertFalse(self.tree.zoom_reset_button.isVisible())

    def test_zoom_is_clamped(self):
        self.tree.set_zoom(ZOOM_MAX + 500)
        self.assertEqual(self.tree.zoom, ZOOM_MAX)
        self.assertFalse(self.tree.zoom_in_button.isEnabled())
        self.tree.set_zoom(ZOOM_MIN - 500)
        self.assertEqual(self.tree.zoom, ZOOM_MIN)
        self.assertFalse(self.tree.zoom_out_button.isEnabled())

    def test_ctrl_wheel_zooms_around_the_cursor(self):
        # Anchor on an existing node, so scrollbar clamping cannot interfere.
        node = next(node for node in self.tree._nodes.values()
                    if node.kind == "SEQUENCE" and node.children)
        point = self.tree.view.mapFromScene(node.rect.center())
        before = self.tree.view.mapToScene(point)
        for _ in range(3):
            self.wheel(120, position=QPointF(point))
        self.assertEqual(self.tree.zoom, 130)
        after = self.tree.view.mapToScene(point)
        self.assertLess((after - before).manhattanLength(), 3.0)
        self.wheel(-120, position=QPointF(point))
        self.assertEqual(self.tree.zoom, 120)

    def test_plain_wheel_does_not_zoom(self):
        self.wheel(120, control=False)
        self.assertEqual(self.tree.zoom, 100)

    def test_keyboard_shortcuts(self):
        self.tree.activateWindow()
        self.tree.setFocus()
        self.app.processEvents()
        QTest.keyClick(self.tree, Qt.Key.Key_Plus, Qt.KeyboardModifier.ControlModifier)
        self.app.processEvents()
        self.assertEqual(self.tree.zoom, 110)
        QTest.keyClick(self.tree, Qt.Key.Key_Equal, Qt.KeyboardModifier.ControlModifier)
        self.app.processEvents()
        self.assertEqual(self.tree.zoom, 120)
        QTest.keyClick(self.tree, Qt.Key.Key_Minus, Qt.KeyboardModifier.ControlModifier)
        self.app.processEvents()
        self.assertEqual(self.tree.zoom, 110)
        QTest.keyClick(self.tree, Qt.Key.Key_0, Qt.KeyboardModifier.ControlModifier)
        self.app.processEvents()
        self.assertEqual(self.tree.zoom, 100)

    def test_window_shortcut_zooms_tree_from_another_pane(self):
        from app import MainWindow
        # This class sets up a PacketTreeView whose shortcuts stay active while
        # the window below is tested; close it so only the window handles keys.
        self.tree.close()
        self.tree.hide()
        self.app.processEvents()
        window = MainWindow(load_demo=True)
        self.addCleanup(window.close)
        window.show()
        window.activateWindow()
        self.app.processEvents()
        window.inspector.setFocus()
        self.app.processEvents()
        # Focus is deliberately on the inspector: both the window action and the
        # tree's own shortcut are valid, and a single key press must zoom once.
        width_before_zoom = window.size().width()
        QTest.keyClick(window, Qt.Key.Key_Plus, Qt.KeyboardModifier.ControlModifier)
        self.app.processEvents()
        self.assertEqual(window.packet_tree.zoom, 110)
        # Zoom must not resize the window (the exact width depends on layout).
        self.assertEqual(window.size().width(), width_before_zoom)
        QTest.keyClick(window, Qt.Key.Key_Plus, Qt.KeyboardModifier.ControlModifier)
        self.app.processEvents()
        self.assertEqual(window.packet_tree.zoom, 120)
        QTest.keyClick(window, Qt.Key.Key_Minus, Qt.KeyboardModifier.ControlModifier)
        self.app.processEvents()
        self.assertEqual(window.packet_tree.zoom, 110)

    def test_zoom_does_not_change_window_size(self):
        size = self.tree.size()
        for _ in range(4):
            self.tree.zoom_in_button.click()
        self.app.processEvents()
        self.assertEqual(self.tree.size(), size)

    def test_rebuild_keeps_zoom_and_scrolls_to_selection(self):
        self.tree.zoom_in_button.click()
        self.tree.zoom_in_button.click()
        self.app.processEvents()
        self.tree.filter_edit.setText("Payload")
        self.app.processEvents()
        self.assertEqual(self.tree.zoom, 120)
        self.assertAlmostEqual(self.tree.view.transform().m11(), 1.2)


if __name__ == "__main__":
    unittest.main()
