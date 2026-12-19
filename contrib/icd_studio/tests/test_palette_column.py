# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Building-block palette column and ICD-style packet view colours."""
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

from ui import canvas as canvas_module  # noqa: E402
from ui.core_adapter import PALETTE_ITEMS  # noqa: E402
from ui.palette import PALETTE_MIME, BuildingBlocks, PaletteButton  # noqa: E402
from ui.theme import LIGHT_COLORS, packet_colors  # noqa: E402

try:
    from PySide6.QtWidgets import QApplication
    from app import MainWindow
except ImportError as exc:  # pragma: no cover
    QApplication = None
    IMPORT_ERROR = exc
else:
    IMPORT_ERROR = None


@unittest.skipIf(QApplication is None, f"PySide6 unavailable: {IMPORT_ERROR}")
class PaletteColumnTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.app = QApplication.instance() or QApplication([])

    def test_one_block_per_line_in_a_narrow_column(self):
        column = BuildingBlocks()
        column.resize(168, 700)
        column.show()
        self.app.processEvents()
        self.addCleanup(column.close)
        self.assertEqual(list(column.palette_buttons), [item.kind for item in PALETTE_ITEMS])
        tops = {kind: button.mapTo(column, button.rect().topLeft()).y()
                for kind, button in column.palette_buttons.items()}
        self.assertEqual(len(set(tops.values())), len(tops), "two blocks share a row")
        self.assertLessEqual(column.width(), 200)
        for button in column.palette_buttons.values():
            self.assertIsInstance(button, PaletteButton)
            self.assertFalse(button.text() == "")

    def test_click_emits_the_model_kind(self):
        column = BuildingBlocks()
        self.addCleanup(column.close)
        kinds = []
        column.palette_activated.connect(kinds.append)
        column.palette_buttons["CHOICE"].click()
        self.assertEqual(kinds, ["CHOICE"])

    def test_palette_mime_is_the_canvas_contract(self):
        self.assertEqual(PALETTE_MIME, canvas_module.PALETTE_MIME)


@unittest.skipIf(QApplication is None, f"PySide6 unavailable: {IMPORT_ERROR}")
class PacketViewColourTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.app = QApplication.instance() or QApplication([])

    def setUp(self):
        self.window = MainWindow(load_demo=True)
        self.window.show()
        self.app.processEvents()
        self.addCleanup(self._close)

    def _close(self):
        canvas_module.set_canvas_theme(True)
        self.window.dirty = False
        self.window.close()
        self.app.processEvents()

    def test_palette_lives_in_its_own_column(self):
        window = self.window
        self.assertIs(window.splitter.widget(1), window.blocks)
        self.assertAlmostEqual(window.blocks.width(), 168, delta=4)
        self.assertFalse(hasattr(window.sidebar, "palette_buttons"))
        # QWidget.palette() must not be shadowed by the column attribute.
        callable(window.palette)

    def test_packet_view_uses_icd_kind_accents(self):
        window = self.window
        colors = packet_colors(True)
        self.assertEqual(canvas_module.canvas_colors()["kind_sequence"], colors["kind_sequence"])
        group = window.canvas.blocks.get(window.current_type.root.id)
        self.assertIsNotNone(group)
        style = group.header.styleSheet()
        self.assertIn(colors["packet_header"], style)
        self.assertIn(colors["kind_sequence"], style)

    def test_choice_alternatives_use_the_choice_accent(self):
        window = self.window
        choice = next((t for t in window.project.types if t.root.kind == "CHOICE"), None)
        if choice is None:
            self.skipTest("demo project has no CHOICE type")
        window.select_type(choice.id)
        self.app.processEvents()
        block = window.canvas.blocks.get(choice.root.id)
        self.assertIn(packet_colors(True)["kind_choice"], block.header.styleSheet())

    def test_theme_switch_updates_canvas_colours(self):
        window = self.window
        if not window.dark:
            window.toggle_theme()
        self.app.processEvents()
        block = window.canvas.blocks.get(window.current_type.root.id)
        self.assertIn(packet_colors(True)["packet_header"], block.header.styleSheet())
        window.toggle_theme()
        self.app.processEvents()
        block = window.canvas.blocks.get(window.current_type.root.id)
        self.assertEqual(canvas_module._DARK_THEME[0], False)
        self.assertIn(packet_colors(False)["packet_header"], block.header.styleSheet())
        # The neutral band is theme-independent by design (ICD compact look);
        # the surface behind the cards is not.
        self.assertNotEqual(packet_colors(False)["packet_bg"], packet_colors(True)["packet_bg"])



if __name__ == "__main__":
    unittest.main()
