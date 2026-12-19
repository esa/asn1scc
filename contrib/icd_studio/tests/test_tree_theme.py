# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""The packet tree must follow the light/dark application theme."""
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

from ui import packet_tree, theme  # noqa: E402
from ui.packet_tree import PacketTreeView  # noqa: E402

try:
    from PySide6.QtWidgets import QApplication
    from app import MainWindow
except ImportError as exc:  # pragma: no cover
    QApplication = None
    IMPORT_ERROR = exc
else:
    IMPORT_ERROR = None


def luminance(name: str) -> float:
    value = name.lstrip("#")
    r, g, b = (int(value[i:i + 2], 16) for i in (0, 2, 4))
    return 0.2126 * r + 0.7152 * g + 0.0722 * b


@unittest.skipIf(QApplication is None, f"PySide6 unavailable: {IMPORT_ERROR}")
class PacketTreeThemeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.app = QApplication.instance() or QApplication([])

    def setUp(self):
        self.window = MainWindow(load_demo=True)
        self.window.show()
        self.app.processEvents()
        self.addCleanup(self._close)

    def _close(self):
        # Leave the global tree palette in the default dark state for other tests.
        self.window.packet_tree.set_theme(True)
        self.window.dirty = False
        self.window.close()
        self.app.processEvents()

    def background(self):
        return self.window.packet_tree.view.backgroundBrush().color().name()

    def test_light_theme_uses_a_light_scene(self):
        if self.window.dark:
            self.window.toggle_theme()
        self.app.processEvents()
        self.assertFalse(self.window.dark)
        self.assertGreater(luminance(self.background()), 200,
                           f"light theme tree background is {self.background()}")
        self.assertEqual(self.background().lower(), theme.tree_colors(False)["tree_bg"].lower())

    def test_dark_theme_uses_a_dark_scene(self):
        if not self.window.dark:
            self.window.toggle_theme()
        self.app.processEvents()
        self.assertTrue(self.window.dark)
        self.assertLess(luminance(self.background()), 40)
        self.assertEqual(self.background().lower(), theme.tree_colors(True)["tree_bg"].lower())

    def test_toggling_updates_surfaces_and_kind_colours(self):
        start = self.window.dark
        dark_kind = theme.kind_style(True)["SEQUENCE"][1]
        light_kind = theme.kind_style(False)["SEQUENCE"][1]
        self.assertNotEqual(dark_kind, light_kind)
        self.window.toggle_theme()
        self.app.processEvents()
        self.assertEqual(packet_tree.KIND_STYLE["SEQUENCE"][1],
                         light_kind if start else dark_kind)
        self.assertIn(self.window.packet_tree._all_roots[0].color,
                      {colour for _symbol, colour in packet_tree.KIND_STYLE.values()})
        self.window.toggle_theme()
        self.app.processEvents()
        self.assertEqual(packet_tree.KIND_STYLE["SEQUENCE"][1],
                         dark_kind if start else light_kind)

    def test_light_theme_contrast_for_labels_and_cards(self):
        if self.window.dark:
            self.window.toggle_theme()
        self.app.processEvents()
        colours = theme.tree_colors(False)
        self.assertGreater(abs(luminance(colours["tree_text"]) - luminance(colours["tree_card"])), 120)
        self.assertGreater(abs(luminance(colours["tree_muted"]) - luminance(colours["tree_bg"])), 60)
        # Every kind colour must stay legible on the light card surface.
        for kind, (_symbol, colour) in theme.kind_style(False).items():
            self.assertLess(luminance(colour), 190, f"{kind} is too pale for a light card")

    def test_standalone_tree_defaults_to_dark_and_can_switch(self):
        tree = PacketTreeView()
        self.addCleanup(tree.close)
        self.assertEqual(tree.view.backgroundBrush().color().name().lower(),
                         theme.tree_colors(True)["tree_bg"].lower())
        tree.set_theme(False)
        self.assertEqual(tree.view.backgroundBrush().color().name().lower(),
                         theme.tree_colors(False)["tree_bg"].lower())


if __name__ == "__main__":
    unittest.main()
