# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Blank start screen: Open ICD / New ICD / Demo ICD, and a thin diagnostics dock."""
from __future__ import annotations

import os
import sys
import unittest
from pathlib import Path
from unittest import mock

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")
ROOT = Path(__file__).resolve().parents[1]
for directory in (ROOT, ROOT / "tests"):
    if str(directory) not in sys.path:
        sys.path.insert(0, str(directory))

try:
    from PySide6.QtWidgets import QApplication
    from app import MainWindow
    from model import demo_project
except ImportError as exc:  # pragma: no cover
    QApplication = None
    IMPORT_ERROR = exc
else:
    IMPORT_ERROR = None


@unittest.skipIf(QApplication is None, f"PySide6 unavailable: {IMPORT_ERROR}")
class StartScreenTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.app = QApplication.instance() or QApplication([])

    def setUp(self):
        self.window = MainWindow()
        self.window.show()
        self.app.processEvents()
        self.addCleanup(self._close)

    def _close(self):
        self.window.dirty = False
        self.window.close()
        self.app.processEvents()

    def test_starts_blank_with_only_the_three_buttons(self):
        window = self.window
        self.assertIsNone(window.project)
        self.assertIsInstance(window.centralWidget(), type(window.welcome))
        for name in ("sidebar", "blocks", "inspector", "output"):
            self.assertFalse(getattr(window, name).isVisible(), name)
        self.assertFalse(window.toolbar.isVisible())
        self.assertEqual(
            [window.welcome.open_button.text(), window.welcome.new_button.text(),
             window.welcome.demo_button.text()],
            ["Open ICD", "New ICD", "Demo ICD"])

    def test_demo_opens_the_telemetry_packet_and_the_workspace(self):
        window = self.window
        window.welcome.demo_button.click()
        self.app.processEvents()
        self.assertEqual(window.project.module_name, "Telemetry")
        self.assertIsNotNone(window.project.find_type("TelemetryPacket"))
        self.assertEqual(window.current_type.name, "TelemetryPacket")
        self.assertIs(window.centralWidget(), window.splitter)
        for name in ("sidebar", "blocks", "inspector", "output"):
            self.assertTrue(getattr(window, name).isVisible(), name)
        self.assertFalse(window.dirty)

    def test_new_icd_starts_an_empty_pdu_project(self):
        window = self.window
        with mock.patch("app.QMessageBox.warning", return_value=None), \
                mock.patch("app.QMessageBox.question", return_value=None), \
                mock.patch("app.QMessageBox.information", return_value=None):
            window.welcome.new_button.click()
        self.app.processEvents()
        self.assertIsNotNone(window.project)
        self.assertEqual(window.project.module_name, "Untitled")
        self.assertTrue(window.project.types[0].pdu)
        self.assertTrue(window.output.isVisible())

    def test_open_icd_routes_json_to_project_and_sources_to_import(self):
        # Routing only: the real importer opens modal message boxes.
        window = self.window
        sources = []
        with mock.patch("app.QFileDialog.getOpenFileName", return_value=("/tmp/model.asn1", "")), \
                mock.patch.object(window, "_load_source_filenames", side_effect=sources.append):
            window.welcome_open()
        self.assertEqual(len(sources), 1)
        self.assertEqual([str(Path(str(item))) for item in sources[0]], ["/tmp/model.asn1"])
        with mock.patch("app.QFileDialog.getOpenFileName", return_value=("/tmp/project.json", "")), \
                mock.patch.object(window, "_load_project_filename") as project_loader:
            window.welcome_open()
        project_loader.assert_called_once_with(Path("/tmp/project.json"))

    def test_layout_tab_holds_the_table_and_the_dock_is_thin(self):
        window = self.window
        window.welcome_demo()
        self.app.processEvents()
        self.assertEqual(window.workspace.tabText(window.workspace.currentIndex()), "Packet")
        self.assertIn("Layout", [window.workspace.tabText(i) for i in range(window.workspace.count())])
        window.workspace.setCurrentWidget(window.layout_view)
        self.app.processEvents()
        self.assertGreater(window.layout_view.table.rowCount(), 0)
        # Thin dock: clearly shorter than a third of the window.
        self.assertLess(window.output.height(), window.height() / 3)
        self.assertGreaterEqual(window.output.height(), 100)

    def test_every_start_button_keeps_the_splitter_alive(self):
        # setCentralWidget() deletes the previous central widget; the splitter
        # must survive leaving the start screen (regression: RuntimeError
        # "Internal C++ object (QSplitter) already deleted").
        window = self.window
        with mock.patch("app.QMessageBox.warning"), \
                mock.patch("app.QMessageBox.information"), \
                mock.patch("app.QMessageBox.question"):
            window.welcome_demo()
        self.app.processEvents()
        self.assertIs(window.centralWidget(), window.splitter)
        window.splitter.isVisible()  # raises RuntimeError if the C++ object died
        self.assertIsNot(window.splitter.parentWidget(), None)

    def test_new_icd_then_back_to_the_start_screen(self):
        window = self.window
        with mock.patch("app.QMessageBox.warning"), \
                mock.patch("app.QMessageBox.information"), \
                mock.patch("app.QMessageBox.question"):
            window.welcome_new()
        self.app.processEvents()
        self.assertIs(window.centralWidget(), window.splitter)
        window._show_welcome()
        self.app.processEvents()
        self.assertIs(window.centralWidget(), window.welcome)
        # Both live widgets were kept, so a second session still works.
        window.welcome_demo()
        self.app.processEvents()
        self.assertIs(window.centralWidget(), window.splitter)
        window.splitter.isVisible()
        self.assertEqual(window.current_type.name, "TelemetryPacket")

    @unittest.skipUnless(demo_project is not None, "demo unavailable")
    def test_demo_button_matches_the_model_demo(self):
        expected = demo_project()
        window = self.window
        window.welcome_demo()
        self.assertEqual(
            sorted(t.name for t in window.project.all_types()),
            sorted(t.name for t in expected.all_types()))


if __name__ == "__main__":
    unittest.main()
