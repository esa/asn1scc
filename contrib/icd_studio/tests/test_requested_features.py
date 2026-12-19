# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Regressions for source-import UI, PDU creation and compact-canvas features."""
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
    from PySide6.QtCore import QPoint, Qt
    from PySide6.QtGui import QColor, QPalette
    from PySide6.QtTest import QTest
    from PySide6.QtWidgets import QApplication, QLabel
    from app import MainWindow
    from icd_export import root_names_from_project
    from model import create_field
    from module_fixtures import compiler_available
    from ui.theme import DARK_COLORS, LIGHT_COLORS, apply_theme, theme_qss
except ImportError as exc:  # pragma: no cover - optional GUI dependency
    QApplication = None
    IMPORT_ERROR = exc
else:
    IMPORT_ERROR = None


def labels(block):
    return [label.text() for label in block.findChildren(QLabel)]


@unittest.skipIf(QApplication is None, f"PySide6 unavailable: {IMPORT_ERROR}")
class RequestedFeatureUiTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.app = QApplication.instance() or QApplication([])
        apply_theme(cls.app, True)

    def setUp(self):
        self.window = MainWindow(load_demo=True)
        self.window.show()
        self.app.processEvents()

    def tearDown(self):
        self.window.dirty = False
        self.window.close()
        self.app.processEvents()
        apply_theme(self.app, True)

    def select_packet(self):
        packet = self.window.project.find_type("TelemetryPacket")
        self.window.select_type(packet.id)
        self.app.processEvents()
        return packet

    def test_reference_kind_labels_and_details_are_explicit(self):
        w = self.window
        packet = self.select_packet()
        payload = next(field for field in packet.root.children if field.name == "payload")
        header = next(field for field in packet.root.children if field.name == "header")
        mode = next(field for field in packet.root.children if field.name == "modeValue")
        payload_block = w.canvas.blocks[payload.id]
        header_block = w.canvas.blocks[header.id]
        mode_block = w.canvas.blocks[mode.id]
        self.assertEqual(payload_block.display_kind, "CHOICE REF")
        self.assertEqual(header_block.display_kind, "SEQUENCE REF")
        self.assertEqual(mode_block.display_kind, "ENUMERATED REF")
        self.assertTrue(any("→ PayloadChoice (CHOICE)" in text for text in labels(payload_block)))
        self.assertTrue(any("→ PacketHeader (SEQUENCE)" in text for text in labels(header_block)))

    def test_double_click_opens_composite_reference_and_back_returns(self):
        w = self.window
        packet = self.select_packet()
        payload = next(field for field in packet.root.children if field.name == "payload")
        block = w.canvas.blocks[payload.id]
        QTest.mouseDClick(block.header, Qt.MouseButton.LeftButton, pos=QPoint(50, 10))
        self.app.processEvents()
        self.assertEqual(w.current_type.name, "PayloadChoice")
        self.assertTrue(w.canvas.back_button.isVisible())
        self.assertIn("payload", w.canvas.back_button.toolTip())
        self.assertIn("TelemetryPacket", w.canvas.back_button.toolTip())
        # Ordinary inspector edits preserve the navigation context.
        w.edit_type(w.current_type.id, {"comment": "edited while navigating"})
        self.app.processEvents()
        self.assertTrue(w.canvas.back_button.isVisible())
        w.navigate_reference_back()
        self.app.processEvents()
        self.assertIs(w.current_type, packet)
        self.assertEqual(w.selected_id, payload.id)
        self.assertFalse(w.canvas.back_button.isVisible())

    def test_non_composite_reference_double_click_does_not_navigate(self):
        w = self.window
        packet = self.select_packet()
        mode = next(field for field in packet.root.children if field.name == "modeValue")
        block = w.canvas.blocks[mode.id]
        QTest.mouseDClick(block.header, Qt.MouseButton.LeftButton, pos=QPoint(50, 10))
        self.app.processEvents()
        self.assertIs(w.current_type, packet)
        self.assertEqual(w._reference_navigation, [])
        self.assertFalse(w.canvas.back_button.isVisible())

    def test_choice_alternatives_have_separate_highlighted_boxes(self):
        from ui.theme import packet_colors

        w = self.window
        choice = w.project.find_type("PayloadChoice")
        w.select_type(choice.id)
        w.canvas.set_selected("")
        self.app.processEvents()
        self.assertEqual(len(choice.root.children), 2)
        for alternative in choice.root.children:
            block = w.canvas.blocks[alternative.id]
            self.assertTrue(block.property("alternative"))
            self.assertIn("ALT", labels(block))
        qss = theme_qss(True)
        self.assertIn('#fieldBlock[alternative="true"]', qss)
        # ICD compact style: a CHOICE alternative is outlined in the choice
        # accent instead of the old dashed border.
        self.assertIn(packet_colors(True)["kind_choice"], qss)
        self.assertNotIn("border: 1px dashed", qss)

    def test_sequence_of_footer_shows_asn1_size_and_acn_determinant(self):
        w = self.window
        packet = self.select_packet()
        channels = next(field for field in packet.root.children if field.name == "channels")
        block = w.canvas.blocks[channels.id]
        # The ASN.1 SIZE leads; the determinant is named, not repeated as a
        # second "size …" (see the size-constraint request).
        self.assertEqual(
            block._sequence_of_size_text(),
            "REPEAT · SIZE 0..4 · ACN ·payloadLength",
        )
        self.assertTrue(any("REPEAT · SIZE 0..4 · ACN ·payloadLength" in text
                            for text in labels(block)))
        channels.set_min("")
        channels.set_max("")
        channels.set("size", "null-terminated")
        channels.set("length_mode", "null_terminated")
        self.assertEqual(block._sequence_of_size_text(), "REPEAT · null-terminated")

    def test_packet_view_contrast_follows_the_icd_compact_style(self):
        """Cards are flat white on a neutral page; kind accents carry the colour.

        The ICD Generator compact representation does not tint every block:
        contrast is page-vs-card plus one accent border per kind.
        """
        from ui.theme import packet_colors

        w = self.window
        self.select_packet()
        root = w.canvas.blocks[w.current_type.root.id]
        child = w.canvas.blocks[w.current_type.root.children[0].id]
        for dark in (True, False):
            with self.subTest(dark=dark):
                apply_theme(self.app, dark)
                # QSS-only callers must still repaint the inline canvas styles.
                w._apply_canvas_theme(dark)
                w.canvas.set_selected("")
                root = w.canvas.blocks[w.current_type.root.id]
                child = w.canvas.blocks[w.current_type.root.children[0].id]
                root.ensurePolished()
                child.ensurePolished()
                self.app.processEvents()
                colors = packet_colors(dark)
                root_color = root.palette().color(QPalette.ColorRole.Window)
                child_color = child.palette().color(QPalette.ColorRole.Window)
                self.assertEqual(root_color, QColor(colors["packet_card"]))
                self.assertEqual(child_color, QColor(colors["packet_card"]))
                # The page behind the cards is what makes them read as cells.
                self.assertNotEqual(child_color, QColor(colors["packet_bg"]))
                self.assertNotEqual(QColor(colors["kind_sequence"]), QColor(colors["packet_card"]))
                self.assertIn(colors["kind_sequence"], root.header.styleSheet())

    def test_choice_alternatives_use_the_choice_accent(self):
        from ui.theme import packet_colors

        w = self.window
        # PayloadChoice is a reference; add a real CHOICE type to inspect.
        choice = w.project.find_type("PayloadChoice")
        if choice.root.kind != "CHOICE":
            from model import create_field, TypeDefinition

            w._checkpoint()
            root = create_field("CHOICE", "AccentChoice", children=[
                create_field("INTEGER", "small", properties={"min": "0", "max": "7"}),
                create_field("BOOLEAN", "flag"),
            ])
            w.project.types.append(TypeDefinition(name="AccentChoice", root=root))
            w._changed("choice for accent test")
            choice = w.project.find_type("AccentChoice")
        self.assertEqual(choice.root.kind, "CHOICE")
        apply_theme(self.app, True)
        w._apply_canvas_theme(True)
        w.select_type(choice.id)
        w.canvas.set_selected("")
        self.app.processEvents()
        colors = packet_colors(True)
        for alternative in choice.root.children:
            block = w.canvas.blocks[alternative.id]
            self.assertTrue(block.property("alternative"))
            self.assertIn("ALT", labels(block))
            # Reference alternatives follow QSS; a nested group shows the accent
            # inline in its flat header band.
            header_style = block.header.styleSheet()
            if header_style:
                self.assertIn(colors["kind_choice"], header_style)
        qss = theme_qss(True)
        self.assertIn('#fieldBlock[alternative="true"]', qss)
        self.assertIn(colors["kind_choice"], qss)
        self.assertNotIn("border: 1px dashed", qss)

    def test_ordinary_and_pdu_type_creation_are_distinct(self):
        w = self.window
        with mock.patch("app.QInputDialog.getText", return_value=("HelperType", True)):
            w.add_type()
        self.assertFalse(w.current_type.pdu)
        self.assertGreater(len(w.current_type.root.children), 0)
        with mock.patch("app.QInputDialog.getText", return_value=("CommandPdu", True)):
            w.add_pdu_type()
        self.assertTrue(w.current_type.pdu)
        self.assertEqual(w.current_type.name, "CommandPdu")
        self.assertIn("CommandPdu", root_names_from_project(w.project))
        current_item = w.sidebar.type_list.currentItem()
        self.assertTrue(current_item.text().startswith("◆ "))
        self.assertIn("PDU root", current_item.toolTip())
        self.assertIn("PDU", w.canvas.subtitle.text())
        self.assertTrue(w.inspector.pdu_check.isChecked())

    @unittest.skipUnless(compiler_available(), "local asn1scc unavailable")
    def test_import_action_opens_unsaved_project_without_overwriting_sources(self):
        w = self.window
        sources = [ROOT / "examples" / "Telemetry.asn1", ROOT / "examples" / "Telemetry.acn"]
        before = [path.read_bytes() for path in sources]
        with mock.patch("app.QFileDialog.getOpenFileNames", return_value=([str(path) for path in sources], "")), \
                mock.patch("app.QMessageBox.information") as information:
            w.import_source_files()
        self.app.processEvents()
        information.assert_called_once()
        self.assertIsNone(w.path)
        self.assertTrue(w.dirty)
        self.assertEqual(w.project.module_name, "Telemetry")
        self.assertEqual(len(w.project.types), 5)
        self.assertTrue(all(not definition.pdu for definition in w.project.all_types()))
        self.assertEqual([path.read_bytes() for path in sources], before)
        self.assertIn("Import ASN.1 / ACN Files…", w.actions["import"].text())
        with tempfile.TemporaryDirectory() as directory:
            target = Path(directory) / "imported.json"
            with mock.patch("app.QFileDialog.getSaveFileName", return_value=(str(target), "")):
                self.assertTrue(w.save_project())
            self.assertTrue(target.is_file())
            self.assertEqual(w.path, target)
            self.assertEqual([path.read_bytes() for path in sources], before)


if __name__ == "__main__":
    unittest.main()
