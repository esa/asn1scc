# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Tabbed workspace, ported ASN.1 editor, Vim mode and source apply.

Covers the panels merged into the four-tab bar, the OpenGEODE editor port
(highlighting, Vim state machine, LSP framing), and the compiler-validated
apply path from the ASN.1/ACN tab back into the model.
"""
from __future__ import annotations

import io
import json
import os
import sys
import unittest
from pathlib import Path

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")
ROOT = Path(__file__).resolve().parents[1]
for directory in (ROOT, ROOT / "tests"):
    if str(directory) not in sys.path:
        sys.path.insert(0, str(directory))

from ui.asn1_editor import ASN1Highlighter, ASN1TextEdit, LSPReader, LSPSignalEmitter, find_lsp_server  # noqa: E402
from ui.source_view import SourcePane  # noqa: E402

try:
    from PySide6.QtCore import QEvent, Qt
    from PySide6.QtGui import QKeyEvent
    from PySide6.QtTest import QTest
    from PySide6.QtWidgets import QApplication
    from app import MainWindow
except ImportError as exc:  # pragma: no cover
    QApplication = None
    IMPORT_ERROR = exc
else:
    IMPORT_ERROR = None

ASN1_TEXT = """Telemetry DEFINITIONS AUTOMATIC TAGS ::= BEGIN
  -- local comments must survive edits
  Packet ::= SEQUENCE {
    sequenceNumber INTEGER (0..255),
    flags          IA5String (SIZE(1..4))
  }
END
"""
ACN_TEXT = "Telemetry DEFINITIONS ::= BEGIN\n  sequenceNumber [encoding pos-int, size 8]\nEND\n"


def key(editor, char, key_code=None):
    event = QKeyEvent(QEvent.Type.KeyPress, key_code or Qt.Key.Key_unknown,
                      Qt.KeyboardModifier.NoModifier, char)
    editor.keyPressEvent(event)


def compiler_available() -> bool:
    from ui.compiler import find_compiler

    return find_compiler() is not None


@unittest.skipIf(QApplication is None, f"PySide6 unavailable: {IMPORT_ERROR}")
class EditorPortTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.app = QApplication.instance() or QApplication([])

    def make_editor(self):
        pane = SourcePane("ASN.1")
        pane.resize(600, 300)
        pane.show()
        self.app.processEvents()
        self.addCleanup(pane.close)
        return pane

    def test_highlighter_is_compiled_once_and_theme_switchable(self):
        editor = ASN1TextEdit()
        highlighter = ASN1Highlighter(editor.document())
        patterns = [regex.pattern() for regex, _fmt in highlighter._compiled]
        self.assertEqual(len(patterns), len(highlighter.highlighting_rules))
        dark = highlighter._compiled[0][1].foreground().color().name()
        highlighter.set_palette(ASN1Highlighter.LIGHT_PALETTE)
        light = highlighter._compiled[0][1].foreground().color().name()
        self.assertNotEqual(dark, light)

    def test_highlight_colours_stay_readable_in_both_themes(self):
        """Every highlight category must contrast with the editor surface.

        Regression: the dark palette used #0000FF for keywords (an ACN
        "encoding" was nearly invisible on #141A25, ~2:1).
        """
        from ui.theme import DARK_COLORS, LIGHT_COLORS

        def luminance(colour):
            r, g, b = (int(colour[i:i + 2], 16) / 255 for i in (1, 3, 5))
            def channel(value):
                return value / 12.92 if value <= 0.03928 else ((value + 0.055) / 1.055) ** 2.4
            return 0.2126 * channel(r) + 0.7152 * channel(g) + 0.0722 * channel(b)

        def contrast(one, two):
            high, low = sorted((luminance(one), luminance(two)), reverse=True)
            return (high + 0.05) / (low + 0.05)

        for palette, background in (
                (ASN1Highlighter.DARK_PALETTE, DARK_COLORS["input"]),
                (ASN1Highlighter.LIGHT_PALETTE, LIGHT_COLORS["input"])):
            for category, colour in palette.items():
                with self.subTest(palette=background, category=category):
                    self.assertGreaterEqual(contrast(colour, background), 4.5,
                                            f"{category} {colour} on {background}")
        # The dark keyword colour must not be a dark blue again.
        keyword = ASN1Highlighter.DARK_PALETTE["keyword"].lstrip("#")
        red, green, blue = (int(keyword[i:i + 2], 16) for i in (0, 2, 4))
        self.assertFalse(blue > 150 and red < 100, "dark keywords are blue")

    def test_acn_highlighter_adds_acn_vocabulary(self):
        acn = ASN1Highlighter(None, language="acn")
        asn1 = ASN1Highlighter(None, language="asn1")
        self.assertIn("present-when", acn._compiled[0][0].pattern())
        self.assertNotIn("present-when", asn1._compiled[0][0].pattern())

    def test_vim_normal_mode_operators(self):
        pane = self.make_editor()
        editor = pane.editor
        pane.load(ASN1_TEXT)
        editor.vim_mode_enabled = True
        editor.set_vim_state("NORMAL")
        cursor = editor.textCursor()
        cursor.movePosition(cursor.MoveOperation.Start)
        editor.setTextCursor(cursor)
        for char in "dd":
            key(editor, char, Qt.Key.Key_D)
        self.assertNotIn("Telemetry DEFINITIONS", editor.toPlainText())
        self.assertTrue(editor.toPlainText().startswith("  -- local comments"))
        key(editor, "i", Qt.Key.Key_I)
        self.assertEqual(editor.vim_state, "INSERT")
        for char in "XX":
            key(editor, char, Qt.Key.Key_X)
        key(editor, "\x1b", Qt.Key.Key_Escape)
        self.assertEqual(editor.vim_state, "NORMAL")
        self.assertTrue(editor.toPlainText().startswith("XX  -- local comments"))

    def test_vim_message_feedback_uses_host_callback(self):
        pane = self.make_editor()
        messages = []
        pane.status_message.connect(messages.append)
        pane.editor.notify("Pattern not found: foo")
        self.assertIn("Pattern not found: foo", messages)

    def test_lsp_reader_decodes_framed_diagnostics(self):
        payload = {"jsonrpc": "2.0", "method": "textDocument/publishDiagnostics",
                   "params": {"diagnostics": [{"range": {"start": {"line": 4}}, "message": "bad"}]}}
        body = json.dumps(payload).encode()
        stream = io.BytesIO(b"Content-Length: %d\r\n\r\n" % len(body) + body)
        emitter = LSPSignalEmitter()
        received = []
        emitter.diagnostics_received.connect(received.append)
        reader = LSPReader(stream, emitter)
        reader.run()  # returns at EOF
        self.assertEqual(received, [[{"line": 4, "message": "bad"}]])

    def test_lsp_server_discovery_reports_a_path_or_none(self):
        found = find_lsp_server()
        self.assertTrue(found is None or Path(found).is_file())


@unittest.skipIf(QApplication is None, f"PySide6 unavailable: {IMPORT_ERROR}")
class WorkspaceTabTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.app = QApplication.instance() or QApplication([])

    def setUp(self):
        # The app starts on a blank ICD start screen; these tests exercise the
        # workspace, which MainWindow(load_demo=True) opens directly.
        self.window = MainWindow(load_demo=True)
        self.window.show()
        self.app.processEvents()
        self.addCleanup(self.close)

    def close(self):
        self.window.source_view.stop_lsp()
        self.window.dirty = False
        self.window.close()
        self.app.processEvents()

    def test_workspace_tabs_include_layout_and_the_dock_is_diagnostics_only(self):
        window = self.window
        self.assertEqual([window.workspace.tabText(i) for i in range(window.workspace.count())],
                         ["Packet", "Tree", "ASN.1 / ACN", "Constants", "Layout"])
        self.assertIs(window.workspace.widget(0), window.canvas)
        self.assertIs(window.workspace.widget(1), window.packet_tree)
        self.assertIs(window.workspace.widget(2), window.source_view)
        self.assertIs(window.workspace.widget(3), window.constants_view)
        self.assertIs(window.workspace.widget(4), window.layout_view)
        # The bottom dock has no tab bar left and only says "Diagnostics".
        self.assertEqual(window.output.windowTitle(), "Diagnostics")
        self.assertFalse(hasattr(window.output, "tabs"))

    def test_source_panes_scroll_independently(self):
        source = self.window.source_view
        asn1 = source.asn1_pane.editor
        acn = source.acn_pane.editor
        asn1.setPlainText("\n".join(f"-- asn1 line {i}" for i in range(300)))
        acn.setPlainText("\n".join(f"-- acn line {i}" for i in range(300)))
        acn.verticalScrollBar().setValue(60)
        self.app.processEvents()
        self.assertGreater(acn.verticalScrollBar().value(), 0)
        self.assertEqual(asn1.verticalScrollBar().value(), 0)

    def test_source_tab_shows_active_module(self):
        source = self.window.source_view
        self.assertIn("Telemetry DEFINITIONS", source.asn1_pane.text())
        self.assertIn("OperationMode", source.acn_pane.text())

    def test_edits_are_preserved_until_reload(self):
        source = self.window.source_view
        original = source.asn1_pane.text()
        source.asn1_pane.editor.setPlainText("-- pending\n" + original)
        self.app.processEvents()
        self.assertEqual(source.dirty_languages(), ["ASN.1"])
        self.window.refresh()
        self.app.processEvents()
        self.assertTrue(source.asn1_pane.text().startswith("-- pending"))
        source.refresh_button.click()
        self.app.processEvents()
        self.assertEqual(source.dirty_languages(), [])
        self.assertEqual(source.asn1_pane.text(), original)

    def test_constants_tab_owns_add_edit_delete(self):
        import unittest.mock
        from PySide6.QtWidgets import QMessageBox

        window = self.window
        tab = window.constants_view
        module = window.project.current_module
        before = len(module.value_assignments)
        # The sidebar no longer carries a constants list.
        self.assertFalse(hasattr(window.sidebar, "constant_list"))
        self.assertTrue(tab.add_button.isVisibleTo(tab))
        self.assertTrue(tab.edit_button.isVisibleTo(tab))
        self.assertTrue(tab.delete_button.isVisibleTo(tab))
        tab.created.emit(self._constant("first"))
        self.assertEqual(len(window.project.current_module.value_assignments), before + 1)
        self.assertEqual(tab.list.count(), 1)
        assignment = window.project.current_module.value_assignments[-1]
        with unittest.mock.patch("app.QMessageBox.question", return_value=QMessageBox.StandardButton.Yes):
            tab.deleted.emit(assignment.id)
        self.assertEqual(len(window.project.current_module.value_assignments), before)
        self.assertEqual(tab.list.count(), 0)
        window.undo()
        self.app.processEvents()
        self.assertEqual(len(window.project.current_module.value_assignments), before + 1)

    @staticmethod
    def _constant(name):
        from values import ValueAssignment, default_value

        return ValueAssignment(name=name, type_name="INTEGER", type_expression="INTEGER (0..9)",
                               value=default_value("INTEGER"), structured_edit=True)

    def test_constants_tab_edit_goes_through_full_dialog(self):
        import unittest.mock
        from ui.constants_dialog import ConstantsDialog

        window = self.window
        tab = window.constants_view
        window.project.current_module.value_assignments.append(self._constant("editable"))
        window.refresh()
        self.app.processEvents()
        edited = self._constant("editable")
        edited.type_expression = "INTEGER (0..9)"
        with unittest.mock.patch("ui.constants_dialog.ConstantsDialog") as dialog_type:
            dialog_type.return_value.exec.return_value = ConstantsDialog.DialogCode.Accepted
            dialog_type.return_value.result = edited
            tab.edit_selected()
        module = window.project.current_module
        self.assertEqual([a.name for a in module.value_assignments], ["editable"])
        self.assertEqual(module.value_assignments[0].type_expression, "INTEGER (0..9)")

    def test_constants_tab_edits_through_shared_value_editor(self):
        from ui.constants_dialog import ConstantsDialog
        from values import ValueAssignment, default_value

        window = self.window
        editor = window.constants_view
        module = window.project.current_module
        module.value_assignments.append(ValueAssignment(
            name="demoConstant", type_name="INTEGER", type_expression="INTEGER (0..9)",
            value=default_value("INTEGER"), structured_edit=True,
        ))
        window.refresh()
        self.app.processEvents()
        self.assertEqual([editor.list.item(i).text().split("  :")[0] for i in range(editor.list.count())],
                         ["demoConstant"])
        # The shared value editor is embedded, not re-implemented.
        self.assertIsInstance(editor._editor, ConstantsDialog)
        self.assertTrue(editor._editor.embed)
        applied = []
        editor.applied.connect(applied.append)
        editor._editor.result.value = default_value("INTEGER")
        editor.apply()
        self.assertEqual(len(applied), 1)
        self.assertEqual(applied[0].name, "demoConstant")
        self.assertEqual(module.find_value("demoConstant").type_name, "INTEGER")

    @unittest.skipUnless(compiler_available(), "asn1scc not available")
    def test_apply_valid_source_updates_model_and_keeps_text(self):
        window = self.window
        source = window.source_view
        before = len(list(window.project.all_types()))
        source.asn1_pane.editor.setPlainText("-- applied through the tab\n" + source.asn1_pane.text())
        self.app.processEvents()
        window.apply_source_edit("ASN.1")
        self.app.processEvents()
        self.assertEqual(source.dirty_languages(), [])
        self.assertTrue(source.asn1_pane.text().startswith("-- applied through the tab"))
        window.refresh()
        self.app.processEvents()
        self.assertTrue(source.asn1_pane.text().startswith("-- applied through the tab"))
        self.assertEqual(len(list(window.project.all_types())), before)
        module = window.project.current_module
        # The imported text was "unchanged" (so a later visual edit regenerates);
        # the snapshot itself is the applied text.
        self.assertFalse(module.source_snapshot_unchanged)
        self.assertTrue(module.source_snapshot_asn1.startswith("-- applied through the tab"))

    @unittest.skipUnless(compiler_available(), "asn1scc not available")
    def test_visual_edit_regenerates_instead_of_stale_snapshot(self):
        from model import create_field

        window = self.window
        source = window.source_view
        window._checkpoint()
        window.current_type.root.children.append(
            create_field("INTEGER", "visualOnlyField", properties={"min": "0", "max": "7"}))
        window._changed("added")
        window.refresh()
        self.app.processEvents()
        self.assertIn("visualOnlyField", source.asn1_pane.text())


if __name__ == "__main__":
    unittest.main()
