# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""ASN.1 / ACN source tab with the OpenGEODE editor, Vim mode and LSP status.

The two panes are independent: each has its own scrollbars, cursor, Vim state
and line numbers, and they sit side by side in a horizontal splitter.

The editors show the generated source of the active module. Editing a pane
marks the module's source as edited so the next project refresh cannot
overwrite it; "Apply" re-imports the edited text through the compiler
(with the project's other modules exported next to it) and only accepts the
change when the compiler agrees.
"""
from __future__ import annotations

import copy
from pathlib import Path

from PySide6.QtCore import Qt, QTimer, Signal
from PySide6.QtGui import QFontDatabase, QKeySequence, QShortcut
from PySide6.QtWidgets import (
    QComboBox,
    QHBoxLayout,
    QLabel,
    QLineEdit,
    QPlainTextEdit,
    QPushButton,
    QSplitter,
    QVBoxLayout,
    QWidget,
)

try:
    from .asn1_editor import ASN1Highlighter, ASN1LSPClient, ASN1TextEdit, LSPSignalEmitter, VimLineEdit
except ImportError:  # pragma: no cover - direct script imports
    from ui.asn1_editor import ASN1Highlighter, ASN1LSPClient, ASN1TextEdit, LSPSignalEmitter, VimLineEdit  # type: ignore

VIM_LABELS = {
    "NORMAL": "-- NORMAL --",
    "INSERT": "-- INSERT --",
    "VISUAL": "-- VISUAL --",
    "VISUAL_BLOCK": "-- VISUAL BLOCK --",
    "PENDING": "-- PENDING --",
    "REPLACE": "-- REPLACE --",
}


class SourcePane(QWidget):
    """One editor pane: header (title, dirty badge, Vim toggle), editor, Vim bar."""

    text_edited = Signal(str)          # language ("ASN.1" / "ACN")
    cursor_report = Signal(str, int)   # language, 1-based line
    status_message = Signal(str)
    apply_requested = Signal(str)      # language
    validate_requested = Signal()
    refresh_requested = Signal()

    def __init__(self, language: str, parent=None):
        super().__init__(parent)
        self.language = language
        self._loading = False
        layout = QVBoxLayout(self)
        layout.setContentsMargins(6, 6, 6, 6)
        layout.setSpacing(4)

        header = QHBoxLayout()
        title = QLabel(language)
        title.setObjectName("badge")
        self.dirty_badge = QLabel("edited · not applied")
        self.dirty_badge.setObjectName("muted")
        self.dirty_badge.setVisible(False)
        self.vim_button = QPushButton("Vim: Off")
        self.vim_button.setCheckable(True)
        self.vim_button.setToolTip("Toggle Vim key bindings for this pane (NORMAL / INSERT / VISUAL)")
        self.lsp_badge = QLabel("")
        self.lsp_badge.setObjectName("muted")
        header.addWidget(title)
        header.addWidget(self.dirty_badge)
        header.addStretch(1)
        header.addWidget(self.lsp_badge)
        header.addWidget(self.vim_button)
        layout.addLayout(header)

        self.editor = ASN1TextEdit()
        # Each editor keeps its own scrollbars and wrap mode (no horizontal sync).
        self.editor.setLineWrapMode(QPlainTextEdit.LineWrapMode.NoWrap)
        self.editor.setFont(QFontDatabase.systemFont(QFontDatabase.SystemFont.FixedFont))
        self.editor.setMinimumSize(220, 120)
        self.editor.status_callback = self.status_message.emit
        self.editor.vim_status_callback = self._vim_status
        self.editor.vim_command_callback = self._vim_command
        self.highlighter = ASN1Highlighter(
            self.editor.document(), language="acn" if language == "ACN" else "asn1"
        )
        self._last_text = ""
        self._dirty = False
        self._hooked_document = None
        self._install_document_hooks()
        layout.addWidget(self.editor, 1)

        self.vim_bar = QWidget()
        bar = QHBoxLayout(self.vim_bar)
        bar.setContentsMargins(0, 0, 0, 0)
        self.vim_status_label = QLabel(VIM_LABELS["NORMAL"])
        self.vim_status_label.setMinimumWidth(130)
        self.vim_input = VimLineEdit(self.vim_bar)
        self.vim_input.target = self.editor
        # Enter in a ':' command runs it here; search ('/') uses the editor's
        # own n/N handling, so it is only stored as the last pattern.
        self.vim_input.on_command = self.submit_vim_command
        self.vim_input.setPlaceholderText(":w · :apply · :validate · :<line>   /search   (%s/old/new/)")
        bar.addWidget(self.vim_status_label)
        bar.addWidget(self.vim_input, 1)
        self.vim_bar.setVisible(False)
        layout.addWidget(self.vim_bar)

        self.status = QLabel("")
        self.status.setObjectName("muted")
        layout.addWidget(self.status)

        self.editor.cursorPositionChanged.connect(self._cursor_moved)
        self.vim_button.toggled.connect(self.toggle_vim)

    # ------------------------------------------------------------------ state
    def _install_document_hooks(self) -> None:
        """Track user edits on the document as it is now.

        QPlainTextEdit.setPlainText can replace the document (Qt keeps the
        modified flag, but signals raised after the swap are the only reliable
        hook), and clearUndo/undo may reset it too, so hooks are refreshed on
        load. ``document()`` is compared by object identity, not text.
        """
        document = self.editor.document()
        if getattr(self, "_hooked_document", None) is document:
            return
        self.editor.textChanged.connect(self._edited)
        self._hooked_document = document

    def text(self) -> str:
        return self.editor.toPlainText()

    def load(self, text: str) -> None:
        """Replace the content without reporting it as a user edit."""
        self._loading = True
        try:
            position = self.editor.textCursor().position()
            self.editor.setPlainText(text)
            self._install_document_hooks()
            self.editor.document().setModified(False)
            self._last_text = self.editor.toPlainText()
            cursor = self.editor.textCursor()
            cursor.setPosition(min(position, len(text)))
            self.editor.setTextCursor(cursor)
            self.set_dirty(False)
        finally:
            self._loading = False

    def set_dirty(self, dirty: bool) -> None:
        if not dirty:
            # Accept the pane content as the new baseline.
            self._last_text = self.editor.toPlainText()
        self._dirty = bool(dirty)
        self.dirty_badge.setVisible(self._dirty)

    def is_dirty(self) -> bool:
        # Explicit state: QLabel.isVisible() is false until a show event is
        # processed, which made programmatic callers see "clean" immediately.
        return self._dirty

    def set_errors(self, messages: dict[int, str]) -> None:
        """Highlight 0-based error lines and show them as gutter tooltips."""
        self.editor.setErrorLines(sorted(messages), messages)

    def set_theme(self, dark: bool) -> None:
        self.editor.set_theme(dark)
        self.highlighter.set_palette(
            ASN1Highlighter.DARK_PALETTE if dark else ASN1Highlighter.LIGHT_PALETTE
        )

    def set_read_only(self, read_only: bool) -> None:
        self.editor.setReadOnly(read_only)

    def go_to_line(self, line: int) -> None:
        """Move the cursor to a 1-based line and centre it (independent scroll)."""
        block = self.editor.document().findBlockByLineNumber(max(0, line - 1))
        if not block.isValid():
            return
        cursor = self.editor.textCursor()
        cursor.setPosition(block.position())
        self.editor.setTextCursor(cursor)
        self.editor.centerCursor()
        self.editor.setFocus()

    def visible_line(self) -> int:
        return self.editor.textCursor().blockNumber() + 1

    # ------------------------------------------------------------------ vim
    def toggle_vim(self, enabled: bool) -> None:
        self.editor.vim_mode_enabled = bool(enabled)
        self.vim_button.setText("Vim: On" if enabled else "Vim: Off")
        self.vim_bar.setVisible(bool(enabled))
        self.vim_input.target = self.editor
        if enabled:
            self.editor.set_vim_state("NORMAL")
            self.vim_status_label.setText(VIM_LABELS["NORMAL"])
            self.editor.setFocus()
        else:
            self.editor.set_vim_state("NORMAL")
            self.vim_bar.setVisible(False)

    def _vim_status(self, state: str) -> None:
        self.vim_status_label.setText(VIM_LABELS.get(state, f"-- {state} --"))
        if self.vim_bar.isHidden() and self.vim_button.isChecked():
            self.vim_bar.show()

    def _vim_command(self, prefix: str) -> None:
        self.vim_status_label.setText(prefix)
        self.vim_input.clear()
        self.vim_bar.show()
        self.vim_input.setFocus()

    def submit_vim_command(self) -> None:
        """Run the ':' line: :w / :apply / :validate / :<line> / :q.

        Reaching here requires the bar's own Enter handling to have been used;
        this method exists so the bar (and tests) share one implementation.
        """
        command = self.vim_input.text().strip()
        self.vim_status_label.setText(VIM_LABELS["NORMAL"])
        self.vim_input.clear()
        self.vim_input.target = self.editor
        if not command:
            self.editor.setFocus()
            return
        head = command.split()[0]
        if head in ("w", "apply"):
            self.apply_requested.emit(self.language)
        elif head == "validate":
            self.validate_requested.emit()
        elif head == "reload":
            self.refresh_requested.emit()
        elif command.isdigit():
            self.go_to_line(int(command))
        elif head == "q":
            self.editor.setFocus()
        else:
            self.status_message.emit(f"Unknown command :{command} (use :w, :apply, :validate, :reload, :<line>)")
        self.editor.setFocus()

    def _status(self, message: str) -> None:
        self.status.setText(message)

    # --------------------------------------------------------------- signals
    def _edited(self, *_args) -> None:
        """A pane has pending edits when its text differs from the loaded text.

        Comparing text avoids the QTextDocument modified-flag quirks around
        setPlainText/undo, and is exact for the Apply decision.
        """
        if self._loading:
            return
        pending = self.editor.toPlainText() != self._last_text
        was = self._dirty
        self._dirty = pending
        self.dirty_badge.setVisible(pending)
        if pending and not was:
            self.text_edited.emit(self.language)

    def _cursor_moved(self) -> None:
        self.cursor_report.emit(self.language, self.editor.textCursor().blockNumber() + 1)


class SourceView(QWidget):
    """Tab hosting the ASN.1 and ACN editors side by side."""

    apply_requested = Signal(str)        # language being applied
    validate_requested = Signal()
    status_message = Signal(str)
    cursor_moved = Signal(str, int)      # language, 1-based line

    def __init__(self, parent=None):
        super().__init__(parent)
        self.setObjectName("card")
        root = QVBoxLayout(self)
        root.setContentsMargins(8, 8, 8, 8)
        root.setSpacing(6)

        toolbar = QHBoxLayout()
        self.module_combo = QComboBox()
        self.module_combo.setToolTip("Module whose generated source is shown")
        self.goto_line = QLineEdit()
        self.goto_line.setPlaceholderText("Line")
        self.goto_line.setFixedWidth(60)
        self.goto_line.setToolTip("Go to line in the focused pane (Ctrl+G)")
        self.goto_button = QPushButton("Go")
        self.refresh_button = QPushButton("Reload from model")
        self.refresh_button.setToolTip("Discard unapplied text edits and regenerate from the visual model")
        self.apply_button = QPushButton("Apply…")
        self.apply_button.setToolTip(
            "Re-import the edited source through the compiler; only valid source is accepted"
        )
        self.validate_button = QPushButton("Validate")
        self.validate_button.setToolTip("Run asn1scc on the edited source")
        self.lsp_combo = QComboBox()
        self.lsp_combo.addItem("LSP: Auto", "")
        self.lsp_combo.setToolTip("asn1scc language server executable used for live diagnostics")
        self.lsp_state = QLabel("")
        self.lsp_state.setObjectName("muted")
        toolbar.addWidget(QLabel("Module"))
        toolbar.addWidget(self.module_combo)
        toolbar.addSpacing(8)
        toolbar.addWidget(self.goto_line)
        toolbar.addWidget(self.goto_button)
        toolbar.addStretch(1)
        toolbar.addWidget(self.lsp_state)
        toolbar.addWidget(self.lsp_combo)
        toolbar.addWidget(self.validate_button)
        toolbar.addWidget(self.refresh_button)
        toolbar.addWidget(self.apply_button)
        root.addLayout(toolbar)

        self.split = QSplitter(Qt.Orientation.Horizontal)
        self.asn1_pane = SourcePane("ASN.1")
        self.acn_pane = SourcePane("ACN")
        self.split.addWidget(self.asn1_pane)
        self.split.addWidget(self.acn_pane)
        self.split.setStretchFactor(0, 1)
        self.split.setStretchFactor(1, 1)
        # Equal widths; users can drag the handle.
        self.split.setSizes([500, 500])
        root.addWidget(self.split, 1)

        hint = QLabel(
            "Each pane scrolls independently. Edits mark the module source as edited; "
            "Apply re-imports through asn1scc (Ctrl+Enter in a pane applies it)."
        )
        hint.setObjectName("muted")
        hint.setWordWrap(True)
        root.addWidget(hint)

        self.asn1_pane.text_edited.connect(self._edited)
        self.acn_pane.text_edited.connect(self._edited)
        for pane in (self.asn1_pane, self.acn_pane):
            pane.apply_requested.connect(self.apply_requested.emit)
            pane.validate_requested.connect(self.validate_requested.emit)
            pane.refresh_requested.connect(self.refresh_requested.emit)
            pane.status_message.connect(self.status_message.emit)
        self.asn1_pane.cursor_report.connect(self.cursor_moved.emit)
        self.acn_pane.cursor_report.connect(self.cursor_moved.emit)
        self.module_combo.currentIndexChanged.connect(self._module_changed)
        self.goto_button.clicked.connect(self.go_to_line_from_field)
        self.goto_line.returnPressed.connect(self.go_to_line_from_field)
        self.refresh_button.clicked.connect(self.refresh_requested.emit)
        self.apply_button.clicked.connect(self._apply_clicked)
        self.validate_button.clicked.connect(lambda: self.validate_requested.emit())
        apply_shortcut = QShortcut(QKeySequence("Ctrl+Return"), self)
        apply_shortcut.setContext(Qt.ShortcutContext.WidgetWithChildrenShortcut)
        apply_shortcut.activated.connect(self._apply_clicked)
        validate_shortcut = QShortcut(QKeySequence("F7"), self)
        validate_shortcut.setContext(Qt.ShortcutContext.WidgetWithChildrenShortcut)
        validate_shortcut.activated.connect(lambda: self.validate_requested.emit())
        self._shortcuts = [apply_shortcut, validate_shortcut]

        # LSP plumbing (one server shared by both panes of the shown module).
        self.lsp_emitter = LSPSignalEmitter()
        self.lsp_emitter.diagnostics_received.connect(self._lsp_diagnostics)
        self.lsp_client = None
        self._lsp_path = ""
        self._lsp_timer = QTimer(self)
        self._lsp_timer.setSingleShot(True)
        self._lsp_timer.setInterval(400)
        self._lsp_timer.timeout.connect(self._lsp_push)
        self.asn1_pane.editor.textChanged.connect(self._lsp_schedule)
        self.acn_pane.editor.textChanged.connect(self._lsp_schedule)

    refresh_requested = Signal()

    # ------------------------------------------------------------------ model
    def set_modules(self, modules, active_id: str) -> None:
        """Fill the module selector without firing apply logic."""
        self.module_combo.blockSignals(True)
        self.module_combo.clear()
        for module in modules:
            self.module_combo.addItem(module.name, module.id)
        index = self.module_combo.findData(active_id)
        if index >= 0:
            self.module_combo.setCurrentIndex(index)
        self.module_combo.blockSignals(False)

    def module_id(self) -> str:
        return self.module_combo.currentData() or ""

    def _module_changed(self, _index: int) -> None:
        # Switching modules reloads from the model: pending text edits belong to
        # the previous module and must not be applied to the new one.
        self.status_message.emit("Module changed in the source view")

    def load(self, asn1: str, acn: str) -> None:
        self.asn1_pane.load(asn1)
        self.acn_pane.load(acn)
        for pane in (self.asn1_pane, self.acn_pane):
            pane.set_errors({})

    def mark_dirty(self, language: str, dirty: bool = True) -> None:
        (self.acn_pane if language == "ACN" else self.asn1_pane).set_dirty(dirty)

    def dirty_languages(self) -> list[str]:
        return [pane.language for pane in (self.asn1_pane, self.acn_pane) if pane.is_dirty()]

    def _edited(self, language: str) -> None:
        self.status_message.emit(f"{language} source edited — Apply to re-import")

    def _apply_clicked(self) -> None:
        language = "ACN" if self.acn_pane.editor.hasFocus() else "ASN.1"
        self.apply_requested.emit(language)

    # ------------------------------------------------------------- navigation
    def pane_for(self, language: str) -> SourcePane:
        return self.acn_pane if language == "ACN" else self.asn1_pane

    def focused_pane(self) -> SourcePane:
        if self.acn_pane.editor.hasFocus():
            return self.acn_pane
        return self.asn1_pane

    def go_to_line_from_field(self) -> None:
        try:
            line = int(self.goto_line.text().strip() or "0")
        except ValueError:
            self.status_message.emit("Line must be a number")
            return
        self.focused_pane().go_to_line(line)

    def go_to_line(self, language: str, line: int) -> None:
        self.pane_for(language).go_to_line(line)

    def set_errors(self, language: str, messages: dict[int, str]) -> None:
        self.pane_for(language).set_errors(messages)

    # -------------------------------------------------------------------- LSP
    def available_servers(self) -> list[str]:
        from .asn1_editor import find_lsp_server

        found = find_lsp_server(self.lsp_combo.currentData() or None)
        return [found] if found else []

    def lsp_status(self) -> str:
        if self.lsp_client is None:
            return "LSP: off"
        return "LSP: on"

    def start_lsp(self, files: dict[str, Path], server: str | None = None) -> None:
        """Start diagnostics for one of ``files`` ({"ASN.1": path, "ACN": path})."""
        self.stop_lsp()
        if not server:
            from .asn1_editor import find_lsp_server

            server = find_lsp_server()
        self._lsp_path = server or ""
        if not server or not files.get("ASN.1"):
            self.lsp_state.setText("LSP: off")
            return
        path = files["ASN.1"]
        try:
            path.write_text(self.asn1_pane.text(), encoding="utf-8")
            acn = files.get("ACN")
            if acn is not None:
                acn.write_text(self.acn_pane.text(), encoding="utf-8")
            self.lsp_client = ASN1LSPClient(server, str(path), self.lsp_emitter)
            self.lsp_client.start()
            self.lsp_client.did_open(self.asn1_pane.text())
            self.lsp_state.setText("LSP: on")
        except Exception as exc:  # server missing, not executable, ...
            self.lsp_client = None
            self.lsp_state.setText("LSP: off")
            self.status_message.emit(f"Language server unavailable: {exc}")

    def _lsp_schedule(self) -> None:
        if self.lsp_client is not None:
            self._lsp_timer.start()

    def _lsp_push(self) -> None:
        if self.lsp_client is None:
            return
        try:
            self.lsp_client.did_change(self.asn1_pane.text())
        except Exception as exc:
            self.lsp_state.setText("LSP: lost")
            self.status_message.emit(f"Language server stopped: {exc}")

    def _lsp_diagnostics(self, diagnostics) -> None:
        messages: dict[int, str] = {}
        for item in diagnostics:
            messages[int(item.get("line", 0))] = str(item.get("message", ""))
        self.set_errors("ASN.1", messages)
        if messages:
            self.status_message.emit(f"{len(messages)} language-server diagnostic(s)")

    def stop_lsp(self) -> None:
        self._lsp_timer.stop()
        if self.lsp_client is not None:
            try:
                self.lsp_client.stop()
            except Exception:
                pass
        self.lsp_client = None
        self.lsp_state.setText("LSP: off")

    # ------------------------------------------------------------------ theme
    def set_theme(self, dark: bool) -> None:
        for pane in (self.asn1_pane, self.acn_pane):
            pane.set_theme(dark)
