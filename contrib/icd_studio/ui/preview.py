# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Reusable code, diagnostics, and layout output widgets for the editor."""

from __future__ import annotations

import re
from collections.abc import Mapping

from PySide6.QtCore import QSize, Qt, Signal
from PySide6.QtGui import QColor, QFont, QFontDatabase, QSyntaxHighlighter, QTextCharFormat
from PySide6.QtWidgets import (
    QAbstractItemView,
    QApplication,
    QDockWidget,
    QFrame,
    QHBoxLayout,
    QHeaderView,
    QLabel,
    QPlainTextEdit,
    QPushButton,
    QSizePolicy,
    QTabWidget,
    QTableWidget,
    QTableWidgetItem,
    QTreeWidget,
    QTreeWidgetItem,
    QVBoxLayout,
    QWidget,
)


def _value(record, key, default=""):
    """Read a field from either a mapping or an attribute-based object."""
    try:
        value = record.get(key, default) if isinstance(record, Mapping) else getattr(record, key, default)
    except (AttributeError, TypeError):
        value = default
    return default if value is None else value


def _text(value):
    return "" if value is None else str(value)


def _records(values):
    if values is None:
        return []
    if isinstance(values, Mapping) or isinstance(values, (str, bytes)):
        return [values]
    try:
        return list(values)
    except TypeError:
        return [values]


def _char_format(color, *, bold=False, italic=False):
    fmt = QTextCharFormat()
    fmt.setForeground(QColor(color))
    if bold:
        fmt.setFontWeight(QFont.Weight.Bold)
    fmt.setFontItalic(italic)
    return fmt


class CodeHighlighter(QSyntaxHighlighter):
    """A small ASN.1/ACN highlighter; it does not attempt to validate syntax."""

    _BLOCK_COMMENT = 1
    _ACN_NAMES = (
        "twos-complement", "null-terminated", "present-when", "encode-values",
        "IEEE754-32", "IEEE754-64", "pos-int", "alignToNext", "external",
        "deduced", "ASCII", "BCD", "uPER", "fixed", "byte", "word",
        "dword", "size", "length", "pattern",
    )

    def __init__(self, document, format_name="ASN.1"):
        super().__init__(document)
        self.format_name = str(format_name)
        self.formats = {
            "comment": _char_format("#7F8C9B", italic=True),
            "string": _char_format("#2E9E6B"),
            "number": _char_format("#B7791F"),
            "keyword": _char_format("#7C3AED", bold=True),
            "encoding": _char_format("#A21CAF"),
        }
        self._number_re = re.compile(r"\b(?:0[xX][0-9A-Fa-f]+|\d+(?:\.\d+)?)\b")
        self._word_re = re.compile(r"\b[A-Z][A-Z0-9_]*\b")
        self._special_re = re.compile(r'--|/\*|"')
        self._string_re = re.compile(r'"(?:\\.|""|[^"])*("|$)')
        self._encoding_re = None
        if self.format_name.strip().lower() == "acn":
            names = "|".join(re.escape(name) for name in sorted(self._ACN_NAMES, key=len, reverse=True))
            self._encoding_re = re.compile(
                rf"(?<![\w-])(?:{names})(?![\w-])", re.IGNORECASE
            )

    def _paint_code(self, text, start, end):
        patterns = ((self._number_re, "number"), (self._word_re, "keyword"),
                    (self._encoding_re, "encoding"))
        for pattern, name in patterns:
            if pattern is not None:
                for match in pattern.finditer(text, start, end):
                    self.setFormat(match.start(), match.end() - match.start(), self.formats[name])

    def highlightBlock(self, text):
        """Highlight one block, retaining C-style block comment state."""
        self.setCurrentBlockState(0)
        index = code_start = 0
        in_block = self.previousBlockState() == self._BLOCK_COMMENT
        while index < len(text):
            if in_block:
                end = text.find("*/", index)
                if end < 0:
                    self.setFormat(index, len(text) - index, self.formats["comment"])
                    self.setCurrentBlockState(self._BLOCK_COMMENT)
                    return
                end += 2
                self.setFormat(index, end - index, self.formats["comment"])
                index = code_start = end
                in_block = False
                continue
            special = self._special_re.search(text, index)
            if special is None:
                break
            start, token = special.start(), special.group()
            self._paint_code(text, code_start, start)
            if token == "--":
                self.setFormat(start, len(text) - start, self.formats["comment"])
                return
            if token == "/*":
                index, in_block = start, True
                continue
            end = self._string_re.match(text, start).end()
            self.setFormat(start, end - start, self.formats["string"])
            index = code_start = end
        self._paint_code(text, code_start, len(text))


class CodePreview(QWidget):
    """Read-only generated code with clipboard and save actions."""

    save_requested = Signal(str)
    status_message = Signal(str)

    def __init__(self, format_name="ASN.1", parent=None):
        super().__init__(parent)
        self.format_name = str(format_name)
        self.setObjectName("card")
        layout = QVBoxLayout(self)
        layout.setContentsMargins(8, 8, 8, 8)
        layout.setSpacing(6)

        header = QHBoxLayout()
        title = QLabel(self.format_name)
        title.setObjectName("badge")
        self.copy_button = QPushButton("Copy")
        self.save_button = QPushButton("Export…")
        header.addWidget(title)
        header.addStretch(1)
        header.addWidget(self.copy_button)
        header.addWidget(self.save_button)
        layout.addLayout(header)

        self.editor = QPlainTextEdit()
        self.editor.setObjectName("codeEditor")
        self.editor.setReadOnly(True)
        self.editor.setLineWrapMode(QPlainTextEdit.LineWrapMode.NoWrap)
        self.editor.setFont(QFontDatabase.systemFont(QFontDatabase.SystemFont.FixedFont))
        # QPlainTextEdit otherwise reports a 640x480-derived preferred size.
        # That makes the native QDockWidget grow when output is refreshed or a
        # drag starts its nested event loop, resizing the whole main window.
        self.editor.setMinimumSize(160, 72)
        self.editor.setSizePolicy(
            QSizePolicy.Policy.Expanding, QSizePolicy.Policy.Expanding
        )
        self.highlighter = CodeHighlighter(self.editor.document(), self.format_name)
        layout.addWidget(self.editor, 1)

        footer = QHBoxLayout()
        hint = QLabel("Read-only generated output")
        hint.setObjectName("muted")
        self.status_label = QLabel("")
        self.status_label.setObjectName("muted")
        self.status_label.setAlignment(Qt.AlignmentFlag.AlignRight)
        footer.addWidget(hint)
        footer.addStretch(1)
        footer.addWidget(self.status_label)
        layout.addLayout(footer)

        self.copy_button.clicked.connect(self.copy_to_clipboard)
        self.save_button.clicked.connect(self._request_save)

    def set_code(self, text):
        self.editor.setPlainText(_text(text))

    def code(self):
        return self.editor.toPlainText()

    def set_status(self, message):
        message = _text(message)
        self.status_label.setText(message)
        self.status_message.emit(message)

    def copy_to_clipboard(self):
        QApplication.clipboard().setText(self.code())
        self.set_status(f"Copied {self.format_name}")

    def _request_save(self):
        self.save_requested.emit(self.format_name)


class OutputTabs(QTabWidget):
    """Tab widget whose preferred size does not follow hidden page defaults."""

    def sizeHint(self):
        # Fixed preferred geometry: hidden pages, generated text and drag hints
        # must never ask QMainWindow to resize the dock or central canvas.
        return QSize(420, 190)

    def minimumSizeHint(self):
        return QSize(180, 110)


class LayoutPanel(QWidget):
    """Estimated packet layout table (lives as a workspace tab, not the dock)."""

    field_selected = Signal(str)
    status_message = Signal(str)

    def __init__(self, parent=None):
        super().__init__(parent)
        self.setObjectName("layoutPanel")
        layout = QVBoxLayout(self)
        layout.setContentsMargins(8, 8, 8, 8)
        header = QHBoxLayout()
        hint = QLabel("Estimated packet layout; offsets and sizes are in bits.")
        hint.setObjectName("muted")
        hint.setWordWrap(True)
        self.copy_button = QPushButton("Copy")
        self.copy_button.setToolTip("Copy the layout table as tab-separated text")
        header.addWidget(hint, 1)
        header.addWidget(self.copy_button)
        layout.addLayout(header)
        self.table = QTableWidget(0, 6)
        self.table.setObjectName("layoutTable")
        self.table.setHorizontalHeaderLabels(
            ["Field", "Offset", "Min bits", "Max bits", "Type", "Constraint"]
        )
        self.table.setAlternatingRowColors(True)
        self.table.setEditTriggers(QAbstractItemView.EditTrigger.NoEditTriggers)
        self.table.setSelectionBehavior(QAbstractItemView.SelectionBehavior.SelectRows)
        self.table.verticalHeader().setVisible(False)
        self.table.horizontalHeader().setSectionResizeMode(QHeaderView.ResizeMode.Stretch)
        layout.addWidget(self.table, 1)
        self.status = QLabel("")
        self.status.setObjectName("muted")
        layout.addWidget(self.status)
        self.copy_button.clicked.connect(self._copy_layout)
        self.table.itemClicked.connect(self._emit_row_field)
        self.table.itemDoubleClicked.connect(self._emit_row_field)

    def set_layout(self, rows) -> None:
        records = _records(rows)
        self.table.setRowCount(0)
        for row_index, row in enumerate(records):
            field_id = _value(row, "field_id")
            name = _value(row, "name")
            values = [
                name or field_id, _value(row, "offset"), _value(row, "min_bits"),
                _value(row, "max_bits"), _value(row, "kind"), _value(row, "constraint"),
            ]
            self.table.insertRow(row_index)
            for column, value in enumerate(values):
                item = QTableWidgetItem(_text(value))
                item.setFlags(Qt.ItemFlag.ItemIsEnabled | Qt.ItemFlag.ItemIsSelectable)
                item.setData(Qt.ItemDataRole.UserRole, field_id)
                if column in (1, 2, 3):
                    item.setTextAlignment(Qt.AlignmentFlag.AlignRight | Qt.AlignmentFlag.AlignVCenter)
                self.table.setItem(row_index, column, item)
        self.status.setText(f"{len(records)} row(s)")

    def _emit_row_field(self, item, column=None):
        if item is None:
            return
        field_id = item.data(Qt.ItemDataRole.UserRole)
        if field_id is not None and str(field_id):
            self.field_selected.emit(str(field_id))

    def _copy_layout(self) -> None:
        lines = ["Field\tOffset\tMin bits\tMax bits\tType\tConstraint"]
        for row in range(self.table.rowCount()):
            lines.append("\t".join(
                _text(self.table.item(row, column).text()) if self.table.item(row, column)
                else "" for column in range(6)
            ))
        QApplication.clipboard().setText("\n".join(lines))
        message = "Copied layout"
        self.status.setText(message)
        self.status_message.emit(message)


class OutputDock(QDockWidget):
    """Thin bottom dock: diagnostics only.

    The ASN.1/ACN editors and the estimated layout live in the workspace tabs;
    keeping a single diagnostic list here lets the dock stay short.
    """

    field_selected = Signal(str)
    save_requested = Signal(str)
    status_message = Signal(str)

    def __init__(self, parent=None):
        super().__init__("Diagnostics", parent)
        self.setObjectName("outputDock")
        self.setAllowedAreas(Qt.DockWidgetArea.BottomDockWidgetArea)
        self.setFeatures(
            QDockWidget.DockWidgetFeature.DockWidgetMovable
            | QDockWidget.DockWidgetFeature.DockWidgetFloatable
            | QDockWidget.DockWidgetFeature.DockWidgetClosable
        )
        self.setMinimumHeight(60)
        central = QWidget()
        outer = QVBoxLayout(central)
        outer.setContentsMargins(6, 4, 6, 4)
        self._build_diagnostics()
        outer.addWidget(self.diagnostics_page)
        self.setWidget(central)
        # Diagnostics are read-only output: do not let the table's default
        # height preferences (or an empty model) dictate a tall dock.
        self.diagnostics.setMinimumHeight(0)
        self.diagnostics.setSizePolicy(QSizePolicy.Policy.Expanding, QSizePolicy.Policy.Ignored)

    def sizeHint(self):
        # The dock must never dictate the main window geometry (generated text
        # and drag hints used to grow it); a short, fixed preference keeps it
        # thin, and users can still drag it taller.
        hint = super().sizeHint()
        hint.setHeight(110)
        return hint

    def _make_page(self, explanation):
        page = QWidget()
        layout = QVBoxLayout(page)
        layout.setContentsMargins(8, 8, 8, 8)
        header = QHBoxLayout()
        hint = QLabel(explanation)
        hint.setObjectName("muted")
        hint.setWordWrap(True)
        copy_button = QPushButton("Copy")
        header.addWidget(hint, 1)
        header.addWidget(copy_button)
        layout.addLayout(header)
        status = QLabel("")
        status.setObjectName("muted")
        return page, layout, copy_button, status

    def _build_diagnostics(self):
        page, layout, self.diagnostics_copy_button, self.diagnostics_status = self._make_page(
            "Select an issue to navigate to its field."
        )
        self.diagnostics_page = page
        self.diagnostics = QTreeWidget()
        self.diagnostics.setHeaderLabels(["Severity", "Message", "Field", "Type", "Line"])
        self.diagnostics.setRootIsDecorated(False)
        self.diagnostics.setAlternatingRowColors(True)
        self.diagnostics.setUniformRowHeights(True)
        self.diagnostics.setEditTriggers(QAbstractItemView.EditTrigger.NoEditTriggers)
        self.diagnostics.setSelectionBehavior(QAbstractItemView.SelectionBehavior.SelectRows)
        header_view = self.diagnostics.header()
        for column in (0, 2, 3, 4):
            header_view.setSectionResizeMode(column, QHeaderView.ResizeMode.ResizeToContents)
        header_view.setSectionResizeMode(1, QHeaderView.ResizeMode.Stretch)
        layout.addWidget(self.diagnostics, 1)
        layout.addWidget(self.diagnostics_status)

        self.diagnostics.itemClicked.connect(self._emit_issue_field)
        self.diagnostics.itemDoubleClicked.connect(self._emit_issue_field)
        self.diagnostics_copy_button.clicked.connect(self._copy_diagnostics)

    def set_code(self, format, text):
        # Source output moved to the ASN.1/ACN tab; kept as a no-op hook for
        # callers written against the previous dock layout.
        if str(format).strip().lower() not in {"asn.1", "asn1", "asn", "acn"}:
            raise ValueError(f"Unsupported output format: {format!r}")

    def set_issues(self, issues):
        records = _records(issues)
        self.diagnostics.clear()
        for issue in records:
            field_id = _value(issue, "field_id")
            values = [
                _value(issue, "severity"), _value(issue, "message"), field_id,
                _value(issue, "type_name"), _value(issue, "line"),
            ]
            item = QTreeWidgetItem([_text(value) for value in values])
            item.setFlags(Qt.ItemFlag.ItemIsEnabled | Qt.ItemFlag.ItemIsSelectable)
            item.setData(0, Qt.ItemDataRole.UserRole, field_id)
            item.setToolTip(1, _text(values[1]))
            self.diagnostics.addTopLevelItem(item)
        self.diagnostics_status.setText(f"{len(records)} issue(s)")

    def set_layout(self, rows):
        # The layout table moved to the workspace; this keeps older callers and
        # the public dock API working when a LayoutPanel is attached.
        panel = getattr(self, "layout_panel", None)
        if panel is not None:
            panel.set_layout(rows)

    def _emit_issue_field(self, item, column=None):
        if item is None:
            return
        field_id = item.data(0, Qt.ItemDataRole.UserRole)
        if field_id is not None and str(field_id):
            self.field_selected.emit(str(field_id))

    def _copy(self, text, status_label, description):
        QApplication.clipboard().setText(text)
        message = f"Copied {description}"
        status_label.setText(message)
        self.status_message.emit(message)

    def _copy_diagnostics(self):
        lines = ["Severity\tMessage\tField\tType\tLine"]
        for row in range(self.diagnostics.topLevelItemCount()):
            item = self.diagnostics.topLevelItem(row)
            lines.append("\t".join(item.text(column) for column in range(5)))
        self._copy("\n".join(lines), self.diagnostics_status, "diagnostics")


class WelcomePage(QWidget):
    """Start screen: open, create or load the demo without any document set.

    The host decides what each button does (it owns file dialogs and history);
    this page only collects the intent.
    """

    open_requested = Signal()
    new_requested = Signal()
    demo_requested = Signal()

    def __init__(self, parent=None):
        super().__init__(parent)
        self.setObjectName("welcomePage")
        outer = QVBoxLayout(self)
        outer.setContentsMargins(40, 40, 40, 40)
        outer.addStretch(1)
        card = QFrame()
        card.setObjectName("welcomeCard")
        card.setProperty("class", "card")
        card.setMaximumWidth(720)
        card.setSizePolicy(QSizePolicy.Policy.Expanding, QSizePolicy.Policy.Fixed)
        layout = QVBoxLayout(card)
        layout.setContentsMargins(28, 26, 28, 26)
        layout.setSpacing(10)
        title = QLabel("ASN.1 / ACN ICD Studio")
        title.setObjectName("welcomeTitle")
        title.setStyleSheet("font-size:26px;font-weight:800;letter-spacing:.4px")
        subtitle = QLabel(
            "Design packets visually, then export ASN.1, ACN and ICD documents.\n"
            "Nothing is loaded yet — choose how to begin."
        )
        subtitle.setObjectName("muted")
        subtitle.setStyleSheet("font-size:13px")
        layout.addWidget(title)
        layout.addWidget(subtitle)
        layout.addSpacing(10)
        self.open_button = QPushButton("Open ICD")
        self.open_button.setToolTip("Open an editable project (.json) or import ASN.1/ACN models (.asn, .asn1, .acn)")
        self.open_button.setObjectName("welcomeOpen")
        self.new_button = QPushButton("New ICD")
        self.new_button.setToolTip("Start an empty ICD with one PDU packet type")
        self.new_button.setObjectName("welcomeNew")
        self.demo_button = QPushButton("Demo ICD")
        self.demo_button.setToolTip("Load the TelemetryPacket demonstration model")
        self.demo_button.setObjectName("welcomeDemo")
        row = QHBoxLayout()
        row.setSpacing(10)
        for button in (self.open_button, self.new_button, self.demo_button):
            button.setMinimumHeight(40)
            button.setSizePolicy(QSizePolicy.Policy.Expanding, QSizePolicy.Policy.Fixed)
            row.addWidget(button)
        layout.addLayout(row)
        self.status = QLabel("")
        self.status.setObjectName("muted")
        self.status.setWordWrap(True)
        layout.addWidget(self.status)
        row_host = QHBoxLayout()
        row_host.addStretch(1)
        row_host.addWidget(card, 6)
        row_host.addStretch(1)
        outer.addLayout(row_host)
        outer.addStretch(2)
        self.open_button.clicked.connect(self.open_requested.emit)
        self.new_button.clicked.connect(self.new_requested.emit)
        self.demo_button.clicked.connect(self.demo_requested.emit)

    def set_status(self, text: str) -> None:
        self.status.setText(text or "")

    def set_busy(self, busy: bool) -> None:
        for button in (self.open_button, self.new_button, self.demo_button):
            button.setEnabled(not busy)


__all__ = ["CodeHighlighter", "CodePreview", "LayoutPanel", "OutputDock", "WelcomePage"]
