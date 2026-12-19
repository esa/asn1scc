# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Message editor: edit a value, encode it with asn1scc's Python backend, decode hex."""
from __future__ import annotations

from PySide6.QtCore import Qt
from PySide6.QtWidgets import (
    QComboBox, QDialog, QDialogButtonBox, QFormLayout, QHBoxLayout, QLabel,
    QPlainTextEdit, QPushButton, QSplitter, QVBoxLayout, QWidget,
)

try:
    from ..codec_service import ENCODINGS, ENCODING_LABELS, CodecError, MessageCodec
    from ..model import Project
    from ..values import ValueAssignment, ValueNode, value_to_asn1
    from .constants_dialog import ConstantsDialog
except ImportError:  # pragma: no cover - direct sys.path imports
    from codec_service import ENCODINGS, ENCODING_LABELS, CodecError, MessageCodec
    from model import Project
    from values import ValueAssignment, ValueNode, value_to_asn1
    from ui.constants_dialog import ConstantsDialog



class MessageDialog(QDialog):
    """Encode a typed value and decode an encoded message back into the same editor.

    The value editor is :class:`ConstantsDialog` in embedding mode, so the
    structured tree, node inspector and raw ASN.1 value tab are shared with the
    constant editor instead of duplicated.
    """

    def __init__(self, project: Project, module, definition, value: ValueNode,
                 encoding: str = "uper", parent=None, codec: MessageCodec | None = None):
        super().__init__(parent)
        self.project = project
        self.module = module
        self.definition = definition
        self.codec = codec or MessageCodec()
        self.decoded_value: ValueNode | None = None
        self.setWindowTitle(f"Message editor — {module.name}.{definition.name}")
        self.resize(1180, 780)
        layout = QVBoxLayout(self)
        form = QFormLayout()
        self.encoding = QComboBox()
        for name in ENCODINGS:
            self.encoding.addItem(ENCODING_LABELS[name], name)
        index = self.encoding.findData(encoding)
        if index >= 0:
            self.encoding.setCurrentIndex(index)
        self.root_label = QLabel(f"{module.name}.{definition.name}")
        form.addRow("Root type", self.root_label)
        form.addRow("Encoding", self.encoding)
        layout.addLayout(form)

        splitter = QSplitter(Qt.Orientation.Horizontal)
        layout.addWidget(splitter, 1)
        self.assignment = ValueAssignment(
            name="message",
            type_name=definition.name,
            type_expression=definition.name,
            value=value,
            structured_edit=True,
        )
        self.editor = ConstantsDialog(project, module, self.assignment, self, embed=True)
        self.editor.hide_assignment_header()
        splitter.addWidget(self.editor)

        side = QWidget()
        side_layout = QVBoxLayout(side)
        side_layout.setContentsMargins(0, 0, 0, 0)
        side_layout.addWidget(QLabel("Encoded message (hex for uPER/ACN, XML or hex for XER)"))
        self.encoded_edit = QPlainTextEdit()
        self.encoded_edit.setPlaceholderText("Encode the value, or paste encoded bytes to decode")
        side_layout.addWidget(self.encoded_edit, 1)
        buttons = QHBoxLayout()
        self.encode_button = QPushButton("Encode →")
        self.encode_button.setToolTip("Encode the edited value with asn1scc's generated Python backend")
        self.encode_button.clicked.connect(self.encode)
        buttons.addWidget(self.encode_button)
        self.decode_button = QPushButton("← Decode")
        self.decode_button.setToolTip("Decode the encoded message and replace the edited value")
        self.decode_button.clicked.connect(self.decode)
        buttons.addWidget(self.decode_button)
        buttons.addStretch(1)
        side_layout.addLayout(buttons)
        self.status_label = QLabel("")
        self.status_label.setWordWrap(True)
        side_layout.addWidget(self.status_label)
        side_layout.addWidget(QLabel("Decoded value (read-only ASN.1 value notation)"))
        self.decoded_edit = QPlainTextEdit()
        self.decoded_edit.setReadOnly(True)
        self.decoded_edit.setMinimumHeight(120)
        side_layout.addWidget(self.decoded_edit, 1)
        splitter.addWidget(side)
        splitter.setSizes([700, 480])

        self.buttons = QDialogButtonBox(QDialogButtonBox.StandardButton.Ok | QDialogButtonBox.StandardButton.Cancel)
        self.buttons.button(QDialogButtonBox.StandardButton.Ok).setText("Use value")
        self.buttons.accepted.connect(self._accept)
        self.buttons.rejected.connect(self.reject)
        layout.addWidget(self.buttons)

    # ------------------------------------------------------------- actions
    def selected_encoding(self) -> str:
        return str(self.encoding.currentData())

    def current_value(self) -> ValueNode:
        return self.editor.edited_value()

    def encode(self) -> None:
        try:
            value = self.current_value()
        except Exception as exc:
            self._status(False, f"Value is not valid: {exc}")
            return
        result = self.codec.encode(self.project, self.module, self.definition, value,
                                   self.selected_encoding())
        if not result.ok:
            self._status(False, result.error)
            return
        self.encoded_edit.setPlainText(result.hex)
        self.decoded_value = value
        self.decoded_edit.setPlainText(self._notation(value))
        detail = f"{len(bytes.fromhex(result.hex))} byte(s)"
        if result.bits:
            detail += f", {result.bits} bit(s)"
        self._status(True, f"Encoded {result.encoding.upper()} · {detail}")

    def decode(self) -> None:
        text = self.encoded_edit.toPlainText().strip()
        try:
            result = self.codec.decode(self.project, self.module, self.definition, text,
                                       self.selected_encoding())
        except CodecError as exc:
            self._status(False, str(exc))
            return
        if not result.ok:
            self._status(False, result.error)
            return
        self.decoded_value = result.value
        self.editor.result.value = result.value
        self.editor._structured_dirty = True
        self.editor._rebuild_tree()
        self.editor.error_label.clear()
        self.decoded_edit.setPlainText(self._notation(result.value))
        detail = f"Decoded {result.encoding.upper()} · {result.bits} bit(s) consumed"
        if result.remaining_bits:
            detail += f", {result.remaining_bits} trailing bit(s) ignored"
        self._status(True, detail)

    def value(self) -> ValueNode:
        return self.decoded_value if self.decoded_value is not None else self.current_value()

    # ------------------------------------------------------------- helpers
    def _notation(self, value: ValueNode) -> str:
        try:
            return value_to_asn1(value)
        except Exception as exc:  # an incomplete tree is reported in the status
            return f"<{exc}>"

    def _status(self, ok: bool, text: str) -> None:
        self.status_label.setText(text)
        self.status_label.setStyleSheet("color:#4ADE80" if ok else "color:#FB7185")

    def _accept(self) -> None:
        try:
            self.decoded_value = self.current_value()
        except Exception as exc:
            self._status(False, str(exc))
            return
        self.accept()


__all__ = ["MessageDialog"]
