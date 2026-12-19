# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Dynamic, non-mutating field and type inspector for the packet editor."""
from __future__ import annotations

import copy
import importlib
import json
from collections.abc import Mapping

from PySide6.QtCore import Qt, QTimer, Signal
from PySide6.QtGui import QIcon
from PySide6.QtWidgets import (
    QAbstractItemView, QCheckBox, QComboBox, QFormLayout, QFrame, QGroupBox, QHBoxLayout,
    QHeaderView, QLabel, QLineEdit, QPlainTextEdit, QPushButton, QScrollArea, QTableWidget,
    QTableWidgetItem, QTabWidget, QVBoxLayout, QWidget,
)

try:
    from .icons import icon
except ImportError:
    try:
        from icons import icon
    except ImportError:
        def icon(name, size=20, color="#C4B5FD"):
            return QIcon()

FALLBACK_KINDS = (
    "INTEGER", "REAL", "BOOLEAN", "ENUMERATED", "IA5String", "NumericString", "OCTET_STRING", "BIT_STRING",
    "NULL", "SEQUENCE", "SEQUENCE_OF", "CHOICE", "REFERENCE", "ACN_INTEGER", "ACN_BOOLEAN", "ACN_STRING", "ACN_NULL",
)
SIZEABLE = {"IA5String", "NumericString", "OCTET_STRING", "BIT_STRING", "SEQUENCE_OF", "ACN_STRING"}
INTEGER_LIKE = {"INTEGER", "ACN_INTEGER", "ENUMERATED"}
ACN_ONLY = {"ACN_INTEGER", "ACN_BOOLEAN", "ACN_STRING", "ACN_NULL"}
STRINGS = {"IA5String", "NumericString", "ACN_STRING"}
BOOLEANS = {"BOOLEAN", "ACN_BOOLEAN"}
NULLS = {"NULL", "ACN_NULL"}
CONSTRAINED = INTEGER_LIKE | SIZEABLE | {"REAL"}
EXPRESSION_TIP = "Enter an ACN expression or pattern. asn1scc performs final validation."
KNOWN_PROPERTIES = {
    "encoding", "size", "fixed_size", "endianness", "termination_pattern", "pattern", "mapping_function", "align",
    "present_when", "determinant", "condition", "min", "max", "min_length", "max_length", "min_count", "max_count",
    "alphabet", "enum_values", "enum_acn_values", "encode_values", "length_mode", "external_field", "true_value", "false_value",
    "post_encoding", "pre_decoding", "save_position", "advanced_properties",
    "raw_acn_properties", "raw_acn_block", "raw_acn_override",
}

def _model():
    """Import the optional core only when the widget needs its constants."""
    try:
        return importlib.import_module("..model", package=__package__)
    except (ImportError, ValueError, TypeError):
        try:
            return importlib.import_module("model")
        except ImportError:
            return None

def _value(record, key, default=None):
    return record.get(key, default) if isinstance(record, Mapping) else getattr(record, key, default)

def _text(value):
    return "" if value is None else str(value)

class Inspector(QWidget):
    """Edit requests only: the owner applies changes to the core model."""

    edit_requested = Signal(str, dict)
    type_edit_requested = Signal(str, dict)

    def __init__(self, parent=None):
        super().__init__(parent)
        self.setObjectName("inspector")
        self.setMinimumWidth(330)
        self.field = None
        self.project = None
        self.type_definition = None
        self.layout_row = None
        self._loading = True
        self._pending_field = {}
        self._pending_type = {}
        self._row_labels = {}
        self._enum_values = []
        self._parameters = []
        self._timer = QTimer(self, singleShot=True, interval=400)
        self._timer.timeout.connect(self._flush)
        model = _model()
        self._kinds = tuple(getattr(model, "FIELD_KINDS", FALLBACK_KINDS))
        self._sizeable = set(getattr(model, "SIZEABLE_KINDS", SIZEABLE)) | {"ACN_STRING"}

        outer = QVBoxLayout(self)
        outer.setContentsMargins(10, 10, 10, 10)
        header = QFrame()
        header.setObjectName("card")
        header.setProperty("class", "card")
        head_layout = QVBoxLayout(header)
        self.title_label = QLabel("Inspector")
        self.title_label.setStyleSheet("font-size:16px;font-weight:700;background:transparent;border:none")
        self.subtitle_label = QLabel("Select a field to edit")
        self.subtitle_label.setObjectName("muted")
        self.kind_badge = QLabel("")
        self.kind_badge.setObjectName("badge")
        for label in (self.title_label, self.subtitle_label, self.kind_badge):
            head_layout.addWidget(label)
        outer.addWidget(header)
        self.tabs = QTabWidget()
        outer.addWidget(self.tabs, 1)
        self._build_general()
        self._build_asn1()
        self._build_acn()
        self._build_advanced()
        self._loading = False
        self.set_field(None)

    def _tab(self, title):
        scroll = QScrollArea()
        scroll.setWidgetResizable(True)
        scroll.setFrameShape(QFrame.Shape.NoFrame)
        form = QFormLayout()
        form.setContentsMargins(10, 12, 10, 12)
        form.setSpacing(9)
        form.setFieldGrowthPolicy(QFormLayout.FieldGrowthPolicy.AllNonFixedFieldsGrow)
        content = QWidget()
        content.setLayout(form)
        scroll.setWidget(content)
        self.tabs.addTab(scroll, title)
        return form

    def _row(self, form, label, widget):
        form.addRow(label, widget); self._row_labels[widget] = form.labelForField(widget)
        return widget

    def _line(self, form, label, key=None, prop=None, tip=""):
        edit = QLineEdit(); edit.setClearButtonEnabled(True)
        if tip:
            edit.setToolTip(tip)
        self._row(form, label, edit)
        if key or prop:
            change = (lambda value, k=key: {k: value}) if key else (lambda value, k=prop: {"properties": {k: value}})
            edit.textChanged.connect(lambda value: self._queue_field(change(value)))
            edit.editingFinished.connect(self._flush)
        return edit

    def _combo(self, form, label, values, key=None, prop=None, editable=False):
        combo = QComboBox(); combo.setEditable(editable)
        combo.addItems(values); self._row(form, label, combo)
        if key or prop:
            if editable and combo.lineEdit():
                combo.currentTextChanged.connect(
                    lambda value: self._editable_combo_changed(combo, key, prop))
                combo.lineEdit().textEdited.connect(
                    lambda value: self._queue_field({key: value} if key else {"properties": {prop: value}}))
                combo.lineEdit().editingFinished.connect(self._flush)
            else:
                combo.currentIndexChanged.connect(lambda *_: self._combo_changed(combo, key, prop))
        return combo

    def _check(self, form, label, key=None, prop=None):
        check = QCheckBox(label); form.addRow("", check)
        check.toggled.connect(lambda value: self._immediate_field(
            {key: bool(value)} if key else {"properties": {prop: bool(value)}}))
        return check

    def _build_general(self):
        form = self._tab("General")
        self.name_edit, self.comment_edit, self.unit_edit = (
            self._line(form, label, key=key) for label, key in (("Name", "name"), ("Comment", "comment"), ("Unit", "unit")))
        self.kind_combo = QComboBox()
        self.kind_combo.addItems(self._kinds)
        self._row(form, "Kind", self.kind_combo)
        self.kind_combo.currentIndexChanged.connect(self._kind_changed)
        self.optional_check = self._check(form, "Optional", key="optional")
        self.optional_check.toggled.connect(lambda _: self._update_availability() if not self._loading else None)
        self.acn_only_check = self._check(form, "ACN-only (omit from ASN.1)", key="acn_only")
        self.reference_combo = self._combo(form, "Reference target", [""], key="reference_name", editable=False)
        self.declared_type_edit = self._line(form, "Declared type", key="declared_type")
        self.pdu_check = QCheckBox("Protocol data unit (PDU)")
        form.addRow("", self.pdu_check)
        self.pdu_check.toggled.connect(self._pdu_changed)
        self.type_comment_edit = self._line(form, "Type comment")
        self.type_comment_edit.textChanged.connect(lambda value: self._queue_type({"comment": value}))
        self.type_comment_edit.editingFinished.connect(self._flush)

    def _build_asn1(self):
        form = self._tab("ASN.1"); self.min_edit, self.max_edit = QLineEdit(), QLineEdit()
        for edit, label, which in ((self.min_edit, "Minimum", "min"), (self.max_edit, "Maximum", "max")):
            edit.setToolTip(EXPRESSION_TIP); self._row(form, label, edit)
            edit.textChanged.connect(lambda value, key=which: self._constraint_changed(key, value))
            edit.editingFinished.connect(self._flush)
        self.alphabet_edit = self._line(form, "Alphabet constraint", prop="alphabet", tip=EXPRESSION_TIP)
        self.enum_box = QGroupBox("Enumerated values"); enum_layout = QVBoxLayout(self.enum_box)
        self.enum_table = QTableWidget(0, 3); self.enum_table.setHorizontalHeaderLabels(["Name", "ASN.1 value", "ACN wire value"])
        self._setup_table(self.enum_table); self.enum_table.itemChanged.connect(self._enum_item_changed)
        enum_layout.addWidget(self.enum_table); buttons = QHBoxLayout()
        self.add_enum_button = self._button("Add", "add", self._add_enum)
        self.remove_enum_button = self._button("Remove", "remove", self._remove_enum)
        self.up_enum_button = self._button("Move up", "up", lambda: self._move_enum(-1))
        self.down_enum_button = self._button("Move down", "down", lambda: self._move_enum(1))
        for button in (self.add_enum_button, self.remove_enum_button, self.up_enum_button, self.down_enum_button):
            buttons.addWidget(button)
        enum_layout.addLayout(buttons); self.enum_error = QLabel("", objectName="muted")
        self.enum_error.setWordWrap(True); enum_layout.addWidget(self.enum_error)
        form.addRow(self.enum_box); self.enum_values_table = self.enum_table

    def _build_acn(self):
        form = self._tab("ACN"); self.kind_hint = QLabel("", objectName="muted")
        self.kind_hint.setWordWrap(True); form.addRow(self.kind_hint)
        encodings = ["", "pos-int", "twos-complement", "ASCII", "BCD", "IEEE754-1985-32", "IEEE754-1985-64"]
        self.encoding_combo = self._combo(form, "Encoding (blank = uPER)", encodings, prop="encoding", editable=True)
        self.encode_values_check = self._check(form, "encode-values (use enumerant values)", prop="encode_values")
        self.endian_combo = self._combo(form, "Endian", ["big", "little"], prop="endianness")
        self.size_edit = self._line(form, "Size expression", tip=EXPRESSION_TIP)
        self.size_edit.textChanged.connect(lambda value: self._queue_field({"properties": {"size": value, "fixed_size": ""}}))
        self.size_edit.editingFinished.connect(self._flush); modes = ["embedded", "fixed", "external", "null_terminated", "deduced"]
        self.length_combo = self._combo(form, "Length mode", modes, prop="length_mode")
        self.alignment_combo = self._combo(form, "Alignment", ["none", "byte", "word", "dword"], prop="align")
        for attr, label, prop in (
            ("external_edit", "External determinant", "external_field"),
            ("termination_edit", "Termination pattern", "termination_pattern"),
            ("pattern_edit", "Fixed pattern", "pattern"),
            ("present_when_edit", "Present when", "present_when"),
            ("determinant_edit", "CHOICE determinant", "determinant"),
            ("condition_edit", "Alternative condition", "condition"),
            ("true_value_edit", "Boolean true value", "true_value"),
            ("false_value_edit", "Boolean false value", "false_value"),
        ):
            setattr(self, attr, self._line(form, label, prop=prop, tip=EXPRESSION_TIP))

    def _build_advanced(self):
        form = self._tab("Advanced"); self.arguments_edit = QPlainTextEdit()
        self.arguments_edit.setPlaceholderText("One ACN argument expression per line"); self.arguments_edit.setMaximumHeight(85)
        self._row(form, "ACN arguments", self.arguments_edit); self.arguments_edit.textChanged.connect(self._arguments_changed)
        self.element_arguments_edit = QPlainTextEdit(); self.element_arguments_edit.setMaximumHeight(85)
        self.element_arguments_edit.setPlaceholderText("Arguments passed to each SEQUENCE OF element (ACN v2)")
        self._row(form, "Element arguments", self.element_arguments_edit); self.element_arguments_edit.textChanged.connect(self._element_arguments_changed)
        for attr, label, prop in (("mapping_edit", "Mapping function", "mapping_function"),
                                  ("post_encoding_edit", "Post-encoding hook", "post_encoding"),
                                  ("pre_decoding_edit", "Pre-decoding hook", "pre_decoding")):
            setattr(self, attr, self._line(form, label, prop=prop, tip=EXPRESSION_TIP))
        self.save_position_check = self._check(form, "Save position (inserted NULL)", prop="save_position")
        self.raw_properties_edit = QPlainTextEdit()
        self.raw_properties_edit.setPlaceholderText("encoding pos-int, size 8  (contents of [ ... ]; empty means [])")
        self.raw_properties_edit.setMaximumHeight(80)
        self._row(form, "Raw ACN properties", self.raw_properties_edit)
        self.raw_properties_edit.textChanged.connect(self._raw_properties_changed)
        self.raw_block_edit = QPlainTextEdit()
        self.raw_block_edit.setPlaceholderText("Nested ACN assignments, without outer { ... }")
        self.raw_block_edit.setMaximumHeight(110)
        self._row(form, "Raw nested ACN block", self.raw_block_edit)
        self.raw_block_edit.textChanged.connect(self._raw_block_changed)
        self.raw_override_check = self._check(form, "Preserve raw ACN instead of structured properties", prop="raw_acn_override")
        self.json_edit = QPlainTextEdit()
        self.json_edit.setPlaceholderText('{ "extra_property": "value" }'); self.json_edit.setMinimumHeight(100)
        self._row(form, "Custom metadata (JSON; not exported as ACN)", self.json_edit)
        self.apply_json_button = self._button("Apply JSON", "validate", self._apply_json)
        self.apply_json_button.setObjectName("primaryButton"); self.apply_json_button.setProperty("class", "primaryButton")
        form.addRow("", self.apply_json_button); self.json_error = QLabel("")
        self.json_error.setWordWrap(True); self.json_error.setStyleSheet("color:#FB7185;background:transparent;border:none")
        form.addRow(self.json_error); self.parameters_box = QGroupBox("Type ACN parameters")
        params_layout = QVBoxLayout(self.parameters_box); self.parameters_table = QTableWidget(0, 2)
        self.parameters_table.setHorizontalHeaderLabels(["Name", "Type name"]); self._setup_table(self.parameters_table)
        self.parameters_table.setMaximumHeight(150); self.parameters_table.itemChanged.connect(self._parameter_item_changed)
        params_layout.addWidget(self.parameters_table); param_buttons = QHBoxLayout()
        self.add_parameter_button = self._button("Add", "add", self._add_parameter)
        self.remove_parameter_button = self._button("Remove", "remove", self._remove_parameter)
        for button in (self.add_parameter_button, self.remove_parameter_button):
            param_buttons.addWidget(button)
        param_buttons.addStretch(1); params_layout.addLayout(param_buttons)
        form.addRow(self.parameters_box); self.type_parameters_table = self.parameters_table

    def _setup_table(self, table):
        table.setSelectionBehavior(QAbstractItemView.SelectionBehavior.SelectRows)
        table.setSelectionMode(QAbstractItemView.SelectionMode.SingleSelection); table.verticalHeader().hide()
        table.horizontalHeader().setSectionResizeMode(QHeaderView.ResizeMode.Stretch); table.setAlternatingRowColors(True)
        table.setMinimumHeight(110)

    def _button(self, text, icon_name, slot):
        button = QPushButton(text); button.setIcon(icon(icon_name, 15))
        button.clicked.connect(slot)
        return button

    def set_field(self, field_or_None, project=None, type_definition=None, layout_row=None):
        """Populate every editor from *field_or_None*, without emitting requests."""
        self._timer.stop()
        self._pending_field.clear(); self._pending_type.clear()
        self._loading = True
        try:
            self.field = field_or_None; self.project = project
            self.type_definition = type_definition; self.layout_row = layout_row
            field = field_or_None; props = self._props()
            self.tabs.setEnabled(field is not None)
            self.title_label.setText(_text(_value(field, "name", "")) or "Inspector" if field is not None else "Inspector")
            self.subtitle_label.setText("Field properties" if field is not None else "Select a field to edit")
            self.kind_badge.setText(_text(_value(field, "kind", ""))); self.kind_badge.setVisible(field is not None)
            for edit, key in ((self.name_edit, "name"), (self.comment_edit, "comment"), (self.unit_edit, "unit")):
                edit.setText(_text(_value(field, key, "")))
            kind = _text(_value(field, "kind", ""))
            if kind and self.kind_combo.findText(kind) < 0:
                self.kind_combo.addItem(kind)
            self.kind_combo.setCurrentIndex(self.kind_combo.findText(kind) if kind else -1)
            self.optional_check.setChecked(bool(_value(field, "optional", False)))
            self.acn_only_check.setChecked(bool(_value(field, "acn_only", False)))
            self._populate_references(_text(_value(field, "reference_name", "")))
            self.declared_type_edit.setText(_text(_value(field, "declared_type", ""))); root = self._is_root()
            definition = type_definition; self.pdu_check.setChecked(bool(_value(definition, "pdu", False)))
            self.type_comment_edit.setText(_text(_value(definition, "comment", ""))); self.pdu_check.setVisible(root)
            self.type_comment_edit.setVisible(root); self._row_labels[self.type_comment_edit].setVisible(root)
            for edit, which in ((self.min_edit, "min"), (self.max_edit, "max")):
                edit.setText(self._constraint_value(which))
            self.alphabet_edit.setText(_text(props.get("alphabet", "")))
            raw_enum = field.get_enum_values() if field is not None and hasattr(field, "get_enum_values") else props.get("enum_values", [])
            self._enum_values = self._clean_enum(raw_enum)
            self._enum_acn_values = dict(props.get("enum_acn_values", {}) or {})
            self._apply_enum_acn_values(); self._populate_enum()
            self.encode_values_check.setChecked(bool(props.get("encode_values", False)))
            for combo, key, default in (
                (self.encoding_combo, "encoding", ""), (self.endian_combo, "endianness", "big"),
                (self.length_combo, "length_mode", "embedded"), (self.alignment_combo, "align", "none"),
            ):
                combo.setCurrentText(_text(props.get(key, default)) or default)
            self.size_edit.setText(self._size_value())
            for edit, key in (
                (self.external_edit, "external_field"), (self.termination_edit, "termination_pattern"),
                (self.pattern_edit, "pattern"), (self.present_when_edit, "present_when"),
                (self.determinant_edit, "determinant"), (self.condition_edit, "condition"),
                (self.true_value_edit, "true_value"), (self.false_value_edit, "false_value"),
            ):
                edit.setText(_text(props.get(key, "")))
            self.arguments_edit.setPlainText("\n".join(_text(v) for v in _value(field, "arguments", []) or []))
            self.element_arguments_edit.setPlainText("\n".join(_text(v) for v in _value(field, "element_arguments", []) or []))
            for edit, key in ((self.mapping_edit, "mapping_function"),
                              (self.post_encoding_edit, "post_encoding"),
                              (self.pre_decoding_edit, "pre_decoding")):
                edit.setText(_text(props.get(key, "")))
            self.save_position_check.setChecked(bool(props.get("save_position", False)))
            self.raw_properties_edit.setPlainText(_text(props.get("raw_acn_properties", "")))
            self.raw_block_edit.setPlainText(_text(props.get("raw_acn_block", "")))
            self.raw_override_check.setChecked(bool(props.get("raw_acn_override", False)))
            extra = {k: copy.deepcopy(v) for k, v in props.items() if k not in KNOWN_PROPERTIES}
            try:
                self.json_edit.setPlainText(json.dumps(extra, indent=2, sort_keys=True))
            except (TypeError, ValueError):
                self.json_edit.setPlainText(json.dumps(extra, indent=2, sort_keys=True, default=str))
            self._show_json_error(""); self._parameters = self._clean_parameters(_value(definition, "parameters", []) or [])
            self._populate_parameters(); self.enum_error.clear()
            self._update_availability(kind)
        finally:
            self._loading = False

    def _raw_properties_changed(self):
        if not self._loading:
            self._queue_field({"properties": {
                "raw_acn_properties": self.raw_properties_edit.toPlainText().strip(),
                "raw_acn_override": True,
            }})

    def _raw_block_changed(self):
        if not self._loading:
            self._queue_field({"properties": {
                "raw_acn_block": self.raw_block_edit.toPlainText().strip(),
                "raw_acn_override": True,
            }})

    def _props(self):
        props = _value(self.field, "properties", {}) if self.field is not None else {}
        return props if isinstance(props, Mapping) else {}

    def _populate_references(self, current):
        self.reference_combo.clear()
        self.reference_combo.addItem("", "")
        project = self.project
        modules = list(_value(project, "modules", []) or [])
        if not modules:
            # Compatibility with light-weight project doubles used by old tests.
            modules = [project]
        active = _value(project, "current_module", None)
        active_id = _text(_value(active, "id", ""))
        names = []
        for module in modules:
            module_name = _text(_value(module, "name", ""))
            module_id = _text(_value(module, "id", ""))
            is_active = not active_id or module_id == active_id or module is active
            for definition in _value(module, "types", []) or []:
                type_name = _text(_value(definition, "name", ""))
                if not type_name:
                    continue
                value = type_name if is_active else f"{module_name}.{type_name}"
                label = type_name if is_active else f"{module_name}  →  {type_name}"
                names.append(value)
                self.reference_combo.addItem(label, value)
        if current and current not in names:
            self.reference_combo.addItem(current, current)
        index = self.reference_combo.findData(current)
        self.reference_combo.setCurrentIndex(index if index >= 0 else 0)
        # Editable QComboBox may reset index/text while items are inserted.
        # Synchronize both representations without emitting a user edit.
        if index >= 0:
            self.reference_combo.setCurrentText(
                self.reference_combo.itemText(index)
            )
        self.reference_combo.setToolTip(
            "Local types use their ASN.1 name. External choices are stored as "
            "Module.Type and generate IMPORTS Type FROM Module; automatically."
        )

    def _constraint_value(self, which):
        if self.field is None:
            return ""
        method = getattr(self.field, "get_" + which, None)
        if callable(method):
            try:
                return _text(method())
            except (TypeError, ValueError, AttributeError):
                pass
        kind = _text(_value(self.field, "kind", ""))
        suffix = "_length" if kind in STRINGS else "_count" if kind in {"OCTET_STRING", "BIT_STRING", "SEQUENCE_OF"} else ""
        return _text(self._props().get(which + suffix, self._props().get(which, "")))

    def _constraint_key(self, which):
        kind = self.kind_combo.currentText()
        suffix = "_length" if kind in STRINGS else "_count" if kind in {"OCTET_STRING", "BIT_STRING", "SEQUENCE_OF"} else ""
        return which + suffix

    def _size_value(self):
        if self.field is not None and hasattr(self.field, "get_size"):
            try:
                return _text(self.field.get_size())
            except (TypeError, ValueError, AttributeError):
                pass
        props = self._props(); fixed = props.get("fixed_size", "")
        return _text(fixed if fixed not in (None, "") else props.get("size", ""))

    def _is_root(self):
        if self.field is None:
            return False
        root = _value(self.type_definition, "root", None)
        if root is not None and _text(_value(root, "id", "")) == _text(_value(self.field, "id", "")):
            return True
        if bool(_value(self.layout_row, "root", False) or _value(self.layout_row, "is_root", False)):
            return True
        depth = _value(self.layout_row, "depth", None)
        try:
            return depth is not None and int(depth) == 0
        except (TypeError, ValueError):
            return False

    def _parent_kind(self):
        explicit = _text(_value(self.layout_row, "parent_kind", ""))
        if explicit:
            return explicit
        field_id = _text(_value(self.field, "id", ""))
        for definition in _value(self.project, "types", []) or []:
            root = _value(definition, "root", None)
            if root is None or not hasattr(root, "walk"):
                continue
            for node in root.walk():
                for child in getattr(node, "children", []) or []:
                    if child is self.field or _text(_value(child, "id", "")) == field_id:
                        return _text(_value(node, "kind", ""))
        return ""

    def _update_availability(self, kind=None):
        kind = kind or self.kind_combo.currentText(); exists = self.field is not None
        root = self._is_root(); parent = self._parent_kind()
        sizeable = exists and (kind in self._sizeable or kind in INTEGER_LIKE)
        choice_child = parent == "CHOICE" or bool(_value(self.layout_row, "alternative", False))
        self._enable(self.reference_combo, kind == "REFERENCE"); self._enable(self.arguments_edit, kind == "REFERENCE")
        self._enable(self.element_arguments_edit, kind == "SEQUENCE_OF")
        self._enable(self.encode_values_check, exists and kind == "ENUMERATED")
        self._enable(self.declared_type_edit, kind in ACN_ONLY); self._enable(self.optional_check, exists and not root)
        self.pdu_check.setEnabled(root and bool(self._type_id())); self.type_comment_edit.setEnabled(root and bool(self._type_id()))
        constrained = exists and kind in CONSTRAINED; self._enable(self.min_edit, constrained)
        self._enable(self.max_edit, constrained); self._enable(self.alphabet_edit, exists and kind in STRINGS)
        self.enum_box.setEnabled(exists and kind == "ENUMERATED")
        for widget in (self.enum_table, self.add_enum_button, self.remove_enum_button,
                       self.up_enum_button, self.down_enum_button):
            widget.setEnabled(exists and kind == "ENUMERATED")
        scalar = exists and kind not in {"SEQUENCE", "SEQUENCE_OF", "CHOICE", "REFERENCE"}; self._enable(self.encoding_combo, scalar)
        self._enable(self.endian_combo, exists and kind in INTEGER_LIKE | {"REAL"}); self._enable(self.size_edit, sizeable)
        self._enable(self.length_combo, sizeable); length = self.length_combo.currentText()
        self._enable(self.external_edit, sizeable and length == "external")
        self._enable(self.termination_edit, sizeable and length == "null_terminated")
        self._enable(self.pattern_edit, exists and kind in NULLS | BOOLEANS)
        self._enable(self.alignment_combo, exists)
        self._enable(self.present_when_edit, exists and (self.optional_check.isChecked() or choice_child))
        self._enable(self.determinant_edit, exists and kind in {"CHOICE", "REFERENCE"}); self._enable(self.condition_edit, exists and choice_child)
        self._enable(self.true_value_edit, exists and kind in BOOLEANS); self._enable(self.false_value_edit, exists and kind in BOOLEANS)
        self.save_position_check.setEnabled(exists and (kind == "ACN_NULL" or (kind == "NULL" and self.acn_only_check.isChecked())))
        self._enable(self.mapping_edit, exists and kind in {"INTEGER", "ACN_INTEGER", "ENUMERATED", "REFERENCE"})
        self._enable(self.post_encoding_edit, exists and kind == "SEQUENCE")
        self._enable(self.pre_decoding_edit, exists and kind == "SEQUENCE")
        hints = {
            "size": "Size/length controls apply to strings, repeated fields, integers and enums.",
            "choice": "CHOICE determinant belongs to the CHOICE; conditions belong to its alternatives.",
            "enum": "Edit enumerated names and integer values in the ASN.1 tab.",
            "reference": "Choose a named type or type a reference; arguments are in Advanced.",
        }
        hint = hints["size"] if sizeable else hints["choice"] if kind == "CHOICE" or choice_child else hints["enum"] if kind == "ENUMERATED" else hints["reference"] if kind == "REFERENCE" else "Blank encoding means uPER. Expressions are checked finally by asn1scc."
        self.kind_hint.setText(f"{kind or 'No kind'} · {hint}"); params = self.type_definition is not None and bool(self._type_id())
        self.parameters_box.setVisible(self.type_definition is not None); self.parameters_box.setEnabled(params)
        self.parameters_table.setEnabled(params); self.add_parameter_button.setEnabled(params)
        self.remove_parameter_button.setEnabled(params)

    def _enable(self, widget, enabled):
        widget.setEnabled(bool(enabled)); label = self._row_labels.get(widget)
        if label is not None:
            label.setEnabled(bool(enabled))

    def _type_id(self):
        return _text(_value(self.type_definition, "id", "") or _value(self.layout_row, "type_id", ""))

    def _queue_field(self, changes):
        if self._loading or self.field is None:
            return
        for key, value in changes.items():
            if key == "properties":
                self._pending_field.setdefault("properties", {}).update(value)
            else:
                self._pending_field[key] = value
        self._timer.start()

    def _queue_type(self, changes):
        if self._loading or not self._type_id() or not self._is_root():
            return
        self._pending_type.update(changes); self._timer.start()

    def _flush(self):
        self._timer.stop()
        if self._loading:
            return
        field_changes, type_changes = self._pending_field, self._pending_type; self._pending_field, self._pending_type = {}, {}
        if field_changes and self.field is not None:
            self.edit_requested.emit(_text(_value(self.field, "id", "")), field_changes)
        if type_changes and self._type_id():
            self.type_edit_requested.emit(self._type_id(), type_changes)

    def _immediate_field(self, changes):
        self._flush()
        if not self._loading and self.field is not None and changes:
            self.edit_requested.emit(_text(_value(self.field, "id", "")), changes)

    def _immediate_type(self, changes):
        self._flush()
        if not self._loading and self._type_id() and changes:
            self.type_edit_requested.emit(self._type_id(), changes)

    def _commit_combo(self, combo, key, prop):
        # A selection supersedes text still pending from the same editable combo.
        # Reference items display "Module → Type" but store "Module.Type".
        value = combo.currentData() if combo is getattr(self, "reference_combo", None) \
            and combo.currentData() is not None else combo.currentText()
        changes = {key: value} if key else {"properties": {prop: value}}
        if key:
            self._pending_field.pop(key, None)
        else:
            pending = self._pending_field.get("properties", {})
            pending.pop(prop, None)
            if not pending:
                self._pending_field.pop("properties", None)
        self._immediate_field(changes)

    def _combo_changed(self, combo, key, prop):
        if combo is getattr(self, "reference_combo", None) and combo.currentData() is not None:
            if not self._loading:
                self._commit_combo(combo, key, prop)
            return
        if not self._loading:
            self._commit_combo(combo, key, prop)
            if prop == "length_mode":
                self._update_availability()

    def _editable_combo_changed(self, combo, key, prop):
        # Typing also changes currentText; unmodified line edits indicate selection.
        if self._loading:
            return
        if combo is getattr(self, "reference_combo", None):
            index = combo.currentIndex()
            if index >= 0 and combo.itemText(index) == combo.currentText() \
                    and combo.currentData() is not None:
                self._commit_combo(combo, key, prop)
        elif combo.lineEdit() and not combo.lineEdit().isModified():
            self._commit_combo(combo, key, prop)

    def _kind_changed(self, *_):
        if self._loading:
            return
        kind = self.kind_combo.currentText(); self._immediate_field({"kind": kind})
        self.kind_badge.setText(kind); self._update_availability(kind)

    def _constraint_changed(self, which, value):
        self._queue_field({"properties": {self._constraint_key(which): value}})

    def _pdu_changed(self, checked):
        if self._is_root():
            self._immediate_type({"pdu": bool(checked)})

    def _arguments_changed(self):
        if self._loading:
            return
        arguments = [line.strip() for line in self.arguments_edit.toPlainText().splitlines() if line.strip()]
        self._queue_field({"arguments": arguments})

    def _element_arguments_changed(self):
        if self._loading:
            return
        arguments = [line.strip() for line in self.element_arguments_edit.toPlainText().splitlines() if line.strip()]
        self._queue_field({"element_arguments": arguments})

    def _apply_enum_acn_values(self):
        for item in self._enum_values:
            item["acn_value"] = self._enum_acn_values.get(item["name"], "")

    def _clean_enum(self, raw):
        result = []
        for item in raw or []:
            if not isinstance(item, Mapping):
                continue
            try:
                number = int(item.get("value", 0))
            except (TypeError, ValueError):
                number = 0
            result.append({"name": _text(item.get("name", "")), "value": number})
        return result

    def _populate_table(self, table, rows, keys):
        was_loading = self._loading; self._loading = True
        try:
            table.setRowCount(0); table.setRowCount(len(rows))
            for row, record in enumerate(rows):
                for column, key in enumerate(keys):
                    item = QTableWidgetItem(_text(record.get(key, "")))
                    if table is self.enum_table and column == 1:
                        item.setTextAlignment(int(Qt.AlignmentFlag.AlignRight | Qt.AlignmentFlag.AlignVCenter))
                    table.setItem(row, column, item)
        finally:
            self._loading = was_loading

    def _populate_enum(self):
        self._apply_enum_acn_values()
        self._populate_table(self.enum_table, self._enum_values, ("name", "value", "acn_value"))

    def _emit_enum(self):
        values = [{key: item[key] for key in ("name", "value")} for item in self._enum_values]
        overrides = {item["name"]: item["acn_value"] for item in self._enum_values if item.get("acn_value") not in (None, "")}
        self._immediate_field({"properties": {"enum_values": values, "enum_acn_values": overrides}})

    def _enum_item_changed(self, item):
        row, column = item.row(), item.column()
        if self._loading or self.field is None or self.kind_combo.currentText() != "ENUMERATED" or row >= len(self._enum_values):
            return
        if column == 0:
            self._enum_values[row]["name"] = item.text()
        elif column in (1, 2):
            key = "value" if column == 1 else "acn_value"
            try:
                value = int(item.text().strip(), 0)
            except ValueError:
                if column == 2 and not item.text().strip():
                    self._enum_values[row][key] = ""
                    self._emit_enum()
                    return
                self.enum_error.setText("Value must be an integer; the invalid edit was not applied.")
                was_loading = self._loading
                self._loading = True
                try:
                    item.setText(str(self._enum_values[row].get(key, "")))
                finally:
                    self._loading = was_loading
                return
            self._enum_values[row][key] = value
        else:
            return
        self.enum_error.clear(); self._emit_enum()

    def _add_enum(self):
        if self.field is None or self.kind_combo.currentText() != "ENUMERATED":
            return
        value = max((item["value"] for item in self._enum_values), default=-1) + 1
        name, suffix = f"value_{value}", 1
        while any(item["name"] == name for item in self._enum_values):
            suffix += 1
            name = f"value_{value}_{suffix}"
        self._enum_values.append({"name": name, "value": value, "acn_value": ""}); self._populate_enum()
        self.enum_table.selectRow(len(self._enum_values) - 1); self.enum_error.clear()
        self._emit_enum()

    def _remove_enum(self):
        row = self.enum_table.currentRow()
        if row < 0 or row >= len(self._enum_values):
            return
        del self._enum_values[row]; self._populate_enum()
        if self._enum_values:
            self.enum_table.selectRow(min(row, len(self._enum_values) - 1))
        self._emit_enum()

    def _move_enum(self, delta):
        row = self.enum_table.currentRow(); new_row = row + delta
        if row < 0 or not 0 <= new_row < len(self._enum_values):
            return
        self._enum_values[row], self._enum_values[new_row] = self._enum_values[new_row], self._enum_values[row]; self._populate_enum()
        self.enum_table.selectRow(new_row); self._emit_enum()

    def _clean_parameters(self, raw):
        return [{"name": _text(_value(item, "name", "")), "type_name": _text(_value(item, "type_name", ""))}
                for item in raw if isinstance(item, Mapping)]

    def _populate_parameters(self):
        self._populate_table(self.parameters_table, self._parameters, ("name", "type_name"))

    def _emit_parameters(self):
        self._immediate_type({"parameters": copy.deepcopy(self._parameters)})

    def _parameter_item_changed(self, item):
        row, column = item.row(), item.column()
        if self._loading or self.type_definition is None or row >= len(self._parameters) or column not in (0, 1):
            return
        self._parameters[row]["name" if column == 0 else "type_name"] = item.text()
        self._emit_parameters()

    def _add_parameter(self):
        if self.type_definition is None:
            return
        index = len(self._parameters) + 1
        while any(p["name"] == f"param{index}" for p in self._parameters):
            index += 1
        self._parameters.append({"name": f"param{index}", "type_name": "INTEGER"}); self._populate_parameters()
        self.parameters_table.selectRow(len(self._parameters) - 1); self._emit_parameters()

    def _remove_parameter(self):
        row = self.parameters_table.currentRow()
        if self.type_definition is None or row < 0 or row >= len(self._parameters):
            return
        del self._parameters[row]; self._populate_parameters()
        self._emit_parameters()

    def _show_json_error(self, message):
        self.json_error.setText(message); self.json_error.setVisible(bool(message))

    def _apply_json(self):
        if self.field is None:
            return
        try:
            value = json.loads(self.json_edit.toPlainText() or "{}")
            if not isinstance(value, dict):
                raise ValueError("the top-level JSON value must be an object")
        except (json.JSONDecodeError, ValueError, TypeError) as exc:
            self._show_json_error(f"Invalid JSON: {exc}"); return
        self._show_json_error(""); self._immediate_field({"properties": value})

__all__ = ["Inspector"]
