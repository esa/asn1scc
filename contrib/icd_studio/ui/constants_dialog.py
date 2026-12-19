# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Type-aware editor for ASN.1 value assignments (constants)."""
from __future__ import annotations

import copy
import re

from PySide6.QtCore import Qt, Signal
from PySide6.QtWidgets import (
    QComboBox, QDialog, QDialogButtonBox, QFormLayout, QHBoxLayout, QLabel,
    QLineEdit, QListWidget, QListWidgetItem, QMessageBox, QPlainTextEdit,
    QPushButton, QSplitter, QTabWidget, QTreeWidget, QTreeWidgetItem, QVBoxLayout,
    QWidget,
)

try:
    from ..source_text import balanced_raw_assignment
    from ..values import (
        VALUE_KINDS, ValueAssignment, ValueModelError, ValueNode, default_value,
        validate_value, value_to_asn1,
    )
except ImportError:
    from source_text import balanced_raw_assignment
    from values import (
        VALUE_KINDS, ValueAssignment, ValueModelError, ValueNode, default_value,
        validate_value, value_to_asn1,
    )

_ID = Qt.ItemDataRole.UserRole
_NAME = re.compile(r"^[a-z][A-Za-z0-9]*(?:-[A-Za-z0-9]+)*$")
# The compiler, not this dialog, is the authority for complex type expressions.
_TYPE = re.compile(r"^[A-Za-z][^\r\n]*$")
_COMPOSITE = {"SEQUENCE", "SEQUENCE_OF", "CHOICE"}


def _delimiter_errors(text: str) -> list[str]:
    """Balance-check a raw ASN.1 value (no '::=' requirement)."""
    from source_text import balanced_raw_assignment
    return [error for error in balanced_raw_assignment("value INTEGER ::= " + text)
            if error not in ("Raw assignment must contain ::=",)]


class ConstantsDialog(QDialog):
    """Create or edit one constant without mutating the project on Cancel.

    ``embed`` lets :class:`MessageDialog` reuse the structured value tree and
    raw-value tab in a single dialog; in embedding mode the constant name and
    type selectors are the component/alternative name and are hidden.
    """

    def __init__(self, project, module, assignment=None, parent=None, embed=False):
        super().__init__(parent)
        self.embed = bool(embed)
        self.project = project
        self.module = module
        self.original = assignment
        self.result = copy.deepcopy(assignment) if assignment is not None else ValueAssignment(
            name=self._unique_name(), type_name="INTEGER",
            type_expression="INTEGER", value=default_value("INTEGER"), structured_edit=True,
        )
        self.setWindowTitle("ASN.1 constant" if assignment is None else f"Constant — {assignment.name}")
        self.resize(920, 680)
        layout = QVBoxLayout(self)
        form = QFormLayout()
        self.name_edit = QLineEdit(self.result.name)
        self.type_edit = QComboBox()
        self.type_edit.setEditable(True)
        self.type_edit.addItem("INTEGER")
        self.type_edit.addItem("REAL")
        self.type_edit.addItem("BOOLEAN")
        self.type_edit.addItem("NULL")
        self.type_edit.addItem("IA5String")
        self.type_edit.addItem("NumericString")
        self.type_edit.addItem("OCTET STRING")
        self.type_edit.addItem("BIT STRING")
        self.type_edit.addItem("OBJECT IDENTIFIER")
        self.type_edit.addItem("RELATIVE-OID")
        self.type_edit.addItem("TIME")
        for item in project.all_types():
            owner = project.module_for_type(item)
            name = item.name if owner is module else f"{owner.name}.{item.name}"
            self.type_edit.addItem(name)
        for item in module.value_assignments:
            self.type_edit.addItem(item.type_expression or item.type_name)
        self.type_edit.setCurrentText(self.result.type_expression or self.result.type_name)
        # A separate model backs the editable combo so the filter hides only
        # unneeded rows instead of deleting the selected entry or its text.
        self._type_model = self.type_edit.model()
        self._all_type_names = [self.type_edit.itemText(index)
                                for index in range(self.type_edit.count())]
        self.type_filter = QLineEdit()
        self.type_filter.setPlaceholderText("Filter ASN.1 types by name…")
        self.type_filter.setClearButtonEnabled(True)
        self.type_filter.textChanged.connect(self._filter_types)
        self.comment_edit = QLineEdit(self.result.comment)
        form.addRow("Value name", self.name_edit)
        form.addRow("ASN.1 type", self.type_edit)
        form.addRow("Filter types", self.type_filter)
        form.addRow("Comment", self.comment_edit)
        layout.addLayout(form)
        layout.addWidget(QLabel(
            "Structured editing covers common ASN.1 values. Raw mode accepts any "
            "compiler-supported value notation; asn1scc performs final type checking."
        ))
        self.tabs = QTabWidget()
        layout.addWidget(self.tabs, 1)
        self._build_structured()
        self._build_raw()
        self.error_label = QLabel("")
        self.error_label.setWordWrap(True)
        self.error_label.setStyleSheet("color:#FB7185")
        layout.addWidget(self.error_label)
        if not self.embed:
            buttons = QDialogButtonBox(QDialogButtonBox.StandardButton.Ok | QDialogButtonBox.StandardButton.Cancel)
            buttons.accepted.connect(self._accept)
            buttons.rejected.connect(self.reject)
            layout.addWidget(buttons)
        else:
            self.setWindowFlags(Qt.WindowType.Widget)
            self.tabs.setMinimumHeight(330)
            self._assignment_form = form
        self.name_edit.textChanged.connect(lambda _: self.error_label.clear())
        self.type_edit.currentTextChanged.connect(self._type_changed)
        self.tabs.currentChanged.connect(self._tab_changed)
        self._structured_dirty = self.original is None or self.result.structured_edit

    def hide_assignment_header(self) -> None:
        """Embedded mode: value name/type/filter/comment belong to the component."""
        for widget in (self.name_edit, self.type_edit, self.type_filter, self.comment_edit):
            widget.hide()
        form = getattr(self, "_assignment_form", None)
        if form is None:
            return
        for row in range(form.rowCount()):
            for role in (QFormLayout.ItemRole.LabelRole, QFormLayout.ItemRole.FieldRole):
                item = form.itemAt(row, role)
                if item is not None and item.widget() is not None:
                    item.widget().hide()

    def _unique_name(self):
        used = {item.name for item in self.module.value_assignments}
        index = 1
        while f"value{index}" in used:
            index += 1
        return f"value{index}"

    def _build_structured(self):
        page = QWidget()
        outer = QHBoxLayout(page)
        splitter = QSplitter(Qt.Orientation.Horizontal)
        outer.addWidget(splitter)
        self.tree = QTreeWidget()
        self.tree.setHeaderLabels(["ASN.1 value", "Kind", "Value", "Name / alternative"])
        self.tree.setColumnWidth(0, 250)
        self.tree.setColumnWidth(1, 130)
        self.tree.itemSelectionChanged.connect(self._select_node)
        splitter.addWidget(self.tree)
        editor = QWidget()
        form = QFormLayout(editor)
        self.kind_combo = QComboBox()
        self.kind_combo.addItems(VALUE_KINDS)
        self.kind_combo.currentTextChanged.connect(self._kind_changed)
        form.addRow("Kind", self.kind_combo)
        self.value_edit = QLineEdit()
        self.value_edit.textEdited.connect(self._value_changed)
        form.addRow("Scalar value", self.value_edit)
        self.node_name_edit = QLineEdit()
        self.node_name_edit.textEdited.connect(self._name_changed)
        form.addRow("Component / alternative", self.node_name_edit)
        self.module_edit = QLineEdit()
        self.module_edit.setToolTip("Optional module identity retained for reference resolution; ASN.1 export uses IMPORTS")
        self.module_edit.textEdited.connect(self._module_changed)
        form.addRow("Reference module", self.module_edit)
        tools = QHBoxLayout()
        for text, callback in (("Add child", self._add_child), ("Remove node", self._remove_node),
                               ("Move up", lambda: self._move(-1)), ("Move down", lambda: self._move(1))):
            button = QPushButton(text)
            button.clicked.connect(callback)
            tools.addWidget(button)
        form.addRow(tools)
        self.selection_label = QLabel("Select a value node")
        self.selection_label.setWordWrap(True)
        form.addRow(self.selection_label)
        splitter.addWidget(editor)
        splitter.setSizes([580, 300])
        self.tabs.addTab(page, "Structured")
        self._rebuild_tree()

    def _build_raw(self):
        page = QWidget()
        layout = QVBoxLayout(page)
        self.raw_edit = QPlainTextEdit()
        self.raw_edit.setMinimumHeight(350)
        layout.addWidget(QLabel("Complete ASN.1 value assignment, including its type:"))
        layout.addWidget(self.raw_edit, 1)
        initialize = QPushButton("Initialize from structured editor")
        initialize.clicked.connect(self._initialize_raw)
        layout.addWidget(initialize)
        self.tabs.addTab(page, "Raw ASN.1")
        self.raw_edit.setPlainText(self.result.raw_assignment or self.result.to_asn1())

    def _filter_types(self, text: str) -> None:
        """Show only primitive or project types matching *text*.

        Only rows marked hidden are touched, and the current text is never
        rewritten, so typing a custom type expression keeps working.
        """
        needle = text.strip().lower()
        view = self.type_edit.view()
        model = self._type_model
        for row, name in enumerate(self._all_type_names):
            index = model.index(row, 0)
            view.setRowHidden(row, bool(needle) and needle not in name.lower())
        if needle and self.type_edit.count():
            first = next((row for row, name in enumerate(self._all_type_names)
                          if needle in name.lower()), None)
            if first is not None:
                try:
                    view.setCurrentIndex(model.index(first, 0))
                except Exception:  # pragma: no cover - defensive model mismatch
                    pass

    def _type_changed(self, text):
        if not text.strip():
            return
        kind = self._kind_for_type(text)
        # Do not replace an existing tree merely because the combo emits during init.
        if self.result.value.kind == kind:
            return
        answer = QMessageBox.question(
            self, "Change constant type",
            "Replace the current value tree with a default for the new type?",
            QMessageBox.StandardButton.Yes | QMessageBox.StandardButton.No,
        )
        if answer != QMessageBox.StandardButton.Yes:
            self.type_edit.blockSignals(True)
            self.type_edit.setCurrentText(self.result.type_expression or self.result.type_name)
            self.type_edit.blockSignals(False)
            return
        self.result.value = default_value(kind)
        self.result.mark_type_edit(text.strip(), text.strip())
        resolved = self.project.resolve_reference(text.strip(), self.module)
        if resolved is not None and kind in _COMPOSITE:
            # Selecting a named type seeds an editable skeleton from its
            # components, so a constant for a SEQUENCE/CHOICE starts useful.
            self.result.value = self._value_for_field(resolved[1].root)
        self._structured_dirty = True
        self._rebuild_tree()
        self.raw_edit.setPlainText(self.result.to_asn1())

    def _value_for_field(self, field, depth: int = 0):
        kind = self._kind_for_field(field)
        if depth > 6 or field.kind == "SEQUENCE_OF" and field.children:
            return default_value("SEQUENCE_OF" if kind == "SEQUENCE_OF" else kind)
        node = default_value(kind)
        if kind == "SEQUENCE":
            node.children = [
                self._named_child(child, depth + 1) for child in field.children
                if not child.acn_only and not child.optional
            ]
        elif kind == "CHOICE" and field.children:
            alternative = self._named_child(field.children[0], depth + 1)
            node.children = [alternative]
        elif kind == "SEQUENCE_OF" and field.children:
            node.children = []
        return node

    def _named_child(self, field, depth: int):
        if field.kind == "REFERENCE":
            resolved = self.project.resolve_reference(field.reference_name, self.module)
            if resolved is not None:
                child = self._value_for_field(resolved[1].root, depth)
                child.name = field.name
                return child
            # A reference to a value (ENUMERATED, INTEGER alias, constant) is
            # edited using its own kind; leave the name for the constant editor.
            child = default_value("REFERENCE")
        else:
            child = self._value_for_field(field, depth)
        child.name = field.name
        return child

    def _kind_for_type(self, expression):
        upper = expression.upper()
        if upper.startswith("OCTET STRING"):
            return "OCTET_STRING"
        if upper.startswith("BIT STRING"):
            return "BIT_STRING"
        if upper.startswith("OBJECT IDENTIFIER"):
            return "OID"
        if upper.startswith("RELATIVE-OID"):
            return "RELATIVE_OID"
        if "SEQUENCE" in upper and " OF " in upper:
            return "SEQUENCE_OF"
        for kind in ("INTEGER", "REAL", "BOOLEAN", "ENUMERATED", "IA5STRING", "NUMERICSTRING", "NULL", "SEQUENCE", "CHOICE", "TIME"):
            if upper.startswith(kind):
                return {"IA5STRING": "STRING", "NUMERICSTRING": "STRING"}.get(kind, kind)
        resolved = self.project.resolve_reference(expression, self.module)
        if resolved is not None:
            return self._kind_for_field(resolved[1].root)
        return "RAW"

    def _kind_for_field(self, field):
        return {
            "IA5String": "STRING", "NumericString": "STRING", "OCTET_STRING": "OCTET_STRING",
            "BIT_STRING": "BIT_STRING", "SEQUENCE": "SEQUENCE", "SEQUENCE_OF": "SEQUENCE_OF",
            "CHOICE": "CHOICE", "ENUMERATED": "ENUMERATED", "INTEGER": "INTEGER",
            "REAL": "REAL", "BOOLEAN": "BOOLEAN", "NULL": "NULL",
            "REFERENCE": "REFERENCE",
        }.get(field.kind, "RAW")

    def _rebuild_tree(self):
        selected = self._selected_node()
        self.tree.clear()
        self._items = {}
        self._add_item(self.result.value, None)
        self.tree.expandAll()
        target = self._items.get(selected.id) if selected else self._items.get(self.result.value.id)
        if target is not None:
            self.tree.setCurrentItem(target)
        self._select_node()

    def _add_item(self, node, parent):
        item = QTreeWidgetItem(parent) if parent is not None else QTreeWidgetItem(self.tree)
        item.setData(0, _ID, node.id)
        self._items[node.id] = item
        self._update_item(item, node)
        for child in node.children:
            self._add_item(child, item)
        return item

    def _update_item(self, item, node):
        try:
            summary = value_to_asn1(node).splitlines()[0][:100]
        except ValueModelError:
            # Keep the tree usable while a scalar is temporarily incomplete;
            # assignment() still rejects the invalid value on Accept.
            summary = node.value[:100] or "<incomplete>"
        item.setText(0, summary if node.kind not in _COMPOSITE else node.kind.replace("_", " "))
        item.setText(1, node.kind.replace("_", " "))
        item.setText(2, node.value)
        item.setText(3, node.name)

    def _refresh_item(self, node):
        item = self._items.get(node.id)
        if item is not None:
            self._update_item(item, node)

    def _selected_node(self):
        items = self.tree.selectedItems()
        if not items:
            return None
        node_id = items[0].data(0, _ID)
        return next((node for node in self.result.value.walk() if node.id == node_id), None)

    def _select_node(self):
        node = self._selected_node()
        enabled = node is not None
        for widget in (self.kind_combo, self.value_edit, self.node_name_edit, self.module_edit):
            widget.setEnabled(enabled)
        if node is None:
            self.selection_label.setText("Select a value node")
            return
        self.selection_label.setText(f"Editing {node.kind.replace('_', ' ')} · {node.id}")
        self.kind_combo.blockSignals(True)
        self.kind_combo.setCurrentText(node.kind)
        self.kind_combo.blockSignals(False)
        for edit, value in ((self.value_edit, node.value), (self.node_name_edit, node.name),
                            (self.module_edit, node.reference_module)):
            edit.blockSignals(True)
            edit.setText(value)
            edit.blockSignals(False)
        self.value_edit.setEnabled(node.kind not in _COMPOSITE)
        self.node_name_edit.setEnabled(node is not self.result.value)
        self.module_edit.setEnabled(node.kind == "REFERENCE")

    def _kind_changed(self, kind):
        node = self._selected_node()
        if node is None:
            return
        replacement = default_value(kind)
        node.kind = replacement.kind
        node.value = replacement.value
        node.children = replacement.children
        self._structured_dirty = True
        self._rebuild_tree()

    def _value_changed(self, text):
        node = self._selected_node()
        if node is not None:
            node.value = text
            self._structured_dirty = True
            self._refresh_item(node)

    def _name_changed(self, text):
        node = self._selected_node()
        if node is not None:
            node.name = text
            self._structured_dirty = True
            self._refresh_item(node)

    def _module_changed(self, text):
        node = self._selected_node()
        if node is not None:
            node.reference_module = text.strip()
            self._structured_dirty = True
            self._refresh_item(node)

    def _add_child(self):
        parent = self._selected_node()
        if parent is None or parent.kind not in _COMPOSITE:
            self.error_label.setText("Select a SEQUENCE, SEQUENCE OF, or CHOICE node first")
            return
        if parent.kind == "CHOICE" and parent.children:
            self.error_label.setText("CHOICE accepts exactly one alternative; edit the existing one")
            return
        kind = "INTEGER"
        name = "component" if parent.kind == "SEQUENCE" else "alternative" if parent.kind == "CHOICE" else ""
        child = default_value(kind)
        child.name = name
        parent.children.append(child)
        self._structured_dirty = True
        self._rebuild_tree()

    def _remove_node(self):
        node = self._selected_node()
        if node is None or node is self.result.value:
            return
        def remove(parent):
            for index, child in enumerate(parent.children):
                if child is node:
                    parent.children.pop(index)
                    return True
                if remove(child):
                    return True
            return False
        remove(self.result.value)
        self._structured_dirty = True
        self._rebuild_tree()

    def _move(self, delta):
        node = self._selected_node()
        if node is None:
            return
        def move(parent):
            for index, child in enumerate(parent.children):
                if child is node:
                    target = index + delta
                    if 0 <= target < len(parent.children):
                        parent.children[index], parent.children[target] = parent.children[target], parent.children[index]
                    return True
                if move(child):
                    return True
            return False
        move(self.result.value)
        self._structured_dirty = True
        self._rebuild_tree()

    def _tab_changed(self, index):
        if index == 1:
            self.raw_edit.setPlainText(self.result.to_asn1())

    def _initialize_raw(self):
        self.result.mark_structured_edit(type_edited=True)
        self._structured_dirty = True
        self.raw_edit.setPlainText(self.result.to_asn1())

    def _sync_metadata(self):
        name = self.name_edit.text().strip()
        expression = self.type_edit.currentText().strip()
        comment = self.comment_edit.text()
        metadata_changed = self.result.name != name or self.result.comment != comment
        self.result.name = name
        self.result.comment = comment
        if expression != (self.result.type_expression or self.result.type_name):
            self.result.mark_type_edit(expression, expression)
            self._structured_dirty = True
        elif metadata_changed:
            self.result.mark_metadata_edit()

    def edited_value(self):
        """Validated value for the embedded editor (no assignment header)."""
        result = self.assignment()
        return result.value if self.tabs.currentIndex() == 0 else result

    def assignment(self):
        """Return an edited deep copy, or raise ValueModelError."""
        self._sync_metadata()
        result = copy.deepcopy(self.result)
        name = result.name
        expression = result.type_expression or result.type_name
        if not self.embed and not _NAME.fullmatch(name):
            raise ValueModelError("Constant name must be an ASN.1 lowercase identifier")
        if not self.embed and (not expression or not _TYPE.fullmatch(expression)):
            raise ValueModelError("Enter a valid ASN.1 type expression")
        if self.tabs.currentIndex() == 1:
            raw = self.raw_edit.toPlainText().strip()
            if self.embed:
                # Embedded message editing stores a raw *value*, not an
                # assignment; only delimiter balance can be checked locally.
                errors = _delimiter_errors(raw)
            else:
                errors = balanced_raw_assignment(raw)
            if errors:
                raise ValueModelError("; ".join(errors))
            result.mark_raw_assignment(raw)
        else:
            errors = validate_value(result.value)
            if errors:
                raise ValueModelError("; ".join(dict.fromkeys(errors)))
            if self._structured_dirty:
                result.mark_structured_edit(type_edited=result.type_edited)
            else:
                result.mark_metadata_edit()
        return result

    def _accept(self):
        try:
            self.result = self.assignment()
        except (ValueModelError, ValueError) as exc:
            self.error_label.setText(str(exc))
            return
        self.accept()


class ConstantsEditor(QDialog):
    """Constants tab: list, create, edit, delete, then edit the value inline.

    The value editor reuses :class:`ConstantsDialog` in embedding mode, so the
    structured tree and the raw tab are the same code as the dialog. The tab
    owns the CRUD actions now that the sidebar has no constants list; the host
    does the model work (checkpoint, undo, imports) through the signals.
    """

    applied = Signal(object)            # ValueAssignment (edit of the current one)
    created = Signal(object)            # new ValueAssignment
    deleted = Signal(str)               # assignment id
    selected = Signal(str)              # assignment id ('' when none)
    status_message = Signal(str)

    def __init__(self, project, parent=None, actions=True):
        super().__init__(parent)
        self.project = project
        self.assignment_id = ""
        self._editor = None
        self._items = []
        self.setWindowFlags(Qt.WindowType.Widget)
        layout = QVBoxLayout(self)
        layout.setContentsMargins(8, 8, 8, 8)
        layout.setSpacing(6)

        toolbar = QHBoxLayout()
        self.add_button = QPushButton("Add…")
        self.add_button.setToolTip("Create an ASN.1 value assignment (constant)")
        self.edit_button = QPushButton("Edit…")
        self.edit_button.setToolTip("Edit name, type and value of the selected constant")
        self.delete_button = QPushButton("Delete")
        self.delete_button.setToolTip("Delete the selected constant")
        self.filter = QLineEdit()
        self.filter.setPlaceholderText("Filter constants")
        self.filter.setClearButtonEnabled(True)
        self.reset_button = QPushButton("Revert")
        self.apply_button = QPushButton("Apply value")
        self.apply_button.setToolTip("Apply the value edited below (Ctrl+Enter)")
        toolbar.addWidget(self.add_button)
        toolbar.addWidget(self.edit_button)
        toolbar.addWidget(self.delete_button)
        toolbar.addSpacing(10)
        toolbar.addWidget(self.filter, 1)
        toolbar.addWidget(self.reset_button)
        toolbar.addWidget(self.apply_button)
        layout.addLayout(toolbar)

        self.list = QListWidget()
        self.list.setToolTip("Constants of the active module; double-click to edit")
        self.list.setMaximumHeight(170)
        layout.addWidget(self.list)
        self.selected_label = QLabel("")
        self.selected_label.setObjectName("muted")
        layout.addWidget(self.selected_label)

        self.host = QWidget()
        self.host_layout = QVBoxLayout(self.host)
        self.host_layout.setContentsMargins(0, 0, 0, 0)
        layout.addWidget(self.host, 1)
        self.empty = QLabel("No constants yet — use Add… to create one.")
        self.empty.setObjectName("muted")
        layout.addWidget(self.empty)

        self.add_button.clicked.connect(self.create)
        self.edit_button.clicked.connect(self.edit_selected)
        self.delete_button.clicked.connect(self.delete_selected)
        self.filter.textChanged.connect(self._apply_filter)
        self.apply_button.clicked.connect(self.apply)
        self.reset_button.clicked.connect(lambda: self.load(self.assignment_id))
        self.list.currentItemChanged.connect(self._list_changed)
        self.list.itemDoubleClicked.connect(lambda _item: self.edit_selected())
        self.apply_button.setEnabled(False)
        self.reset_button.setEnabled(False)
        self.edit_button.setEnabled(False)
        self.delete_button.setEnabled(False)

    # ------------------------------------------------------------------ model
    def assignments(self):
        module = self.project.current_module if self.project is not None else None
        return list(module.value_assignments) if module is not None else []

    def set_project(self, project, assignment_id: str = "") -> None:
        """Refresh the list; keep the selection when it still exists."""
        self.project = project
        keep = assignment_id or self.assignment_id
        items = self.assignments()
        self._items = items
        self.list.blockSignals(True)
        self.list.clear()
        for assignment in items:
            item = QListWidgetItem(f"{assignment.name}  :  {assignment.type_expression or assignment.type_name}")
            item.setData(Qt.ItemDataRole.UserRole, assignment.id)
            item.setToolTip(assignment.to_asn1())
            self.list.addItem(item)
        row = next((i for i, a in enumerate(items) if a.id == keep), 0 if items else -1)
        if row >= 0:
            self.list.setCurrentRow(row)
        self.list.blockSignals(False)
        target = items[row].id if row >= 0 else ""
        self._apply_filter(self.filter.text())
        if target != self.assignment_id or self._editor is None:
            self.load(target)
        elif self.list.currentRow() >= 0:
            self._swap_editor(self._current_assignment())

    def load(self, assignment_id: str) -> None:
        self.assignment_id = assignment_id or ""
        self._swap_editor(self._current_assignment())

    def _current_assignment(self):
        return next((item for item in self.assignments() if item.id == self.assignment_id), None)

    def _swap_editor(self, assignment) -> None:
        if self._editor is not None:
            self._editor.setParent(None)
            self._editor.deleteLater()
            self._editor = None
        has = assignment is not None
        self.apply_button.setEnabled(has)
        self.reset_button.setEnabled(has)
        self.edit_button.setEnabled(has)
        self.delete_button.setEnabled(has)
        self.empty.setVisible(not self.assignments())
        if not has:
            self.selected_label.setText("")
            return
        self.selected_label.setText(
            f"Editing {assignment.name}: {assignment.type_expression or assignment.type_name}")
        editor = ConstantsDialog(self.project, self.project.current_module,
                                 copy.deepcopy(assignment), self.host, embed=True)
        # Embedded value editor: hide the dialog-only button row, keep the tree.
        for box in editor.findChildren(QDialogButtonBox):
            box.hide()
        self.host_layout.addWidget(editor)
        self._editor = editor

    def edited_assignment(self):
        if self._editor is None:
            raise ValueModelError("Select a constant first")
        return self._editor.assignment()

    # -------------------------------------------------------------- CRUD
    def create(self) -> None:
        """Open the full dialog (name, type picker, value) and emit ``created``."""
        module = self.project.current_module if self.project is not None else None
        if module is None:
            return
        dialog = ConstantsDialog(self.project, module, parent=self)
        if dialog.exec() != dialog.DialogCode.Accepted:
            return
        assignment = dialog.result
        if module.find_value(assignment.name) is not None:
            self.status_message.emit(f"A value named {assignment.name} already exists")
            return
        self.created.emit(assignment)

    def edit_selected(self) -> None:
        """Open the full dialog for the selected constant; Apply emits ``applied``."""
        assignment = self._current_assignment()
        module = self.project.current_module if self.project is not None else None
        if assignment is None or module is None:
            return
        dialog = ConstantsDialog(self.project, module, copy.deepcopy(assignment), self)
        if dialog.exec() != dialog.DialogCode.Accepted:
            return
        edited = dialog.result
        collision = module.find_value(edited.name)
        if collision is not None and collision.id != assignment.id:
            self.status_message.emit(f"A value named {edited.name} already exists")
            return
        edited.id = assignment.id
        self.applied.emit(edited)

    def delete_selected(self) -> None:
        assignment = self._current_assignment()
        if assignment is None:
            return
        self.deleted.emit(assignment.id)

    def apply(self) -> None:
        try:
            assignment = self.edited_assignment()
        except (ValueModelError, ValueError) as exc:
            self.status_message.emit(str(exc))
            return
        assignment.id = self.assignment_id
        self.applied.emit(assignment)

    # ---------------------------------------------------------------- pickers
    def _list_changed(self, current, _previous) -> None:
        if current is None:
            self.load("")
            return
        assignment_id = str(current.data(Qt.ItemDataRole.UserRole))
        if assignment_id != self.assignment_id:
            self.load(assignment_id)
        self.selected.emit(assignment_id)

    def _apply_filter(self, needle: str) -> None:
        needle = (needle or "").strip().lower()
        for row in range(self.list.count()):
            item = self.list.item(row)
            item.setHidden(bool(needle) and needle not in item.text().lower())


__all__ = ["ConstantsDialog", "ConstantsEditor"]
