# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Project navigation: modules, named types and their tools.

The building-block palette lives in its own thin column (``ui.palette``).
"""
from __future__ import annotations

from PySide6.QtCore import Qt, Signal
from PySide6.QtWidgets import (
    QComboBox, QFrame, QHBoxLayout, QLabel, QLineEdit, QListWidget, QListWidgetItem,
    QScrollArea, QSizePolicy, QToolButton, QVBoxLayout, QWidget,
)

try:
    from .icons import icon
except ImportError:  # pragma: no cover - direct script imports
    from icons import icon  # type: ignore


class ProjectSidebar(QWidget):
    type_selected = Signal(str)
    type_add = Signal()
    pdu_add = Signal()
    type_rename = Signal()
    type_duplicate = Signal()
    type_delete = Signal()
    module_edited = Signal(str)
    module_selected = Signal(str)
    module_add = Signal()
    module_delete = Signal()
    module_settings = Signal()

    def __init__(self, parent=None):
        super().__init__(parent)
        self.setObjectName("sidebar")
        self.setProperty("class", "sidebar")
        self.setMinimumWidth(270)
        self.setMaximumWidth(400)
        outer = QVBoxLayout(self)
        outer.setContentsMargins(12, 12, 12, 12)
        outer.setSpacing(8)

        brand = QHBoxLayout()
        logo = QLabel("◇")
        logo.setStyleSheet("color:#A78BFA;font-size:27px;font-weight:700;background:transparent;border:none")
        title = QLabel("ASN.1 / ACN\nPACKET STUDIO")
        title.setStyleSheet("font-size:12px;font-weight:700;letter-spacing:1.4px;background:transparent;border:none")
        brand.addWidget(logo)
        brand.addWidget(title)
        brand.addStretch(1)
        outer.addLayout(brand)

        module_card = QFrame()
        module_card.setObjectName("card")
        module_card.setProperty("class", "card")
        module_layout = QVBoxLayout(module_card)
        module_layout.setContentsMargins(10, 9, 10, 9)
        module_layout.addWidget(self._caption("ASN.1 / ACN MODULES"))
        self.module_combo = QComboBox()
        self.module_combo.setToolTip("Select the module whose types and generated files you are editing")
        self.module_combo.setSizePolicy(QSizePolicy.Policy.Expanding, QSizePolicy.Policy.Fixed)
        # Full card width: a module identifier such as "Telemetry" must never be
        # squeezed by the buttons, so those get their own compact row.
        module_layout.addWidget(self.module_combo)
        self.module_edit = QLineEdit()
        self.module_edit.setPlaceholderText("Module name")
        self.module_edit.setToolTip("Current ASN.1 module identifier; renaming updates qualified references and IMPORTS")
        self.module_edit.setMinimumWidth(180)
        module_layout.addWidget(self.module_edit)
        module_row = QHBoxLayout()
        module_row.setSpacing(4)
        self.add_module_button = self._tool("add", "Add ASN.1/ACN module pair", self.module_add)
        self.delete_module_button = self._tool("delete", "Delete current module", self.module_delete)
        self.module_settings_button = self._tool("settings", "Module filenames, IMPORTS and EXPORTS", self.module_settings)
        for button in (self.add_module_button, self.delete_module_button, self.module_settings_button):
            module_row.addWidget(button)
        module_row.addStretch(1)
        module_layout.addLayout(module_row)
        outer.addWidget(module_card)

        types_header = QHBoxLayout()
        types_header.addWidget(self._caption("NAMED TYPES"))
        types_header.addStretch(1)
        self.type_count = QLabel("0")
        self.type_count.setObjectName("badge")
        self.type_count.setProperty("class", "badge")
        types_header.addWidget(self.type_count)
        outer.addLayout(types_header)
        self.search = QLineEdit()
        self.search.setPlaceholderText("⌕  Search types…")
        self.search.setClearButtonEnabled(True)
        outer.addWidget(self.search)
        self.type_list = QListWidget()
        self.type_list.setMinimumHeight(150)
        self.type_list.setToolTip("Select a named type to edit its root packet")
        outer.addWidget(self.type_list, 2)
        self.search.textChanged.connect(self._filter_types)
        self.type_list.currentItemChanged.connect(self._selection_changed)

        type_tools = QHBoxLayout()
        type_tools.setSpacing(4)
        self.add_type_button = self._tool("add", "Add ordinary named type", self.type_add)
        self.add_pdu_button = self._tool("star", "New PDU type for ICD --root HTML/Excel export", self.pdu_add)
        self.rename_type_button = self._tool("file", "Rename selected type (F2)", self.type_rename)
        self.duplicate_type_button = self._tool("duplicate", "Duplicate selected type", self.type_duplicate)
        self.delete_type_button = self._tool("delete", "Delete selected type", self.type_delete)
        for button in (self.add_type_button, self.add_pdu_button, self.rename_type_button, self.duplicate_type_button, self.delete_type_button):
            type_tools.addWidget(button)
        type_tools.addStretch(1)
        outer.addLayout(type_tools)

        self.module_edit.textEdited.connect(self.module_edited)
        self.module_combo.currentIndexChanged.connect(self._module_changed)
        self._all_types = []
        self._modules = []

    @staticmethod
    def _caption(text):
        label = QLabel(text)
        label.setObjectName("muted")
        label.setProperty("class", "muted")
        label.setStyleSheet("font-size:10px;font-weight:700;letter-spacing:1.1px;background:transparent;border:none")
        return label

    def _tool(self, name, tooltip, signal):
        button = QToolButton()
        button.setIcon(icon(name, 17))
        button.setToolTip(tooltip)
        button.clicked.connect(signal.emit)
        return button

    def set_project(self, project, selected_type_id="", selected_constant_id=""):
        # Constants are managed in the Constants tab (no list in this sidebar);
        # the argument stays for API compatibility with existing callers.
        self.module_edit.setText(getattr(project, "module_name", ""))
        self._modules = list(getattr(project, "modules", []))
        active_id = getattr(project, "active_module_id", "")
        self.module_combo.blockSignals(True)
        self.module_combo.clear()
        active_index = 0
        for index, module in enumerate(self._modules):
            self.module_combo.addItem(module.name, module.id)
            if module.id == active_id:
                active_index = index
        self.module_combo.setCurrentIndex(active_index if self._modules else -1)
        self.module_combo.blockSignals(False)
        self.delete_module_button.setEnabled(len(self._modules) > 1)
        self._all_types = list(getattr(project, "types", []))
        self.type_list.blockSignals(True)
        self.type_list.clear()
        selected = None
        for definition in self._all_types:
            item = QListWidgetItem(f"{'◆ ' if getattr(definition, 'pdu', False) else ''}{definition.name}")
            item.setData(Qt.ItemDataRole.UserRole, definition.id)
            item.setToolTip(f"{definition.root.kind} · {len(list(definition.root.walk())) - 1} child field(s)" +
                            ("\nPDU root" if definition.pdu else ""))
            self.type_list.addItem(item)
            if definition.id == selected_type_id:
                selected = item
        if selected is None and self.type_list.count():
            selected = self.type_list.item(0)
        self.type_list.setCurrentItem(selected)
        self.type_list.blockSignals(False)
        self.type_count.setText(str(self.type_list.count()))
        self._filter_types(self.search.text())

    def selected_type_id(self):
        item = self.type_list.currentItem()
        return str(item.data(Qt.ItemDataRole.UserRole)) if item else ""

    def select_type(self, type_id):
        for index in range(self.type_list.count()):
            item = self.type_list.item(index)
            if item.data(Qt.ItemDataRole.UserRole) == type_id:
                self.type_list.setCurrentItem(item)
                return

    def _selection_changed(self, current, previous):
        if current:
            self.type_selected.emit(str(current.data(Qt.ItemDataRole.UserRole)))

    def _module_changed(self, index):
        if index >= 0 and not self.module_combo.signalsBlocked():
            self.module_selected.emit(str(self.module_combo.itemData(index)))

    def _filter_types(self, text):
        query = text.strip().lower()
        visible = 0
        for index in range(self.type_list.count()):
            item = self.type_list.item(index)
            show = not query or query in item.text().lower()
            item.setHidden(not show)
            visible += int(show)
        self.type_count.setText(f"{visible}/{self.type_list.count()}" if query else str(self.type_list.count()))


__all__ = ["ProjectSidebar", "PaletteButton", "PALETTE_MIME"]
