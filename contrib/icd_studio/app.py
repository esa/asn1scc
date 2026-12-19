# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Modern PySide6 workspace for visual ASN.1/ACN packet design."""
from __future__ import annotations

import copy
import os
from pathlib import Path
from typing import Any, Callable

from PySide6.QtCore import QTimer, Qt
from PySide6.QtGui import QAction, QCloseEvent, QIcon, QKeySequence, QShortcut
from PySide6.QtWidgets import (
    QApplication, QFileDialog, QInputDialog, QMainWindow, QMenu, QMessageBox,
    QSplitter, QStatusBar, QTabWidget, QToolBar, QToolButton, QWidget,
)

try:
    from .model import ModuleDefinition, Project, TypeDefinition, create_field, default_properties, demo_project
    from .exporter import estimate_layout, export_acn, export_asn1, export_all, export_module_acn, export_module_asn1, flatten_layout
    from .validation import ERROR, validate_project
    from .ui.canvas import GROUPS, PacketCanvas
    from .ui.compiler import run_validation
    from .icd_export import export_html as write_icd_html, export_excel as write_icd_excel
    from .source_import import import_sources as read_source_files
    from .ui.icons import icon
    from .ui.inspector import Inspector
    from .ui.module_dialog import ModuleSettingsDialog
    from .ui.constants_dialog import ConstantsDialog, ConstantsEditor
    from .ui.raw_source_dialog import RawSourceDialog
    from .ui.message_dialog import MessageDialog
    from .ui.packet_tree import PacketTreeView
    from .ui.preview import LayoutPanel, OutputDock, WelcomePage
    from .ui.source_view import SourceView
    from .ui.sidebar import ProjectSidebar
    from .ui.palette import BuildingBlocks
    from .ui.canvas import set_canvas_theme
    from .ui.theme import apply_theme
except ImportError:  # Direct ``python contrib/icd_studio/main.py`` execution.
    from model import ModuleDefinition, Project, TypeDefinition, create_field, default_properties, demo_project
    from exporter import estimate_layout, export_acn, export_asn1, export_all, export_module_acn, export_module_asn1, flatten_layout
    from validation import ERROR, validate_project
    from ui.canvas import GROUPS, PacketCanvas
    from ui.compiler import run_validation
    from icd_export import export_html as write_icd_html, export_excel as write_icd_excel
    from source_import import import_sources as read_source_files
    from ui.icons import icon
    from ui.inspector import Inspector
    from ui.module_dialog import ModuleSettingsDialog
    from ui.constants_dialog import ConstantsDialog, ConstantsEditor
    from ui.raw_source_dialog import RawSourceDialog
    from ui.message_dialog import MessageDialog
    from ui.packet_tree import PacketTreeView
    from ui.preview import LayoutPanel, OutputDock, WelcomePage
    from ui.source_view import SourceView
    from ui.sidebar import ProjectSidebar
    from ui.palette import BuildingBlocks
    from ui.canvas import set_canvas_theme
    from ui.theme import apply_theme


APP_NAME = "ASN.1 / ACN ICD Studio"


class MainWindow(QMainWindow):
    """Single-document editor with safe tree mutations and snapshot history."""

    def __init__(self, project: Project | None = None, parent: QWidget | None = None,
                 load_demo: bool = False):
        # ``load_demo`` keeps the "open the workspace straight away" behaviour
        # for embedders and tests; the application itself starts blank.
        if load_demo and project is None:
            project = demo_project()
        super().__init__(parent)
        # No project until the start screen's Open / New / Demo button is used.
        self.project = project
        self.current_type: TypeDefinition | None = self.project.types[-1] if self.project is not None and self.project.types else None
        self.selected_id = self.current_type.root.id if self.current_type else ""
        self.selected_constant_id = ""
        self.path: Path | None = None
        self.dirty = False
        self.dark = True
        self.acn_v2 = False
        self._refreshing = False
        self._history: list[str] = []
        self._future: list[str] = []
        self._extra_issues: list[dict[str, Any]] = []
        self._reference_navigation: list[tuple[str, str]] = []
        # Start screen: a minimal workspace with three choices.
        self._build_ui()
        self._build_actions()
        if self.project is None:
            self._show_welcome()
        self._history = []
        if QApplication.instance() is not None and not QApplication.instance().styleSheet():
            apply_theme(QApplication.instance(), self.dark)
        if self.project is not None:
            self.refresh()
        self.packet_tree.set_theme(self.dark)
        self.source_view.set_theme(self.dark)
        self._apply_canvas_theme()
        self.resize(1500, 950)

    # ------------------------------------------------------------------ UI
    @property
    def _in_workspace(self) -> bool:
        """False while the start screen is shown (no project loaded yet)."""
        return self.project is not None

    def _show_welcome(self) -> None:
        """Show only the start screen: no sidebar, palette, dock or status noise."""
        self.project = None
        self.current_type = None
        self.selected_id = ""
        self._clear_reference_navigation()
        # Reuse one page: setCentralWidget() takes ownership and DELETES the
        # previous central widget, so the splitter must be detached first.
        self._detach_central()
        welcome = getattr(self, "welcome", None)
        if welcome is None:
            welcome = WelcomePage()
            welcome.open_requested.connect(self.welcome_open)
            welcome.new_requested.connect(self.welcome_new)
            welcome.demo_requested.connect(self.welcome_demo)
            self.welcome = welcome
        self.setCentralWidget(welcome)
        self.sidebar.hide()
        self.blocks.hide()
        self.inspector.hide()
        self.output.hide()
        if hasattr(self, "toolbar"):
            self.toolbar.hide()
        self.status.clearMessage()
        self._update_title()

    def welcome_open(self) -> None:
        """One entry point for ICD files: project JSON or ASN.1/ACN models."""
        # One dialog for both kinds; the file extension picks the loader.
        filename, selected = QFileDialog.getOpenFileName(
            self, "Open ICD", "",
            "ICD project or ASN.1/ACN models (*.json *.asn *.asn1 *.acn);;"
            "Editor project (*.json);;ASN.1 / ACN models (*.asn *.asn1 *.acn);;All files (*)")
        if not filename:
            return
        path = Path(filename)
        if path.suffix.lower() == ".json":
            self._load_project_filename(path)
        else:
            self._load_source_filenames([path])

    def welcome_new(self) -> None:
        self._begin_session()
        self.new_project()

    def welcome_demo(self) -> None:
        self._begin_session()
        self.project = demo_project()
        self.current_type = self.project.find_type("TelemetryPacket") or (
            self.project.types[-1] if self.project.types else None)
        self.selected_id = self.current_type.root.id if self.current_type else ""
        self.path = None
        self._history, self._future, self._extra_issues = [], [], []
        self.dirty = False
        self.refresh()

    def _detach_central(self) -> None:
        """Release the central widget before replacing it.

        ``QMainWindow.setCentralWidget()`` deletes the previous central widget.
        The splitter and the start page are reused for the life of the window,
        so hand the outgoing one back with ``takeCentralWidget()`` (which does
        not delete it) and re-parent it so it stays alive outside the window.
        """
        existing = self.takeCentralWidget()
        if existing is not None and existing is not self.splitter and existing.parent() is None:
            existing.hide()
            existing.setParent(self)
            existing.hide()

    def _begin_session(self) -> None:
        """Leave the start screen and reveal the normal workspace."""
        self._detach_central()
        self.setCentralWidget(self.splitter)
        self.splitter.show()
        self.workspace.show()
        self.sidebar.show()
        self.blocks.show()
        self.inspector.show()
        self.output.show()
        if hasattr(self, "toolbar"):
            self.toolbar.show()
        # Replacing the central widget makes Qt hand the freed height to the
        # dock; restore the thin default once the session is laid out.
        QTimer.singleShot(0, self._restore_dock_height)
        self.splitter.setSizes([290, 168, 700, 342])

    def _restore_dock_height(self, height: int = 96) -> None:
        if self.project is not None and self.output.isVisible():
            self.resizeDocks([self.output], [height], Qt.Orientation.Vertical)

    def _build_ui(self) -> None:
        self.setWindowTitle(APP_NAME)
        self.splitter = QSplitter(Qt.Orientation.Horizontal)
        self.sidebar = ProjectSidebar()
        # Not ``self.palette``: that name would shadow QWidget.palette().
        self.blocks = BuildingBlocks()
        self.canvas = PacketCanvas()
        self.packet_tree = PacketTreeView()
        self.inspector = Inspector()
        # One tab per working surface instead of stacked panels: the compact
        # packet view, the packet tree, the ASN.1/ACN source editors (side by
        # side, independent scrollbars) and the constants list.
        self.source_view = SourceView()
        self.constants_view = ConstantsEditor(self.project)
        self.layout_view = LayoutPanel()
        self.workspace = QTabWidget()
        self.workspace.setObjectName("workspaceTabs")
        self.workspace.setDocumentMode(True)
        self.workspace.setMinimumSize(420, 240)
        self.workspace.addTab(self.canvas, "Packet")
        self.workspace.addTab(self.packet_tree, "Tree")
        self.workspace.addTab(self.source_view, "ASN.1 / ACN")
        self.workspace.addTab(self.constants_view, "Constants")
        self.workspace.addTab(self.layout_view, "Layout")
        (self.tab_packet, self.tab_tree, self.tab_source, self.tab_constants,
         self.tab_layout) = (self.workspace.widget(i) for i in range(5))
        self.centre = self.workspace
        self.splitter.addWidget(self.sidebar)
        self.splitter.addWidget(self.blocks)
        self.splitter.addWidget(self.centre)
        self.splitter.addWidget(self.inspector)
        self.splitter.setSizes([290, 168, 700, 342])
        self.splitter.setStretchFactor(0, 0)
        self.splitter.setStretchFactor(1, 0)
        self.splitter.setStretchFactor(2, 1)
        self.splitter.setStretchFactor(3, 0)
        self.setCentralWidget(self.splitter)
        self.output = OutputDock(self)
        self.addDockWidget(Qt.DockWidgetArea.BottomDockWidgetArea, self.output)
        self.output.setMinimumHeight(64)
        # Thin by default; the user can drag it taller when reading errors.
        self.resizeDocks([self.output], [96], Qt.Orientation.Vertical)
        self.status = QStatusBar()
        self.setStatusBar(self.status)
        self.status_message = self.status
        self.sidebar.type_selected.connect(self.select_type)
        self.sidebar.module_selected.connect(self.select_module)
        self.sidebar.module_add.connect(self.add_module)
        self.sidebar.module_delete.connect(self.delete_module)
        self.sidebar.module_settings.connect(self.edit_module_settings)
        self.sidebar.type_add.connect(self.add_type)
        self.sidebar.pdu_add.connect(self.add_pdu_type)
        self.sidebar.type_rename.connect(self.rename_type)
        self.sidebar.type_duplicate.connect(self.duplicate_type)
        self.sidebar.type_delete.connect(self.delete_type)
        self.source_view.apply_requested.connect(self.apply_source_edit)
        self.source_view.validate_requested.connect(self.validate_source_edit)
        self.source_view.refresh_requested.connect(self.reload_source_view)
        self.source_view.status_message.connect(lambda text: self.status.showMessage(text, 4000))
        self.source_view.module_combo.currentIndexChanged.connect(self._source_module_changed)
        self.constants_view.applied.connect(self.apply_constant_edit)
        self.constants_view.created.connect(self.create_constant_from_tab)
        self.constants_view.deleted.connect(self.delete_constant_from_tab)
        self.constants_view.selected.connect(self.select_constant)
        self.constants_view.status_message.connect(lambda text: self.status.showMessage(text, 5000))
        self.workspace.currentChanged.connect(self._workspace_tab_changed)
        self.blocks.palette_activated.connect(self.palette_add)
        self.sidebar.module_edited.connect(self.edit_module)
        self.canvas.field_selected.connect(self.select_field)
        self.canvas.reference_open_requested.connect(self.open_referenced_type)
        self.canvas.navigation_back_requested.connect(self.navigate_reference_back)
        self.packet_tree.field_selected.connect(self.select_field)
        self.packet_tree.reference_open.connect(self.open_referenced_type)
        self.canvas.action_requested.connect(self.canvas_action)
        self.inspector.edit_requested.connect(self.edit_field)
        self.inspector.type_edit_requested.connect(self.edit_type)
        self.output.field_selected.connect(self.select_field)
        self.output.save_requested.connect(self.export_one)
        self.layout_view.field_selected.connect(self.select_field)
        self.layout_view.status_message.connect(lambda text: self.status.showMessage(text, 3000))
        self.output.status_message.connect(lambda text: self.status.showMessage(text, 3000))

    def _build_actions(self) -> None:
        toolbar = QToolBar("Project and generated outputs", self)
        toolbar.setMovable(False)
        toolbar.setToolButtonStyle(Qt.ToolButtonStyle.ToolButtonTextBesideIcon)
        self.addToolBar(toolbar)
        self.toolbar = toolbar
        self.actions: dict[str, QAction] = {}

        def add(key: str, text: str, slot: Callable, icon_name: str = "", shortcut: str = "", tip: str = ""):
            action = QAction(icon(icon_name, 18) if icon_name else QIcon(), text, self)
            if shortcut:
                action.setShortcut(QKeySequence(shortcut))
            if tip:
                action.setToolTip(tip)
            action.triggered.connect(slot)
            toolbar.addAction(action)
            self.actions[key] = action
            return action

        add("new", "New Project", self.new_project, "new", "Ctrl+N",
            "Create a new editable multi-module project (not an ASN.1 export)")
        add("open", "Open Project…", self.open_project, "open", "Ctrl+O",
            "Open an editable ASN.1 Editor JSON project")
        add("save", "Save Project…", self.save_project, "save", "Ctrl+S",
            "Save editable modules, types, field order and settings as JSON; does not export ASN.1/ACN")
        toolbar.addSeparator()
        add("undo", "Undo", self.undo, "undo", "Ctrl+Z")
        add("redo", "Redo", self.redo, "redo", "Ctrl+Shift+Z")
        toolbar.addSeparator()
        add("asn1", "ASN.1…", lambda: self.export_one("ASN.1"), "export_asn1",
            tip="Export generated ASN.1 source for the current module (not the editable project)")
        add("acn", "ACN…", lambda: self.export_one("ACN"), "export_acn",
            tip="Export generated ACN source for the current module (not the editable project)")
        add("pair", "ASN.1 + ACN…", self.export_pair, "export_pair",
            tip="Export every module to its own .asn1 and .acn file in a chosen directory")
        add("html", "ICD HTML…", self.export_html, "export_html",
            tip="Generate authoritative compact HTML using contrib/icd-generator.py and asn1scc")
        add("excel", "ICD Excel…", self.export_excel, "export_excel",
            tip="Generate the ICD Generator Excel workbook, including its compact diagrams")
        add("validate", "Validate Modules", self.validate_compiler, "validate", "F5",
            "Validate all generated ASN.1/ACN module files together with local asn1scc")
        toolbar.addSeparator()
        add("theme", "Light theme", self.toggle_theme, "check")

        # Keep the toolbar usable on smaller screens. Generated outputs share
        # one explicit menu; Save Project remains a separate JSON action.
        export_keys = ("asn1", "acn", "pair", "html", "excel")
        for key in export_keys:
            toolbar.removeAction(self.actions[key])
        self.export_button = QToolButton()
        self.export_button.setText("Export…")
        self.export_button.setIcon(icon("export", 18))
        self.export_button.setToolTip(
            "Export generated ASN.1/ACN source or ICD documents. "
            "Use Save Project… for the editable JSON model."
        )
        self.export_button.setToolButtonStyle(Qt.ToolButtonStyle.ToolButtonTextBesideIcon)
        self.export_button.setPopupMode(QToolButton.ToolButtonPopupMode.InstantPopup)
        export_toolbar_menu = QMenu(self.export_button)
        for key in export_keys:
            export_toolbar_menu.addAction(self.actions[key])
        self.export_button.setMenu(export_toolbar_menu)
        toolbar.insertWidget(self.actions["validate"], self.export_button)
        for key in ("new", "open", "undo", "redo", "theme"):
            button = toolbar.widgetForAction(self.actions[key])
            if button is not None:
                button.setToolButtonStyle(Qt.ToolButtonStyle.ToolButtonIconOnly)

        # Window-wide shortcuts so Ctrl+wheel/+/− also work while the concern is
        # on another pane; the packet tree keeps its own widget-level ones.
        for keys in ("Ctrl++", "Ctrl+=", "Ctrl+-", "Ctrl+_"):
            shortcut = QShortcut(QKeySequence(keys), self)
            shortcut.activated.connect(
                lambda keys=keys: self._zoom_packet_tree(1 if keys in ("Ctrl++", "Ctrl+=") else -1)
            )
            self._tree_shortcuts = getattr(self, "_tree_shortcuts", []) + [shortcut]
        self.packet_tree.zoom_changed.connect(self._sync_tree_zoom_label)

        file_menu = self.menuBar().addMenu("&File")
        for key in ("new", "open", "save"):
            file_menu.addAction(self.actions[key])
        import_action = QAction("&Import ASN.1 / ACN Files…", self)
        import_action.setIcon(icon("import", 18))
        import_action.setShortcut(QKeySequence("Ctrl+I"))
        import_action.setToolTip(
            "Validate and import supported ASN.1/ACN source into an unsaved editable project. "
            "Select related files together for cross-module references."
        )
        import_action.triggered.connect(self.import_source_files)
        file_menu.addAction(import_action)
        self.actions["import"] = import_action
        save_as = QAction("Save Project &As…", self)
        save_as.setIcon(icon("save_as", 18))
        save_as.setToolTip("Save the editable JSON project under a new name")
        save_as.setShortcut(QKeySequence("Ctrl+Shift+S"))
        save_as.triggered.connect(lambda: self.save_project(True))
        file_menu.addAction(save_as)
        file_menu.addSeparator()
        export_menu = file_menu.addMenu("Export generated files")
        for key in ("asn1", "acn", "pair", "html", "excel"):
            export_menu.addAction(self.actions[key])
        file_menu.addSeparator()
        quit_action = QAction("E&xit", self)
        quit_action.setShortcut(QKeySequence("Ctrl+Q"))
        quit_action.triggered.connect(self.close)
        file_menu.addAction(quit_action)
        edit_menu = self.menuBar().addMenu("&Edit")
        edit_menu.addAction(self.actions["undo"])
        edit_menu.addAction(self.actions["redo"])
        delete_action = QAction("Delete field", self)
        delete_action.setShortcut(QKeySequence("Del"))
        delete_action.triggered.connect(lambda: self.canvas_action("delete", {"field_id": self.selected_id}))
        edit_menu.addAction(delete_action)
        duplicate_action = QAction("Duplicate field", self)
        duplicate_action.setShortcut(QKeySequence("Ctrl+D"))
        duplicate_action.triggered.connect(lambda: self.canvas_action("duplicate", {"field_id": self.selected_id}))
        edit_menu.addAction(duplicate_action)
        rename_action = QAction("Rename type", self)
        rename_action.setShortcut(QKeySequence("F2"))
        rename_action.triggered.connect(self.rename_type)
        edit_menu.addAction(rename_action)
        tools_menu = self.menuBar().addMenu("&Tools")
        tools_menu.addAction(self.actions["validate"])
        raw_action = QAction("Edit &Raw ASN.1 / ACN Module…", self)
        raw_action.setIcon(icon("file", 18))
        raw_action.setToolTip("Edit compiler-supported source and reimport through the ICD Generator XML/JSON pipeline")
        raw_action.triggered.connect(self.edit_raw_source)
        tools_menu.addAction(raw_action)
        self.actions["raw_source"] = raw_action
        message_action = QAction("&Message Editor…", self)
        message_action.setIcon(icon("check", 18))
        message_action.setToolTip("Edit a value and encode/decode it with asn1scc's Python backend (uPER, ACN, XER)")
        message_action.triggered.connect(self.open_message_editor)
        tools_menu.addAction(message_action)
        self.actions["message"] = message_action
        v2_action = QAction("Use --acn-v2 for validation and ICD export", self)
        v2_action.setCheckable(True)
        v2_action.setToolTip("Required for ACN fields passed as SEQUENCE OF element arguments; experimental in asn1scc")
        v2_action.toggled.connect(self.set_acn_v2)
        tools_menu.addAction(v2_action)
        self.actions["acn_v2"] = v2_action
        tools_menu.addAction(self.actions["theme"])
        self.actions["delete"] = delete_action
        self.actions["duplicate"] = duplicate_action

    # -------------------------------------------------------------- history
    def _snapshot(self) -> str:
        return self.project.to_json(indent=None)

    def _checkpoint(self) -> None:
        # _history contains past states only; the live project is the present.
        # append() is intentional even when the snapshot equals the last past
        # state: this call happens immediately before a new mutation.
        self._history.append(self._snapshot())
        if len(self._history) > 100:
            del self._history[0]
        self._future.clear()

    def _restore(self, snapshot: str) -> None:
        self._clear_reference_navigation()
        self._refreshing = True
        try:
            type_id = self.current_type.id if self.current_type else ""
            selected_id = self.selected_id
            self.project = Project.from_json(snapshot)
            # The snapshot's active module is authoritative (notably for
            # add/delete-module redo). Preserve a field selection only when it
            # belongs to that same active module.
            active = self.project.current_module
            candidate = next((t for t in self.project.all_types() if t.id == type_id), None)
            if candidate is not None and self.project.module_for_type(candidate) is active:
                self.current_type = candidate
            else:
                self.current_type = self.project.types[-1] if self.project.types else None
            selected = self.project.find_field(selected_id)
            if (self.current_type is not None and selected is not None
                    and self.project.module_for_field(selected) is active
                    and any(node.id == selected_id for node in self.current_type.root.walk())):
                self.selected_id = selected_id
            else:
                self.selected_id = self.current_type.root.id if self.current_type else ""
            self.dirty = True
        finally:
            self._refreshing = False
        self.refresh()

    def undo(self) -> None:
        if not self._history:
            return
        self._future.append(self._snapshot())
        self._restore(self._history.pop())

    def redo(self) -> None:
        if not self._future:
            return
        self._history.append(self._snapshot())
        self._restore(self._future.pop())

    def _clear_reference_navigation(self) -> None:
        self._reference_navigation.clear()
        if hasattr(self, "canvas"):
            self.canvas.set_reference_back_available(False)

    def _changed(self, message: str = "", preserve_navigation: bool = False,
                 syntax: str = "both", applied: bool = False) -> None:
        """Record an edit, refresh, and report *message*.

        ``applied`` marks an edit that came from the source tab itself: that text
        is already the current source, so it must not drop ``applied_source``.
        """
        if self.project.current_module is not None:
            self.project.current_module.mark_structured_edit(syntax)
            if not applied:
                # A visual edit supersedes the applied source text.
                self.project.applied_source.pop(self.project.current_module.name, None)
        if not preserve_navigation:
            self._clear_reference_navigation()
        self.dirty = True
        self.refresh()
        if message:
            self.status.showMessage(message, 3500)

    # ------------------------------------------------------------- selection
    def open_referenced_type(self, field_id: str) -> None:
        """Edit a referenced SEQUENCE/CHOICE named type in the compact canvas."""
        field = self.project.find_field(field_id)
        if field is None or field.kind != "REFERENCE" or self.current_type is None:
            return
        owner_module = self.project.module_for_type(self.current_type)
        resolved = self.project.resolve_reference(field.reference_name, owner_module)
        if resolved is None:
            self.status.showMessage(f"Referenced type not found: {field.reference_name}", 4000)
            return
        _, target = resolved
        if target.root.kind not in {"SEQUENCE", "CHOICE"}:
            self.status.showMessage("Double-click navigation is available for referenced SEQUENCE and CHOICE types", 4000)
            return
        # Keep a real navigation stack so nested references can be unwound.
        source_type_name = self.current_type.name
        self._reference_navigation.append((self.current_type.id, field.id))
        self.select_type(target.id, preserve_navigation=True)
        self.canvas.set_reference_back_available(
            True, f"Back to {field.name} in {source_type_name}"
        )
        self.status.showMessage(f"Editing referenced {target.root.kind} {target.name} · double-click references to go deeper", 4500)

    def navigate_reference_back(self) -> None:
        if not self._reference_navigation:
            return
        type_id, field_id = self._reference_navigation.pop()
        self.select_field(field_id, preserve_navigation=True)
        self.canvas.set_reference_back_available(
            bool(self._reference_navigation), "Back to previous referring field"
        )

    def select_type(self, type_id: str, preserve_navigation: bool = False) -> None:
        if not preserve_navigation:
            self._reference_navigation.clear()
            self.canvas.set_reference_back_available(False)
        if self._refreshing:
            return
        definition = next((t for t in self.project.all_types() if t.id == type_id), None)
        if definition is None:
            return
        owner = self.project.module_for_type(definition)
        if owner is not None:
            self.project.set_current_module(owner.id)
        self.current_type = definition
        self.selected_id = definition.root.id
        self.refresh()
        self.canvas.set_reference_back_available(
            bool(self._reference_navigation), "Back to previous referring field"
        )

    def select_field(self, field_id: str, preserve_navigation: bool = False) -> None:
        field = self.project.find_field(field_id) if field_id else None
        if field is None or self._refreshing:
            return
        owner = next((t for t in self.project.all_types() if any(f.id == field_id for f in t.root.walk())), None)
        if owner is None:
            return
        type_changed = owner is not self.current_type
        owner_module = self.project.module_for_type(owner)
        module_changed = owner_module is not self.project.current_module
        if not preserve_navigation and (type_changed or module_changed):
            self._clear_reference_navigation()
        if owner_module is not None:
            self.project.set_current_module(owner_module.id)
        self.current_type = owner
        self.selected_id = field_id
        if type_changed or module_changed:
            # Diagnostics can select a field belonging to another module/type.
            self.refresh()
            return
        # A canvas click arrives while Qt is still delivering the mouse event.
        # Rebuilding FieldBlocks here deletes their C++ objects mid-event and
        # makes both selection and the following menu unreliable.
        self.canvas.set_selected(field_id)
        self.packet_tree.selected_id = field_id
        self.packet_tree.repaint_selection()
        rows, _ = self._layout_rows(self.current_type)
        row = next((r for r in rows if r["field_id"] == field_id), None)
        self.inspector.set_field(field, self.project, self.current_type, row)

    # --------------------------------------------------------------- refresh
    def refresh(self) -> None:
        if not self._in_workspace:
            return
        if self._refreshing:
            # A refresh is already running and will finish with current state;
            # a canvas rebuild requested meanwhile runs once it completes.
            self._pending_canvas_rebuild = True
            return
        self._refreshing = True
        self._pending_canvas_rebuild = False
        try:
            selected_field = self.project.find_field(self.selected_id)
            selected_module = self.project.module_for_field(selected_field)
            if selected_module is not None:
                # Always derive module and type from the selected field. This
                # covers diagnostics and programmatic navigation in one place,
                # and prevents mixing widgets/model objects from two modules.
                self.project.set_current_module(selected_module.id)
                self.current_type = next(
                    (item for item in selected_module.types
                     if any(node.id == self.selected_id for node in item.root.walk())),
                    selected_module.types[-1] if selected_module.types else None,
                )
            elif self.current_type not in self.project.types:
                self.current_type = self.project.types[-1] if self.project.types else None
                self.selected_id = self.current_type.root.id if self.current_type else ""
            elif self.current_type and not any(
                node.id == self.selected_id for node in self.current_type.root.walk()
            ):
                self.selected_id = self.current_type.root.id
            self.sidebar.set_project(
                self.project, self.current_type.id if self.current_type else "",
                self.selected_constant_id,
            )
            rows, totals = self._layout_rows(self.current_type)
            self.canvas.set_document(self.project, self.current_type, self.selected_id, rows, totals)
            self.packet_tree.set_project(self.project, self.selected_id)
            self.canvas.set_selected(self.selected_id)
            field = self.project.find_field(self.selected_id) if self.current_type else None
            row = next((r for r in rows if r["field_id"] == self.selected_id), None)
            self.inspector.set_field(field, self.project, self.current_type, row)
            self.layout_view.set_layout(rows)
            issues = [self._issue_dict(issue) for issue in validate_project(self.project)]
            issues.extend(self._extra_issues)
            self.output.set_issues(issues)
            errors = sum(issue["severity"].upper() == "ERROR" for issue in issues)
            warnings = sum(issue["severity"].upper() == "WARNING" for issue in issues)
            self.status.showMessage(f"{errors} error(s) · {warnings} warning(s) · layout values are estimates")
            self._update_title()
            self.actions["undo"].setEnabled(bool(self._history))
            self.actions["redo"].setEnabled(bool(self._future))
            self._refresh_code()
        finally:
            self._refreshing = False
        if getattr(self, "_pending_canvas_rebuild", False):
            # A theme switch (or another edit) asked for a rebuild while this
            # refresh was running: rebuild once, with the current palette.
            self._pending_canvas_rebuild = False
            self.refresh()

    def _refresh_code(self) -> None:
        """Feed the ASN.1/ACN source tab (editors) and the constants tab."""
        module = self.project.current_module
        modules = self.project.modules
        if module is None:
            return
        self.source_view.blockSignals(True)
        self.source_view.set_modules(modules, module.id)
        self.source_view.blockSignals(False)
        # Text edits in a pane belong to the module they were made in; switching
        # modules or project refreshes the panes from the model. Untouched panes
        # keep their independent scroll positions.
        asn1_text, asn1_fallback = self._source_text("ASN.1", module)
        acn_text, acn_fallback = self._source_text("ACN", module)
        module_switched = module.id != getattr(self, "_source_module_id", "")
        self._source_module_id = module.id
        # Never overwrite unapplied pane edits on an ordinary refresh; a module
        # switch or an explicit reload replaces them from the model.
        if module_switched or not self.source_view.asn1_pane.is_dirty():
            if self.source_view.asn1_pane.text() != asn1_text:
                self.source_view.asn1_pane.load(asn1_text)
        if module_switched or not self.source_view.acn_pane.is_dirty():
            if self.source_view.acn_pane.text() != acn_text:
                self.source_view.acn_pane.load(acn_text)
        self.source_view.set_errors("ASN.1", {})
        self.source_view.set_errors("ACN", {})
        if asn1_fallback or acn_fallback:
            self.status.showMessage("Source tab shows the regenerated text (no imported snapshot)", 4000)
        try:
            self.constants_view.set_project(self.project, self.selected_constant_id)
        except Exception as exc:
            self.status.showMessage(f"Constants editor unavailable: {exc}", 5000)

    def _source_text(self, language: str, module) -> tuple[str, bool]:
        """Applied text > imported snapshot > regenerated export.

        ``project.applied_source`` records what the source tab last applied
        successfully; it stays authoritative until a visual edit or a new
        import replaces it, because regenerating from the model loses bytes the
        model does not represent (e.g. comments before the module).
        """
        """Edited/imported source when available, otherwise freshly generated.

        The snapshot is the exact text the module came from (or was last
        applied from), so comments outside the module and formatting survive a
        round trip through the compiler. Generated text is only used for
        modules created in the visual editor or edited there since import.
        Returns (text, is_generated_fallback).
        """
        applied = self.project.applied_source.get(module.name, {})
        if applied.get("module_id") == module.id and applied.get(language):
            return applied[language], False
        snapshot = module.source_snapshot_asn1 if language == "ASN.1" else module.source_snapshot_acn
        if snapshot and module.source_snapshot_unchanged:
            return snapshot, False
        try:
            text = export_module_asn1(self.project, module) if language == "ASN.1" \
                else export_module_acn(self.project, module)
            return text, True
        except Exception as exc:
            return f"-- {language} unavailable: {exc}\n", True

    def _workspace_tab_changed(self, index: int) -> None:
        """Start/stop language-server diagnostics for the visible source tab."""
        if self.workspace.widget(index) is not self.source_view:
            self.source_view.stop_lsp()
            return
        self.source_view.start_lsp(self._source_files())

    def _source_files(self) -> dict[str, Path]:
        """Temporary files for the language server, one per syntax."""
        import tempfile

        module = self.project.current_module
        if module is None:
            return {}
        directory = getattr(self, "_source_lsp_dir", None)
        if directory is None:
            directory = Path(tempfile.mkdtemp(prefix="asn1-editor-lsp-"))
            self._source_lsp_dir = directory
        asn1_name, acn_name = module.output_filenames()
        return {"ASN.1": directory / Path(asn1_name).name, "ACN": directory / Path(acn_name).name}

    def _source_module_changed(self, _index: int) -> None:
        module_id = self.source_view.module_id()
        if module_id and module_id != getattr(self, "_source_module_id", ""):
            self.select_module(module_id)

    def _apply_canvas_theme(self, dark: bool | None = None) -> None:
        """Point the packet canvas at the current theme and rebuild its blocks.

        Group headers and inline hints carry theme colours in per-widget style
        sheets (QSS cannot restyle them), so they are regenerated on a switch.
        ``dark`` lets a caller pass the palette actually applied to the app
        (e.g. tests applying a theme directly).
        """
        if dark is not None:
            self.dark = bool(dark)
        set_canvas_theme(self.dark)
        if not self._in_workspace:
            return
        if self._refreshing:
            # Picking up the new palette after the refresh in progress returns.
            self._pending_canvas_rebuild = True
            return
        try:
            self.refresh()
        except Exception:
            pass

    def reload_source_view(self) -> None:
        """Discard unapplied pane edits and regenerate the shown module."""
        if self.project.current_module is None:
            return
        for pane in (self.source_view.asn1_pane, self.source_view.acn_pane):
            pane.set_dirty(False)  # adopt current text as the baseline, then reload below
        self.source_view.asn1_pane._last_text = ""
        self.source_view.acn_pane._last_text = ""
        self._refresh_code()
        self.status.showMessage("Source view reloaded from the model", 3000)

    def validate_source_edit(self) -> None:
        """asn1scc-check the edited source shown in the panes, without applying."""
        if not self.project.current_module:
            return
        asn1_text = self.source_view.asn1_pane.text()
        acn_text = self.source_view.acn_pane.text()
        try:
            issues = _validate_source_text(self.project, asn1_text, acn_text)
        except Exception as exc:
            QMessageBox.critical(self, "Validation failed", str(exc))
            return
        self._report_source_issues(issues, applied=False)

    def apply_source_edit(self, language: str = "ASN.1") -> None:
        """Re-import edited source through the compiler, then adopt it.

        Only compiler-accepted text is applied; everything else is reported in
        the gutter and the panes keep the user's text.
        """
        module = self.project.current_module
        if module is None:
            return
        dirty = self.source_view.dirty_languages()
        if not dirty:
            self.status.showMessage("No source edits to apply", 3000)
            return
        try:
            result = _apply_source_text(self, self.source_view.asn1_pane.text(),
                                        self.source_view.acn_pane.text())
        except Exception as exc:
            QMessageBox.critical(self, "Apply failed", str(exc))
            return
        issues = result.get("issues", [])
        if not result.get("ok"):
            self._report_source_issues(issues, applied=False)
            QMessageBox.warning(
                self, "Source not applied",
                "The compiler rejected the edited source; nothing was changed.\n\n"
                + (issues[0].get("message", "") if issues else result.get("error", "")),
            )
            return
        # Keep the applied text byte-for-byte: the importer slices out the module
        # body, so leading comments/formatting would otherwise be regenerated.
        target = result["project"].current_module
        if target is not None:
            target.set_source_snapshot(self.source_view.asn1_pane.text(),
                                       self.source_view.acn_pane.text())
            # Freshly applied text is the current source: keep showing it, not
            # a regenerated rendering, until the next visual edit.
            target.source_snapshot_unchanged = True
            result["project"].applied_source[target.name] = {
                "module_id": target.id,
                "ASN.1": self.source_view.asn1_pane.text(),
                "ACN": self.source_view.acn_pane.text(),
            }
        self._apply_imported_project(result["project"])
        self._report_source_issues(issues, applied=True, warnings=result.get("warnings", []))

    def _apply_imported_project(self, project: Project) -> None:
        self._checkpoint()
        current_module = self.project.current_module
        current_name = current_module.name if current_module else ""
        self.project = project
        target = next((m for m in project.modules if m.name == current_name), project.modules[-1])
        project.set_current_module(target.id)
        self.current_type = target.types[-1] if target.types else None
        self.selected_id = self.current_type.root.id if self.current_type else ""
        self._clear_reference_navigation()
        self._changed("Source edits applied through the compiler", applied=True)

    def _report_source_issues(self, issues, applied: bool, warnings=None) -> None:
        by_language: dict[str, dict[int, str]] = {"ASN.1": {}, "ACN": {}}
        for issue in issues or []:
            line = issue.get("line")
            if not line:
                continue
            text = str(issue.get("message", ""))
            for key in by_language:
                by_language[key][int(line) - 1] = text
        self.source_view.set_errors("ASN.1", by_language["ASN.1"])
        self.source_view.set_errors("ACN", by_language["ACN"])
        count = sum(len(v) for v in by_language.values())
        if applied:
            self.status.showMessage(
                f"Source applied · {len(warnings or [])} warning(s)", 5000)
            for pane in (self.source_view.asn1_pane, self.source_view.acn_pane):
                pane.set_dirty(False)
        else:
            self.status.showMessage(f"{count} source issue(s) — see the gutter and Diagnostics", 6000)

    def apply_constant_edit(self, assignment) -> None:
        """Replace one constant in the active module with the constants-tab result."""
        module = self.project.current_module
        if module is None or assignment is None:
            return
        existing = self._constant_by_id(assignment.id)
        if existing is None:
            return
        if module.find_value(assignment.name) not in (None, existing):
            QMessageBox.warning(self, "Duplicate constant", f"A value named {assignment.name} already exists")
            return
        # Same replacement path as edit_constant: keep the id, keep the source
        # span, update cross-module references when the name changed.
        old_name = existing.name
        self._checkpoint()
        assignment.id = existing.id
        index = module.value_assignments.index(existing)
        module.value_assignments[index] = assignment
        self.selected_constant_id = assignment.id
        if old_name != assignment.name:
            self._rename_value_references(module, old_name, assignment.name)
        self.project.sync_imports(module)
        self._changed(f"Constant {assignment.name} updated", syntax="asn1")

    @staticmethod
    def _issue_dict(issue: Any) -> dict[str, Any]:
        severity = getattr(issue.severity, "value", str(issue.severity))
        path = str(issue.path)
        return {
            "severity": severity,
            "message": f"{issue.message}  [{path}]",
            "field_id": issue.field_id or "",
            "type_name": path.split(".", 1)[0],
            "line": "",
        }

    def _layout_rows(self, definition: TypeDefinition | None) -> tuple[list[dict[str, Any]], dict[str, Any]]:
        if definition is None:
            return [], {"min_bits": 0, "max_bits": 0}
        try:
            info = estimate_layout(definition, self.project)
            rows = []
            for node in flatten_layout(info):
                field = self.project.find_field(node.field_id)
                constraint = ""
                if field is not None and hasattr(field, "get_min"):
                    low, high = field.get_min(), field.get_max()
                    constraint = f"{low}..{high}" if low != high else str(low)
                row = node.to_dict()
                row.pop("children", None)
                row.update(offset=node.min_offset, constraint=constraint, type_id=definition.id)
                rows.append(row)
            return rows, {"min_bits": info.min_bits, "max_bits": info.max_bits}
        except Exception as exc:
            self._extra_issues = [{"severity": "WARNING", "message": f"Layout estimate unavailable: {exc}", "field_id": "", "type_name": definition.name, "line": ""}]
            return [], {"min_bits": "?", "max_bits": "?"}

    def _all_layout_rows(self) -> list[dict[str, Any]]:
        rows: list[dict[str, Any]] = []
        for definition in self.project.all_types():
            current_rows, _ = self._layout_rows(definition)
            rows.extend(current_rows)
        return rows

    def _update_title(self) -> None:
        name = self.path.name if self.path else "Untitled"
        self.setWindowTitle(f"{'*' if self.dirty else ''}{name} — {APP_NAME}")

    # ---------------------------------------------------------------- edits
    def select_module(self, module_id: str) -> None:
        self._clear_reference_navigation()
        if self._refreshing or not self.project.set_current_module(module_id):
            return
        self.current_type = self.project.types[-1] if self.project.types else None
        self.selected_id = self.current_type.root.id if self.current_type else ""
        self.refresh()

    def _unique_module_name(self, base: str) -> str:
        used = {module.name for module in self.project.modules}
        candidate, index = base, 2
        while candidate in used:
            candidate = f"{base}{index}"
            index += 1
        return candidate

    def add_module(self) -> None:
        name, ok = QInputDialog.getText(self, "New ASN.1/ACN module", "Module name (uppercase ASN.1 identifier):", text="NewModule")
        if not ok or not name.strip():
            return
        name = self._unique_module_name(name.strip())
        self._checkpoint()
        module = ModuleDefinition(name=name)
        root = create_field("SEQUENCE", "Packet", children=[
            create_field("INTEGER", "value", properties={
                "min": "0", "max": "255", "encoding": "pos-int", "size": "8",
            }),
        ])
        module.types.append(TypeDefinition(name="Packet", root=root, pdu=True))
        self.project.modules.append(module)
        self.project.set_current_module(module.id)
        self.current_type, self.selected_id = module.types[0], root.id
        self._changed(f"Module {name} added with its own ASN.1/ACN files")

    def delete_module(self) -> None:
        module = self.project.current_module
        if module is None or len(self.project.modules) <= 1:
            return
        if QMessageBox.question(self, "Delete module", f"Delete {module.name} and its types? References to them will become invalid.") != QMessageBox.StandardButton.Yes:
            return
        self._checkpoint()
        self.project.modules.remove(module)
        self.project.set_current_module(self.project.modules[0].id)
        self.current_type = self.project.types[-1] if self.project.types else None
        self.selected_id = self.current_type.root.id if self.current_type else ""
        self._changed("Module deleted")

    def edit_module_settings(self) -> None:
        module = self.project.current_module
        if module is None:
            return
        edited = copy.deepcopy(module)
        dialog = ModuleSettingsDialog(edited, self.project, self)
        if dialog.exec() != dialog.DialogCode.Accepted:
            return
        self._checkpoint()
        index = self.project.modules.index(module)
        edited.mark_structured_edit("both")
        self.project.modules[index] = edited
        self.project.set_current_module(edited.id)
        self.project.sync_imports(edited)
        self._changed(f"Module {module.name} output settings updated")

    def edit_module(self, name: str) -> None:
        if self._refreshing or name == self.project.module_name:
            return
        if self.project.find_module(name) is not None:
            self.status.showMessage("Module name already exists", 3500)
            return
        old_name = self.project.module_name
        self._checkpoint()
        self._rename_module_references(old_name, name)
        self.project.module_name = name
        self._changed()

    def _rename_module_references(self, old: str, new: str) -> None:
        for module in self.project.modules:
            for rule in module.imports:
                if rule.get("module") == old:
                    rule["module"] = new
            for type_def in module.types:
                for node in type_def.root.walk():
                    if node.kind == "REFERENCE" and node.reference_name.startswith(old + "."):
                        node.reference_name = new + node.reference_name[len(old):]
                for param in type_def.parameters:
                    if param.get("type_name", "").startswith(old + "."):
                        param["type_name"] = new + param["type_name"][len(old):]

    def edit_field(self, field_id: str, changes: dict[str, Any]) -> None:
        if self._refreshing:
            return
        field = self.project.find_field(field_id)
        if field is None:
            return
        self._checkpoint()
        kind_change = changes.get("kind")
        if kind_change and kind_change != field.kind:
            old_name, old_comment, old_unit = field.name, field.comment, field.unit
            old_children = field.children
            field.kind = kind_change
            field.properties = default_properties(kind_change)
            field.acn_only = kind_change in {"ACN_INTEGER", "ACN_BOOLEAN", "ACN_STRING", "ACN_NULL"}
            field.declared_type = ""
            field.name, field.comment, field.unit = old_name, old_comment, old_unit
            field.children = old_children if kind_change in GROUPS else []
            field.element_arguments = []
            if kind_change != "REFERENCE":
                field.arguments = []
            if kind_change == "ENUMERATED" and not field.get_enum_values():
                field.set_enum_values([{"name": "value0", "value": 0}, {"name": "value1", "value": 1}])
            if kind_change == "SEQUENCE_OF" and len(field.children) != 1:
                field.children = [create_field("INTEGER", "element")]
            if kind_change.startswith("ACN_"):
                field.acn_only = True
                field.declared_type = {"ACN_INTEGER": "INTEGER", "ACN_BOOLEAN": "BOOLEAN", "ACN_STRING": "IA5String", "ACN_NULL": "NULL"}[kind_change]
        for key, value in changes.items():
            if key == "kind":
                continue
            if key == "properties":
                field.properties.update(copy.deepcopy(value))
                structured_keys = set(value) - {"raw_acn_properties", "raw_acn_block", "raw_acn_override"}
                if structured_keys:
                    field.properties["raw_acn_override"] = False
            elif key == "acn_only" and not value and field.kind.startswith("ACN_"):
                self.status.showMessage("ACN_* blocks are always ACN-only; change Kind to include them in ASN.1", 5000)
            elif hasattr(field, key):
                setattr(field, key, copy.deepcopy(value))
        owner_module = self.project.module_for_field(field)
        if owner_module is not None:
            self.project.sync_imports(owner_module)
        preserve_navigation = bool(self._reference_navigation)
        syntax = "acn" if set(changes).issubset({
            "properties", "arguments", "element_arguments", "declared_type",
            "reference_name", "acn_only", "optional",
        }) else "both"
        if owner_module is not None:
            owner_module.mark_structured_edit(syntax)
        if self.current_type is not None:
            self.current_type.mark_structured_edit(syntax)
        if self.current_type and field is self.current_type.root and "name" in changes:
            old_type_name = self.current_type.name
            self.current_type.name = field.name
            self._rename_references(old_type_name, field.name, self.project.module_for_type(self.current_type))
        self._changed(preserve_navigation=preserve_navigation, syntax=syntax)

    def edit_type(self, type_id: str, changes: dict[str, Any]) -> None:
        definition = next((t for t in self.project.all_types() if t.id == type_id), None)
        if definition is None or self._refreshing:
            return
        self._checkpoint()
        for key, value in changes.items():
            if hasattr(definition, key):
                setattr(definition, key, copy.deepcopy(value))
        syntax = "acn" if set(changes).issubset({"parameters"}) else "both"
        definition.mark_structured_edit(syntax)
        owner_module = self.project.module_for_type(definition)
        if owner_module is not None:
            owner_module.mark_structured_edit(syntax)
            self.project.sync_imports(owner_module)
        self._changed(preserve_navigation=bool(self._reference_navigation))

    def _unique_field_name(self, parent, base: str) -> str:
        used = {child.name for child in parent.children}
        candidate = base
        index = 2
        while candidate in used:
            candidate = f"{base}{index}"
            index += 1
        return candidate

    def _new_field(self, kind: str, parent) -> Any:
        base = {
            "INTEGER": "value", "REAL": "measurement", "BOOLEAN": "flag", "ENUMERATED": "mode",
            "IA5String": "text", "NumericString": "digits", "OCTET_STRING": "data", "BIT_STRING": "bits",
            "NULL": "empty", "SEQUENCE": "group", "SEQUENCE_OF": "items", "CHOICE": "alternatives",
            "REFERENCE": "reference", "ACN_INTEGER": "wireValue", "ACN_BOOLEAN": "wireFlag",
            "ACN_STRING": "wireText", "ACN_NULL": "pattern",
        }.get(kind, "field")
        field = create_field(kind, self._unique_field_name(parent, base))
        if kind == "ENUMERATED":
            field.set_enum_values([{"name": "value0", "value": 0}, {"name": "value1", "value": 1}])
        elif kind == "SEQUENCE_OF":
            field.children = [create_field("INTEGER", "element")]
        elif kind == "REFERENCE":
            target = next((t for t in self.project.types if t is not self.current_type), self.current_type)
            field.reference_name = target.name if target else ""
        elif kind == "ACN_NULL":
            field.set("pattern", "'00'H")
        return field

    def palette_add(self, kind: str) -> None:
        target = self.project.find_field(self.selected_id) if self.current_type else None
        if target is None and self.current_type:
            target = self.current_type.root
        if target is not None and target.kind not in GROUPS:
            parent = self._parent(target)
            target = parent[0] if parent else self.current_type.root
        self._insert_new(kind, target)

    def _insertion_point(self, target, mode: str):
        """Return (parent, siblings, index) for a positional drop."""
        if mode == "inside":
            if target.kind not in GROUPS:
                return None
            return target, target.children, len(target.children)
        if mode not in ("before", "after"):
            return None
        location = self._parent(target)
        if location is None:  # The named type's root cannot be reordered.
            return None
        parent, siblings, index = location
        return parent, siblings, index + (1 if mode == "after" else 0)

    def _insert_new(self, kind: str, target, mode: str = "inside") -> None:
        destination = self._insertion_point(target, mode) if target is not None else None
        if destination is None:
            self.status.showMessage("Drop inside a container or before/after a non-root field", 4000)
            return
        parent, siblings, index = destination
        if parent.kind == "SEQUENCE_OF" and siblings:
            self.status.showMessage("SEQUENCE OF already has an element; select it to change its type", 4000)
            return
        self._checkpoint()
        field = self._new_field(kind, parent)
        siblings.insert(index, field)
        self.selected_id = field.id
        self._changed(f"Added {kind} {mode} {target.name}")

    def _parent(self, field) -> tuple[Any, list[Any], int] | None:
        if self.current_type is None:
            return None
        def visit(node, parent=None):
            for index, child in enumerate(node.children):
                if child is field or child.id == field.id:
                    return node, node.children, index
                found = visit(child, node)
                if found:
                    return found
            return None
        if field is self.current_type.root or field.id == self.current_type.root.id:
            return None
        return visit(self.current_type.root)

    def canvas_action(self, action: str, payload: dict[str, Any]) -> None:
        if self._refreshing or self.current_type is None:
            return
        if action == "add":
            self._insert_new("INTEGER", self.project.find_field(payload.get("field_id", self.selected_id)))
            return
        if action == "drop_new":
            self._insert_new(
                payload.get("kind", "INTEGER"),
                self.project.find_field(payload.get("target_id", "")),
                payload.get("mode", "inside"),
            )
            return
        if action == "drop_field":
            self._drop_field(
                payload.get("source_id", ""), payload.get("target_id", ""),
                payload.get("mode", "inside"),
            )
            return
        field = self.project.find_field(payload.get("field_id", self.selected_id))
        if field is None:
            return
        location = self._parent(field)
        if action == "delete":
            if location is None:
                return
            self._checkpoint()
            parent, siblings, index = location
            siblings.pop(index)
            self.selected_id = parent.id
            self._changed("Field deleted")
            return
        if action == "duplicate":
            if location is None:
                return
            self._checkpoint()
            parent, siblings, index = location
            clone = field.clone(new_ids=True)
            clone.name = self._unique_field_name(parent, field.name + "Copy")
            siblings.insert(index + 1, clone)
            self.selected_id = clone.id
            self._changed("Field duplicated")
            return
        if location is None:
            return
        parent, siblings, index = location
        if action in ("up", "down"):
            new_index = index + (-1 if action == "up" else 1)
            if not 0 <= new_index < len(siblings):
                return
            self._checkpoint()
            siblings[index], siblings[new_index] = siblings[new_index], siblings[index]
            self._changed()
        elif action in ("indent", "outdent"):
            self._indent_outdent(field, action)

    def _drop_field(self, source_id: str, target_id: str, mode: str = "inside") -> None:
        source = self.project.find_field(source_id)
        target = self.project.find_field(target_id)
        if source is None or target is None or source is target:
            return
        if source.kind in GROUPS and any(node.id == target.id for node in source.walk()):
            self.status.showMessage("A container cannot be dropped into itself or its descendant", 4000)
            return
        source_location = self._parent(source)
        destination = self._insertion_point(target, mode)
        if source_location is None or destination is None:
            self.status.showMessage("The root field cannot be moved or used as a sibling insertion point", 4000)
            return
        source_parent, source_siblings, source_index = source_location
        parent, siblings, index = destination
        same_list = siblings is source_siblings
        if parent.kind == "SEQUENCE_OF":
            remaining = len(siblings) - (1 if same_list else 0)
            if remaining:
                self.status.showMessage("SEQUENCE OF accepts exactly one element", 4000)
                return
        if same_list:
            if mode == "inside" and source_parent is target and source_index == len(siblings) - 1:
                return  # Already the last child; avoid a needless rebuild.
            if source_index < index:
                index -= 1
            if index == source_index:
                return  # The requested position is the field's current position.
        self._checkpoint()
        source_siblings.pop(source_index)
        siblings.insert(index, source)
        self.selected_id = source.id
        self._changed(f"Field moved {mode} {target.name}")

    def _indent_outdent(self, field, action: str) -> None:
        location = self._parent(field)
        if location is None:
            return
        parent, siblings, index = location
        if action == "indent":
            if index == 0 or siblings[index - 1].kind not in GROUPS:
                self.status.showMessage("Indent requires a preceding container sibling", 3500)
                return
            target = siblings[index - 1]
            if target.kind == "SEQUENCE_OF" and target.children:
                return
            self._checkpoint()
            siblings.pop(index)
            target.children.append(field)
        else:
            outer = self._parent(parent)
            if outer is None:
                self.status.showMessage("Already at the outermost level", 3500)
                return
            grandparent, outer_siblings, outer_index = outer
            self._checkpoint()
            siblings.remove(field)
            outer_siblings.insert(outer_index + 1, field)
        self._changed()

    # ----------------------------------------------------------- named types
    def _unique_type_name(self, base: str) -> str:
        used = {t.name for t in self.project.types}
        candidate, index = base, 2
        while candidate in used:
            candidate = f"{base}{index}"
            index += 1
        return candidate

    def _add_typed_definition(self, pdu: bool) -> None:
        title = "New PDU type" if pdu else "New named type"
        name, ok = QInputDialog.getText(
            self, title, "Type name (uppercase ASN.1 identifier):",
            text="NewPdu" if pdu else "NewType",
        )
        if not ok or not name.strip():
            return
        name = self._unique_type_name(name.strip())
        self._checkpoint()
        root = create_field("SEQUENCE", name, children=[
            create_field("INTEGER", "value", properties={
                "min": "0", "max": "255", "encoding": "pos-int", "size": "8",
            }),
        ])
        definition = TypeDefinition(name=name, root=root, pdu=pdu)
        self.project.types.append(definition)
        self.current_type, self.selected_id = definition, root.id
        self._changed("PDU type added for ICD --root export" if pdu else "Named type added")

    def add_type(self) -> None:
        self._add_typed_definition(pdu=False)

    def add_pdu_type(self) -> None:
        self._add_typed_definition(pdu=True)

    def rename_type(self) -> None:
        if self.current_type is None:
            return
        old = self.current_type.name
        name, ok = QInputDialog.getText(self, "Rename type", "New type name:", text=old)
        if not ok or not name.strip() or name.strip() == old:
            return
        name = name.strip()
        if any(t is not self.current_type and t.name == name for t in self.project.types):
            self.status.showMessage("Type name already exists", 3500)
            return
        self._checkpoint()
        self.current_type.name = name
        self.current_type.root.name = name
        self._rename_references(old, name, self.project.module_for_type(self.current_type))
        self._changed("Type renamed")

    def _rename_references(self, old: str, new: str, owner=None) -> None:
        owner = owner or self.project.current_module
        old_qualified = f"{owner.name}.{old}" if owner else old
        new_qualified = f"{owner.name}.{new}" if owner else new
        for module in self.project.modules:
            for rule in module.imports:
                if rule.get("module") == (owner.name if owner else ""):
                    rule["types"] = [new if name == old else name for name in rule.get("types", [])]
            if owner is not None:
                module.exports = [new if name == old else name for name in module.exports] if module is owner else module.exports
            for type_def in module.types:
                for node in type_def.root.walk():
                    if node.kind != "REFERENCE":
                        continue
                    if module is owner and node.reference_name == old:
                        node.reference_name = new
                    elif node.reference_name == old_qualified:
                        node.reference_name = new_qualified
                for param in type_def.parameters:
                    if module is owner and param.get("type_name") == old:
                        param["type_name"] = new
                    elif param.get("type_name") == old_qualified:
                        param["type_name"] = new_qualified

    def duplicate_type(self) -> None:
        if self.current_type is None:
            return
        self._checkpoint()
        clone = self.current_type.clone(new_ids=True)
        clone.name = self._unique_type_name(self.current_type.name + "Copy")
        clone.root.name = clone.name
        clone.pdu = False
        self.project.types.append(clone)
        self.current_type, self.selected_id = clone, clone.root.id
        self._changed("Type duplicated")

    def delete_type(self) -> None:
        if self.current_type is None or len(self.project.types) <= 1:
            return
        if QMessageBox.question(self, "Delete type", f"Delete {self.current_type.name}? References to it will become invalid.") != QMessageBox.StandardButton.Yes:
            return
        self._checkpoint()
        self.project.types.remove(self.current_type)
        self.current_type = self.project.types[-1]
        self.selected_id = self.current_type.root.id
        self._changed("Type deleted")

    def _zoom_packet_tree(self, direction: int) -> None:
        self.packet_tree.set_zoom(self.packet_tree.zoom + direction * 10)

    def _sync_tree_zoom_label(self, value: int) -> None:
        self.status.showMessage(f"Packet tree zoom {value}%", 2000)

    def open_message_editor(self) -> None:
        """Open the message editor for the selected type (or its referenced type)."""
        definition = self.current_type
        field = self.project.find_field(self.selected_id) if self.selected_id else None
        if field is not None and field.kind == "REFERENCE":
            owner = self.project.module_for_field(field)
            resolved = self.project.resolve_reference(field.reference_name, owner)
            if resolved is not None and resolved[1].root.kind in {"SEQUENCE", "CHOICE"}:
                definition = resolved[1]
        if definition is None:
            QMessageBox.information(self, "Message editor", "Select a SEQUENCE or CHOICE type first")
            return
        module = self.project.module_for_type(definition)
        default = "uper"
        try:
            from .values import default_value
        except ImportError:
            from values import default_value
        value = self._skeleton_value(definition.root)
        dialog = MessageDialog(self.project, module, definition, value, default, self)
        dialog.exec()

    def _skeleton_value(self, field):
        """Default value tree for a type, including required references."""
        try:
            from .values import default_value
        except ImportError:
            from values import default_value
        try:
            from .ui.constants_dialog import ConstantsDialog
        except ImportError:
            from ui.constants_dialog import ConstantsDialog
        helper = ConstantsDialog(self.project, self.project.current_module, embed=True)
        try:
            return helper._value_for_field(field)
        finally:
            helper.deleteLater()

    # ---------------------------------------------------------- raw source
    def edit_raw_source(self) -> None:
        module = self.project.current_module
        if module is None:
            return
        dialog = RawSourceDialog(self.project, module, self)
        if dialog.exec() != dialog.DialogCode.Accepted or dialog.result_project is None:
            return
        imported = dialog.result_project.find_module(module.name)
        if imported is None:
            QMessageBox.warning(self, "Raw module rejected", "The module name must remain unchanged")
            return
        self._checkpoint()
        imported.id = module.id
        imported.asn1_filename = module.asn1_filename
        imported.acn_filename = module.acn_filename
        pdu_names = {item.name for item in module.types if item.pdu}
        for definition in imported.types:
            definition.pdu = definition.name in pdu_names
        index = self.project.modules.index(module)
        self.project.modules[index] = imported
        self.project.set_current_module(imported.id)
        self.current_type = next((item for item in imported.types if item.name == self.current_type.name), imported.types[-1] if imported.types else None) if self.current_type else (imported.types[-1] if imported.types else None)
        self.selected_id = self.current_type.root.id if self.current_type else ""
        self.selected_constant_id = ""
        self._clear_reference_navigation()
        # Accepting raw source is itself a completed edit. Keep its retained
        # compiler input until the user subsequently edits a visual assignment.
        self.dirty = True
        self.refresh()
        self.status.showMessage(f"Raw module {imported.name} validated and reimported", 5000)

    # ------------------------------------------------------------- constants
    def select_constant(self, constant_id: str) -> None:
        """Record the Constants-tab selection (used by undo/redo and refresh)."""
        if self.project.current_module is None:
            return
        self.selected_constant_id = constant_id if self._constant_by_id(constant_id) is not None else ""

    def _constant_by_id(self, constant_id: str):
        module = self.project.current_module
        return next((item for item in module.value_assignments if item.id == constant_id), None) if module else None

    def create_constant_from_tab(self, assignment) -> None:
        """Add a constant created in the Constants tab."""
        module = self.project.current_module
        if module is None or assignment is None:
            return
        if module.find_value(assignment.name) is not None:
            QMessageBox.warning(self, "Duplicate constant", f"A value named {assignment.name} already exists")
            return
        self._checkpoint()
        module.value_assignments.append(assignment)
        module.assignment_order.append({"kind": "value", "id": assignment.id, "prefix": "", "suffix": ""})
        self.selected_constant_id = assignment.id
        self.project.sync_imports(module)
        self._changed(f"Constant {assignment.name} added", syntax="asn1")

    def delete_constant_from_tab(self, constant_id: str) -> None:
        """Delete a constant chosen in the Constants tab (asks for confirmation)."""
        assignment = self._constant_by_id(constant_id)
        module = self.project.current_module
        if assignment is None or module is None:
            return
        if QMessageBox.question(self, "Delete constant",
                                f"Delete {assignment.name}? References to it will become invalid.") != QMessageBox.StandardButton.Yes:
            return
        self._checkpoint()
        module.forget_source_assignment(assignment, "asn1")
        module.value_assignments.remove(assignment)
        module.assignment_order = [entry for entry in module.assignment_order if entry.get("id") != assignment.id]
        self.selected_constant_id = ""
        self._changed(f"Constant {assignment.name} deleted", syntax="asn1")

    def _rename_value_references(self, module, old: str, new: str) -> None:
        for other in self.project.modules:
            for assignment in other.value_assignments:
                for node in assignment.value.walk():
                    if node.kind != "REFERENCE" or node.value != old:
                        continue
                    if other is module and not node.reference_module:
                        node.value = new
                    elif node.reference_module == module.name:
                        node.value = new
            if other is module:
                continue
            for rule in other.imports:
                if rule.get("module") == module.name and old in rule.get("values", []):
                    rule["values"] = [new if name == old else name for name in rule["values"]]

    # ------------------------------------------------------------ file I/O
    def _confirm_discard(self) -> bool:
        if not self.dirty:
            return True
        answer = QMessageBox.warning(self, "Unsaved changes", "Save changes before continuing?",
                                     QMessageBox.StandardButton.Save | QMessageBox.StandardButton.Discard | QMessageBox.StandardButton.Cancel)
        if answer == QMessageBox.StandardButton.Cancel:
            return False
        if answer == QMessageBox.StandardButton.Save:
            return self.save_project()
        return True

    def new_project(self) -> None:
        self._clear_reference_navigation()
        if not self._confirm_discard():
            return
        self.project = Project("Untitled", [TypeDefinition(name="Packet", root=create_field("SEQUENCE", "Packet"), pdu=True)])
        self.current_type = self.project.types[0]
        self.selected_id = self.current_type.root.id
        self.path = None
        self._history, self._future, self._extra_issues = [], [], []
        self.dirty = True
        self.refresh()

    def open_project(self) -> None:
        self._clear_reference_navigation()
        if not self._confirm_discard():
            return
        filename, _ = QFileDialog.getOpenFileName(self, "Open editor project", str(self.path or ""), "ASN.1 Editor Project (*.json);;All files (*)")
        if not filename:
            return
        self._load_project_filename(Path(filename))

    def _load_project_filename(self, filename) -> None:
        """Load an editable JSON project, leaving the start screen if needed."""
        if not self._in_workspace:
            self._begin_session()
        try:
            project = Project.load(filename)
        except Exception as exc:
            QMessageBox.critical(self, "Open failed", str(exc))
            return
        self.project = project
        self.current_type = project.types[-1] if project.types else None
        self.selected_id = self.current_type.root.id if self.current_type else ""
        self.path = Path(filename)
        self._history, self._future, self._extra_issues = [], [], []
        self.dirty = False
        self.refresh()

    def import_source_files(self) -> None:
        """Import supported ASN.1/ACN source without overwriting the inputs."""
        if not self._confirm_discard():
            return
        filenames, _ = QFileDialog.getOpenFileNames(
            self,
            "Import ASN.1 and optional ACN files (select related files together)",
            str(self.path.parent if self.path else ""),
            "ASN.1 / ACN source (*.asn *.asn1 *.acn);;ASN.1 files (*.asn *.asn1);;ACN files (*.acn);;All files (*)",
        )
        if not filenames:
            return
        self._load_source_filenames(filenames)

    def _load_source_filenames(self, filenames) -> None:
        """Import given ASN.1/ACN files; shared by the dialog and Open ICD."""
        if not self._in_workspace:
            self._begin_session()
        else:
            self._clear_reference_navigation()
            if not self._confirm_discard():
                return
        try:
            self.status.showMessage("Validating and importing ASN.1/ACN source…")
            QApplication.processEvents()
            result = read_source_files(filenames, acn_v2=self.acn_v2, timeout=90)
        except Exception as exc:
            self.status.clearMessage()
            QMessageBox.critical(self, "Source import failed", str(exc))
            return
        project = result.project
        all_types = list(project.all_types())
        self.project = project
        self.current_type = all_types[-1] if all_types else None
        if self.current_type is not None:
            owner = project.module_for_type(self.current_type)
            if owner is not None:
                project.set_current_module(owner.id)
            self.selected_id = self.current_type.root.id
        else:
            self.selected_id = ""
        # Source filenames are export metadata only. The editable document is
        # unsaved so Ctrl+S prompts for JSON and cannot overwrite source files.
        self.path = None
        self._history, self._future = [], []
        self._clear_reference_navigation()
        self._extra_issues = [{
            "severity": issue.severity.upper(),
            "message": f"Import: {issue.message}  [{issue.path}]",
            "field_id": "",
            "type_name": issue.path.split(".", 1)[0],
            "line": "",
        } for issue in result.issues]
        self.dirty = True
        self.refresh()
        type_count = len(all_types)
        module_count = len(project.modules)
        message = (
            f"Imported {type_count} type(s) in {module_count} module(s) from "
            f"{len(result.source_paths)} source file(s).\n\n"
            "The project is unsaved. Use Save Project… to create an editable JSON file.\n"
            "Mark types as PDU before ICD root export.\n"
        )
        if result.warnings:
            message += "\nImport warnings:\n" + "\n".join(
                f"• {issue.path}: {issue.message}" for issue in result.warnings[:20]
            )
            if len(result.warnings) > 20:
                message += f"\n…and {len(result.warnings) - 20} more (see Diagnostics)."
            QMessageBox.warning(self, "Source imported with warnings", message)
        else:
            QMessageBox.information(self, "Source import complete", message)

    def save_project(self, save_as: bool = False) -> bool:
        target = self.path
        if save_as or target is None:
            filename, _ = QFileDialog.getSaveFileName(self, "Save editor project", str(target or "packet.json"), "ASN.1 Editor Project (*.json)")
            if not filename:
                return False
            target = Path(filename)
            if not target.suffix:
                target = target.with_suffix(".json")
        try:
            self.project.save(str(target))
        except Exception as exc:
            QMessageBox.critical(self, "Save failed", str(exc))
            return False
        self.path = target
        self.dirty = False
        self._history = []
        self._future.clear()
        self._update_title()
        self.status.showMessage(f"Saved {target}", 4000)
        return True

    def export_one(self, format_name: str) -> None:
        is_asn1 = format_name.lower().startswith("asn")
        module = self.project.current_module
        default_name = module.output_filenames()[0 if is_asn1 else 1]
        initial = str(self.path.parent / default_name) if self.path else default_name
        filename, _ = QFileDialog.getSaveFileName(
            self, f"Export generated {format_name} — {module.name}", initial,
            f"{format_name} files (*.{ 'asn1' if is_asn1 else 'acn'})",
        )
        if not filename:
            return
        try:
            issues = validate_project(self.project)
            errors = [issue for issue in issues if issue.severity == ERROR]
            if errors:
                raise ValueError("Fix validation errors before export:\n" + "\n".join(issue.message for issue in errors))
            text = export_asn1(self.project) if is_asn1 else export_acn(self.project)
            Path(filename).write_text(text, encoding="utf-8")
            self.status.showMessage(f"Exported {filename}", 4000)
        except Exception as exc:
            QMessageBox.critical(self, "Export failed", str(exc))

    def export_pair(self) -> None:
        directory = QFileDialog.getExistingDirectory(self, "Export ASN.1 and ACN pair", str(self.path.parent if self.path else ""))
        if not directory:
            return
        try:
            paths = export_all(self.project, directory)
            count = len(paths) * 2
            self.status.showMessage(f"Exported {count} files for {len(paths)} module(s) to {directory}", 5000)
        except Exception as exc:
            QMessageBox.critical(self, "Export failed", str(exc))

    def _icd_default_path(self, suffix: str) -> str:
        if self.path:
            return str(self.path.with_suffix(suffix))
        return self.project.module_name + suffix

    def export_html(self) -> None:
        filename, _ = QFileDialog.getSaveFileName(
            self, "Export ICD Generator HTML",
            self._icd_default_path(".html"),
            "ICD Generator HTML document (*.html)",
        )
        if not filename:
            return
        try:
            self.status.showMessage("Compiling modules and rendering ICD Generator HTML…")
            QApplication.processEvents()
            target = write_icd_html(self.project, filename, acn_v2=self.acn_v2)
            self.status.showMessage(f"Exported ICD Generator HTML: {target}", 5000)
        except Exception as exc:
            QMessageBox.critical(self, "ICD HTML export failed", str(exc))

    def export_excel(self) -> None:
        filename, _ = QFileDialog.getSaveFileName(
            self, "Export ICD Generator Excel",
            self._icd_default_path(".xlsx"),
            "ICD Generator Excel workbook (*.xlsx)",
        )
        if not filename:
            return
        try:
            self.status.showMessage("Compiling modules and rendering ICD Generator Excel…")
            QApplication.processEvents()
            target = write_icd_excel(self.project, filename, acn_v2=self.acn_v2)
            self.status.showMessage(f"Exported ICD Generator Excel: {target}", 5000)
        except Exception as exc:
            QMessageBox.critical(self, "ICD Excel export failed", str(exc))

    def set_acn_v2(self, enabled: bool) -> None:
        self.acn_v2 = bool(enabled)
        mode = "--acn-v2" if self.acn_v2 else "legacy ACN"
        self.status.showMessage(f"Compiler validation mode: {mode}", 4000)

    def validate_compiler(self) -> None:
        mode = "--acn-v2" if self.acn_v2 else "legacy ACN"
        self.status.showMessage(f"Running local asn1scc ({mode})…")
        QApplication.processEvents()
        result = run_validation(self.project, timeout=45, acn_v2=self.acn_v2)
        output = result.get("output") or result.get("error") or "No compiler output"
        self._extra_issues = [] if result.get("ok") else [{
            "severity": "ERROR", "message": output, "field_id": "", "type_name": self.project.module_name, "line": "",
        }]
        self.refresh()
        if not self.output.isVisible():
            self.output.show()
        if result.get("ok"):
            QMessageBox.information(self, "asn1scc validation", f"ASN.1 and ACN models passed {mode} validation.\n\n" + output)
        else:
            QMessageBox.warning(self, "asn1scc validation", output)

    def toggle_theme(self) -> None:
        self.dark = not self.dark
        apply_theme(QApplication.instance(), self.dark)
        self.packet_tree.set_theme(self.dark)
        self.source_view.set_theme(self.dark)
        self._apply_canvas_theme()
        self.actions["theme"].setText("Dark theme" if self.dark else "Light theme")

    def closeEvent(self, event: QCloseEvent) -> None:
        if self._confirm_discard():
            event.accept()
        else:
            event.ignore()


def _validate_source_text(project: Project, asn1_text: str, acn_text: str) -> list[dict[str, Any]]:
    """Compile edited text together with the project's other modules."""
    import tempfile

    try:
        from .exporter import export_modules as _export_modules
        from .ui.compiler import find_compiler
    except ImportError:  # direct script execution
        from exporter import export_modules as _export_modules
        from ui.compiler import find_compiler

    compiler = find_compiler()
    if compiler is None:
        raise RuntimeError("asn1scc compiler not found")
    active = project.current_module
    with tempfile.TemporaryDirectory(prefix="asn1-editor-apply-") as directory:
        root = Path(directory)
        files = []
        for entry in _export_modules(project):
            if entry["name"] == active.name:
                asn1, acn = asn1_text, acn_text
            else:
                asn1, acn = entry["asn1"], entry["acn"]
            asn1_path = root / Path(entry["asn1_filename"]).name
            acn_path = root / Path(entry["acn_filename"]).name
            asn1_path.write_text(asn1, encoding="utf-8")
            acn_path.write_text(acn, encoding="utf-8")
            files.extend([str(asn1_path), str(acn_path)])
        import subprocess

        process = subprocess.run([str(compiler), *files], capture_output=True, text=True, timeout=120)
        issues = _parse_compiler_issues(process.stdout + process.stderr)
        return issues


def _parse_compiler_issues(output: str) -> list[dict[str, Any]]:
    """Extract file/line/message triples from asn1scc output."""
    import re

    issues = []
    for line in output.splitlines():
        match = re.search(r"(\S+\.(?:asn1?|acn)):(\d+):\s*(?:error|warning)?\s*(.*)", line, re.I)
        if match:
            issues.append({"line": int(match.group(2)), "message": match.group(3).strip(),
                           "file": match.group(1)})
        elif "error" in line.lower():
            issues.append({"line": None, "message": line.strip()})
    return issues


def _apply_source_text(window: "MainWindow", asn1_text: str, acn_text: str) -> dict[str, Any]:
    """Compiler-validated round trip of edited pane text into a project."""
    project = window.project
    issues = _validate_source_text(project, asn1_text, acn_text)
    fatal = [i for i in issues if i.get("line")]
    if fatal:
        return {"ok": False, "issues": issues}
    import tempfile

    active = project.current_module
    asn1_name, acn_name = active.output_filenames()
    with tempfile.TemporaryDirectory(prefix="asn1-editor-apply-") as directory:
        asn1_path = Path(directory) / Path(asn1_name).name
        acn_path = Path(directory) / Path(acn_name).name
        asn1_path.write_text(asn1_text, encoding="utf-8")
        acn_path.write_text(acn_text, encoding="utf-8")
        extra = []
        try:
            from .exporter import export_modules as _export_modules
        except ImportError:
            from exporter import export_modules as _export_modules
        for entry in _export_modules(project):
            if entry["name"] == active.name:
                continue
            other_asn1 = Path(directory) / Path(entry["asn1_filename"]).name
            other_acn = Path(directory) / Path(entry["acn_filename"]).name
            other_asn1.write_text(entry["asn1"], encoding="utf-8")
            other_acn.write_text(entry["acn"], encoding="utf-8")
        generated = read_source_files([str(asn1_path), str(acn_path)] +
                                      [str(p) for p in sorted(Path(directory).glob("*.asn1"))
                                       if p.name not in (Path(asn1_name).name,)],
                                      acn_v2=window.acn_v2, timeout=120)
    return {"ok": True, "issues": [], "warnings": generated.warnings,
            "project": generated.project}


def main() -> int:
    app = QApplication.instance() or QApplication([os.path.basename(__file__)])
    app.setOrganizationName("asn1scc")
    app.setApplicationName(APP_NAME)
    apply_theme(app, True)
    window = MainWindow()
    window.show()
    return app.exec()


__all__ = ["MainWindow", "main", "APP_NAME"]
