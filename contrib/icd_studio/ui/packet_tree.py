# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Horizontal mindmap-like tree of packet types (XMLSpy-style overview).

The tree shows every project type and its nested structure, with a distinct
symbol and colour per kind, so SEQUENCE, CHOICE, SEQUENCE OF and references can
be told apart at a glance. Clicking selects the type or field; double-clicking a
composite reference opens it in the compact canvas, like the canvas itself.
"""
from __future__ import annotations

from PySide6.QtCore import QEvent, QPoint, Qt, QRectF, QTimer, Signal
from PySide6.QtGui import QBrush, QColor, QFont, QPainter, QPen, QPolygonF, QShortcut, QKeySequence
from PySide6.QtWidgets import (
    QComboBox, QGraphicsScene, QGraphicsView, QHBoxLayout, QLabel, QLineEdit,
    QToolButton, QVBoxLayout, QWidget,
)

try:
    from ..model import Project
    from .theme import kind_style, tree_colors
except ImportError:  # pragma: no cover - direct script imports
    from model import Project  # type: ignore
    from ui.theme import kind_style, tree_colors  # type: ignore

# Dark-theme defaults; both dictionaries are refreshed by theme_style() when the
# application theme changes (see MainWindow.toggle_theme).
_DARK_KINDS = {
    "SEQUENCE": ("▤", "#55D6E8"),
    "SEQUENCE_OF": ("≡", "#4ADE80"),
    "CHOICE": ("◆", "#C4B5FD"),
    "REFERENCE": ("↗", "#FBBF24"),
    "ENUMERATED": ("①", "#F472B6"),
    "INTEGER": ("#", "#93C5FD"),
    "REAL": ("≈", "#93C5FD"),
    "BOOLEAN": ("◐", "#93C5FD"),
    "IA5String": ("A", "#FCD34D"),
    "NumericString": ("A", "#FCD34D"),
    "OCTET_STRING": ("▦", "#A7F3D0"),
    "BIT_STRING": ("▥", "#A7F3D0"),
    "NULL": ("∅", "#9AA8BC"),
    "RAW": ("⚑", "#F87171"),
}
KIND_STYLE = dict(_DARK_KINDS)
_TREE_COLORS = tree_colors(True)
NODE_WIDTH = 172
NODE_HEIGHT = 34
H_GAP = 56
V_GAP = 12
ZOOM_MIN = 30
ZOOM_MAX = 300
ZOOM_STEP = 10


class _Node:
    """One painted box plus links to its children and parent."""

    __slots__ = ("key", "label", "symbol", "color", "detail", "kind", "field_id",
                 "type_id", "parent", "children", "x", "y", "depth")

    def __init__(self, key, label, kind, symbol, color, detail="", field_id="", type_id=""):
        self.key = key
        self.label = label
        self.kind = kind
        self.symbol = symbol
        self.color = color
        self.detail = detail
        self.field_id = field_id
        self.type_id = type_id
        self.parent = None
        self.children = []
        self.x = 0.0
        self.y = 0.0
        self.depth = 0

    @property
    def rect(self) -> QRectF:
        return QRectF(self.x, self.y, NODE_WIDTH, NODE_HEIGHT)


class PacketTreeView(QWidget):
    """Filterable horizontal overview; emits IDs rather than mutating the model."""

    field_selected = Signal(str)
    reference_open = Signal(str)
    zoom_changed = Signal(int)

    def __init__(self, parent=None):
        super().__init__(parent)
        self.project: Project | None = None
        self.selected_id = ""
        self.zoom = 100
        self.dark = True
        self._nodes: dict[str, _Node] = {}
        self._all_roots: list[_Node] = []
        self._center_target = None
        layout = QVBoxLayout(self)
        layout.setContentsMargins(0, 0, 0, 0)
        layout.setSpacing(4)
        header = QHBoxLayout()
        title = QLabel("PACKET TREE")
        self.title_label = title
        self.title_label.setStyleSheet(
            f"font-size:10px;font-weight:700;color:{_TREE_COLORS['tree_muted']}")
        header.addWidget(title)
        header.addStretch(1)
        self.filter_edit = QLineEdit()
        self.filter_edit.setPlaceholderText("Filter types…")
        self.filter_edit.setClearButtonEnabled(True)
        self.filter_edit.setMaximumWidth(180)
        self.filter_edit.textChanged.connect(lambda _text: self.rebuild())
        header.addWidget(self.filter_edit)
        self.scope = QComboBox()
        self.scope.addItem("All types", "all")
        self.scope.addItem("Current module", "module")
        self.scope.currentIndexChanged.connect(lambda _index: self.rebuild())
        header.addWidget(self.scope)
        header.addSpacing(8)
        self.zoom_out_button = QToolButton()
        self.zoom_out_button.setText("−")
        self.zoom_out_button.setToolTip("Zoom out (Ctrl+−, Ctrl+wheel)")
        self.zoom_out_button.clicked.connect(lambda: self.set_zoom(self.zoom - ZOOM_STEP))
        self.zoom_label = QLabel("100%")
        self.zoom_label.setMinimumWidth(44)
        self.zoom_label.setAlignment(Qt.AlignmentFlag.AlignCenter)
        self.zoom_label.setToolTip("Packet tree zoom (Ctrl+wheel, Ctrl+Plus/Minus)")
        self.zoom_in_button = QToolButton()
        self.zoom_in_button.setText("+")
        self.zoom_in_button.setToolTip("Zoom in (Ctrl++, Ctrl+wheel)")
        self.zoom_in_button.clicked.connect(lambda: self.set_zoom(self.zoom + ZOOM_STEP))
        self.zoom_reset_button = QToolButton()
        self.zoom_reset_button.setText("100%")
        self.zoom_reset_button.setToolTip("Reset packet tree zoom to 100%")
        self.zoom_reset_button.setVisible(False)
        self.zoom_reset_button.clicked.connect(lambda: self.set_zoom(100))
        header.addWidget(self.zoom_out_button)
        header.addWidget(self.zoom_label)
        header.addWidget(self.zoom_in_button)
        header.addWidget(self.zoom_reset_button)
        layout.addLayout(header)
        self.scene = QGraphicsScene(self)
        self.view = QGraphicsView(self.scene)
        self.view.setRenderHints(QPainter.RenderHint.Antialiasing | QPainter.RenderHint.TextAntialiasing)
        self.view.setDragMode(QGraphicsView.DragMode.ScrollHandDrag)
        self.view.setHorizontalScrollBarPolicy(Qt.ScrollBarPolicy.ScrollBarAsNeeded)
        self.view.setVerticalScrollBarPolicy(Qt.ScrollBarPolicy.ScrollBarAsNeeded)
        self.view.setBackgroundBrush(QBrush(QColor(_TREE_COLORS["tree_bg"])))
        self.view.mousePressEvent = self._mouse_press
        self.view.mouseDoubleClickEvent = self._mouse_double_click
        # Route the view's wheel events to the tree so Ctrl+wheel zooms.
        self.view.wheelEvent = self._wheel
        self.view.setFocusPolicy(Qt.FocusPolicy.StrongFocus)
        # Ctrl+= arrives as "+" with Shift on most layouts; register all spellings.
        for keys in ("Ctrl++", "Ctrl+=", "Ctrl+-", "Ctrl+_", "Ctrl+0"):
            shortcut = QShortcut(QKeySequence(keys), self)
            shortcut.setContext(Qt.ShortcutContext.WidgetWithChildrenShortcut)
            shortcut.activated.connect(lambda keys=keys: self._shortcut_zoom(keys))
        self.set_zoom(self.zoom)
        layout.addWidget(self.view, 1)
        self.empty = QLabel("No packet types match the filter")
        self.empty.setAlignment(Qt.AlignmentFlag.AlignCenter)
        layout.addWidget(self.empty)
        self._apply_theme_surfaces()
        self.setMinimumHeight(120)

    # ----------------------------------------------------------------- model
    def set_project(self, project: Project, selected_field_id: str = "") -> None:
        """Refresh from the project; a pure selection change only repaints.

        Rebuilding on every canvas click or model update reset the scroll
        position, which made zoomed-in browsing jump on each interaction.
        """
        previous = self.project
        self.project = project
        self.selected_id = selected_field_id
        if previous is not project or not self._all_roots or not self._up_to_date():
            self.rebuild()
        else:
            self.repaint_selection()

    def _up_to_date(self) -> bool:
        """True when the painted graph still matches the project's types.

        Compares a compact projection of the model (one level deep, references
        by name) with the painted roots, so renames/additions inside a type
        refresh the overview while unrelated project edits keep the scroll.
        """
        if self.project is None:
            return False
        visible = self._visible_types()
        if len(visible) != len(self._all_roots):
            return False
        for root, definition in zip(self._all_roots, visible):
            if root.type_id != definition.id or root.kind != definition.root.kind:
                return False
            # The root box is the type assignment, so the painted type box is
            # the root's single child; its children are the components.
            components = tuple(child.label for child in root.children)
            expected = tuple(child.name for child in definition.root.children)
            if components != expected:
                return False
        return True

    def _apply_theme_surfaces(self) -> None:
        """Apply theme colours to the QSS-styled bits (view, labels, empty text)."""
        self.view.setBackgroundBrush(QBrush(QColor(_TREE_COLORS["tree_bg"])))
        self.empty.setStyleSheet(f"color:{_TREE_COLORS['tree_muted']};padding:8px")
        self.title_label.setStyleSheet(
            f"font-size:10px;font-weight:700;color:{_TREE_COLORS['tree_muted']}")

    def set_theme(self, dark: bool) -> None:
        """Adopt the application theme: surfaces, labels and kind colours.

        The scene is rebuilt because QSS cannot restyle QGraphicsItems, and the
        per-kind accents differ between themes for contrast.
        """
        global KIND_STYLE, _TREE_COLORS
        self.dark = bool(dark)
        KIND_STYLE = kind_style(self.dark)
        _TREE_COLORS = tree_colors(self.dark)
        self._apply_theme_surfaces()
        for root in self._all_roots:
            self._recolour(root)
        if self._all_roots:
            self.repaint_selection()

    def _recolour(self, node: _Node) -> None:
        symbol, colour = KIND_STYLE.get(node.kind, ("?", _TREE_COLORS["tree_muted"]))
        node.symbol = symbol
        node.color = colour
        for child in node.children:
            self._recolour(child)

    def node_for_field(self, field_id: str) -> _Node | None:
        return self._nodes.get(f"field:{field_id}")

    def _visible_types(self):
        if self.project is None:
            return []
        needle = self.filter_edit.text().strip().lower()
        scope = self.scope.currentData()
        active = self.project.current_module
        items = []
        for definition in self.project.all_types():
            owner = self.project.module_for_type(definition)
            if scope == "module" and owner is not active:
                continue
            if needle and needle not in definition.name.lower() and needle not in owner.name.lower():
                continue
            items.append(definition)
        return items

    def repaint_selection(self) -> None:
        """Re-colour boxes for a selection change without relayout/repaint cost."""
        self.scene.clear()
        for root in self._all_roots:
            self._paint_node(root)

    def rebuild(self) -> None:
        self.scene.clear()
        self._nodes.clear()
        self._all_roots = []
        if self.project is None:
            return
        for definition in self._visible_types():
            owner = self.project.module_for_type(definition)
            root_kind = definition.root.kind
            symbol, color = KIND_STYLE.get(root_kind, ("?", _TREE_COLORS["tree_muted"]))
            root = _Node(
                f"type:{definition.id}", definition.name, root_kind, symbol, color,
                detail=f"{owner.name} · {'PDU' if definition.pdu else 'type'}"
                       + (f" · {len(definition.parameters)} parameter(s)" if definition.parameters else ""),
                field_id=definition.root.id, type_id=definition.id,
            )
            self._nodes[root.key] = root
            self._nodes.setdefault(definition.root.id, root)
            self._nodes.setdefault(f"field:{definition.root.id}", root)
            # The type box is the painted root; its components are its children.
            for child in definition.root.children:
                self._expand(root, child, self.project, owner, 1)
            self._all_roots.append(root)
        self._layout()
        self._paint()

    def _expand(self, parent: _Node, field, project: Project, owner, depth: int,
                override: str = "", seen: tuple = ()):
        """Append child nodes for *field*; references expand their target once."""
        if depth > 8:
            return
        target = field
        note = ""
        if field.kind == "REFERENCE":
            resolved = project.resolve_reference(field.reference_name, owner)
            if resolved is not None:
                target = resolved[1].root
                note = f" → {resolved[1].name}"
                if resolved[1].id in seen:
                    note += " (recursive)"
                    target_kind = resolved[1].root.kind
                    symbol, color = KIND_STYLE.get("REFERENCE", ("↗", "#FBBF24"))
                    node = _Node(f"{parent.key}/{field.id}", field.name, "REFERENCE", symbol, color,
                                 detail=f"{field.reference_name}{note}", field_id=field.id,
                                 type_id=resolved[1].id)
                    parent.children.append(node)
                    node.parent = parent
                    self._nodes[node.key] = node
                    self._nodes[f"field:{field.id}"] = node
                    return
                seen = seen + (resolved[1].id,)
            else:
                symbol, color = KIND_STYLE["RAW"]
                node = _Node(f"{parent.key}/{field.id}", field.name, "REFERENCE", symbol, color,
                             detail=f"{field.reference_name} (unresolved)", field_id=field.id)
                parent.children.append(node)
                node.parent = parent
                self._nodes[node.key] = node
                self._nodes[f"field:{field.id}"] = node
                return
        kind = override or target.kind
        symbol, color = KIND_STYLE.get(kind, ("?", _TREE_COLORS["tree_muted"]))
        extra = ""
        if kind == "SEQUENCE_OF":
            size_min, size_max = field.get_min(), field.get_max()
            if size_min or size_max:
                extra = f" SIZE({size_min or '0'}..{size_max or '*'})"
        elif kind in ("IA5String", "OCTET_STRING", "BIT_STRING"):
            size_min, size_max = field.get_min(), field.get_max()
            if size_min or size_max:
                extra = f" ({size_min or '0'}..{size_max or '*'})"
        optional = " OPTIONAL" if getattr(target, "optional", False) and target is not field else ""
        label = field.name or "(root)"
        node = _Node(
            f"{parent.key}/{field.id}", label, kind, symbol, color,
            detail=f"{kind}{note}{optional}{extra}",
            field_id=field.id, type_id=owner.types and _owner_type_id(owner, field) or "",
        )
        parent.children.append(node)
        node.parent = parent
        self._nodes[f"{parent.key}/{field.id}"] = node
        self._nodes[f"field:{field.id}"] = node
        if field.kind != "REFERENCE":
            for child in field.children:
                self._expand(node, child, project, owner, depth + 1, seen=seen)
        else:
            for child in target.children:
                self._expand(node, child, project, owner, depth + 1, seen=seen)

    # ---------------------------------------------------------------- layout
    def _layout(self) -> None:
        """Assign coordinates: horizontal depth, children stacked vertically."""
        cursor = 0.0
        for root in self._all_roots:
            height = max(1, self._leaf_count(root))
            self._place(root, 0, cursor, height)
            cursor += height * (NODE_HEIGHT + V_GAP) + V_GAP * 2

    def _leaf_count(self, node: _Node) -> int:
        if not node.children:
            return 1
        return max(1, sum(self._leaf_count(child) for child in node.children))

    def _place(self, node: _Node, depth: int, top: float, leaves: int) -> None:
        node.depth = depth
        total = leaves * (NODE_HEIGHT + V_GAP)
        node.y = top + total / 2 - NODE_HEIGHT / 2
        node.x = depth * (NODE_WIDTH + H_GAP)
        cursor = top
        for child in node.children:
            count = self._leaf_count(child)
            self._place(child, depth + 1, cursor, count)
            cursor += count * (NODE_HEIGHT + V_GAP)

    # ----------------------------------------------------------------- paint
    def _paint(self) -> None:
        self._center_target = None
        for root in self._all_roots:
            self._paint_node(root)
        rect = self.scene.itemsBoundingRect()
        # Never shrink the scene below the scaled viewport: a scene narrower
        # than the view leaves the horizontal scrollbar at range 0, so the
        # overview could pan up/down but not left/right.
        margin = 20.0
        factor = self.zoom / 100.0
        needed_w = self.view.viewport().width() / factor
        needed_h = self.view.viewport().height() / factor
        rect = rect.adjusted(-margin, -margin, margin, margin)
        width = max(rect.width(), needed_w)
        height = max(rect.height(), needed_h)
        self.scene.setSceneRect(QRectF(rect.left(), rect.top(), width, height))
        self.empty.setVisible(not self._all_roots)
        # Never fit the whole graph: that shrank every label to an unreadable
        # size. Position on the selected/current type at the chosen zoom; the
        # centring is applied by showEvent/finish_layout once the view has its
        # real size (before that the viewport is 100 px wide and clamping
        # leaves the horizontal scrollbar stuck at range 0).
        if self._all_roots:
            selected = self.node_for_field(self.selected_id) if self.selected_id else None
            if selected is None:
                active = self.project.current_module if self.project is not None else None
                selected = next((root for root in self._all_roots
                                 if active is not None and root.label in
                                 [item.name for item in active.types]), self._all_roots[0])
            self._center_target = selected
        self.finish_layout()

    def _content_rect(self) -> QRectF:
        """Bounds of the graph only, ignoring any previously enlarged scene."""
        if not self._all_roots:
            return QRectF()
        left = min(root.x for root in self._all_roots)
        top = min(node.y for node in self._nodes.values())
        right = 0.0
        bottom = 0.0
        for node in self._nodes.values():
            rect = node.rect
            right = max(right, rect.right())
            bottom = max(bottom, rect.bottom())
        return QRectF(left, top, max(right - left, 1.0), max(bottom - top, 1.0))

    def _ensure_scene_covers_viewport(self) -> None:
        """Size the scene from the graph plus one viewport of panning room.

        A viewer whose scene is narrower than its viewport keeps the horizontal
        scrollbar at range 0; nodes to the right then cannot be reached.
        """
        if not self._all_roots:
            return
        content = self._content_rect()
        factor = max(self.zoom / 100.0, 0.01)
        view_w = self.view.viewport().width() / factor
        view_h = self.view.viewport().height() / factor
        margin = 20.0
        # Reserve half a viewport on every side so a cursor anywhere in the
        # viewport can stay anchored on a graph point while zooming.
        self.scene.setSceneRect(QRectF(
            content.left() - margin - view_w / 2, content.top() - margin - view_h / 2,
            max(content.width() + 2 * margin + view_w, view_w + 2),
            max(content.height() + 2 * margin + view_h, view_h + 2),
        ))

    def resizeEvent(self, event):
        super().resizeEvent(event)
        if self._all_roots:
            self._ensure_scene_covers_viewport()

    def showEvent(self, event):
        super().showEvent(event)
        QTimer.singleShot(0, self.finish_layout)

    def finish_layout(self) -> None:
        """Apply the pending centring now that the viewport has its real size."""
        if not self._all_roots:
            return
        target = getattr(self, "_center_target", None)
        self._apply_zoom(target.rect.center() if target is not None else None, self.zoom)
        self._center_target = None

    def _paint_node(self, node: _Node) -> None:
        for child in node.children:
            self._paint_node(child)
            pen = QPen(QColor(node.color))
            pen.setWidthF(1.6)
            pen.setCapStyle(Qt.PenCapStyle.RoundCap)
            start = QPoint(int(node.x + NODE_WIDTH), int(node.y + NODE_HEIGHT / 2))
            end_x = int(child.x)
            mid = int(node.y + NODE_HEIGHT / 2 + (child.y + NODE_HEIGHT / 2 - node.y - NODE_HEIGHT / 2) / 2)
            self.scene.addLine(start.x(), start.y(), int(start.x() + H_GAP / 2), start.y(), pen)
            self.scene.addLine(int(start.x() + H_GAP / 2), start.y(), int(start.x() + H_GAP / 2), int(child.y + NODE_HEIGHT / 2), pen)
            self.scene.addLine(int(start.x() + H_GAP / 2), int(child.y + NODE_HEIGHT / 2), end_x, int(child.y + NODE_HEIGHT / 2), pen)
            arrow = QPolygonF([
                QPoint(int(end_x - 7), int(child.y + NODE_HEIGHT / 2 - 4)),
                QPoint(int(end_x - 7), int(child.y + NODE_HEIGHT / 2 + 4)),
                QPoint(int(end_x - 1), int(child.y + NODE_HEIGHT / 2)),
            ])
            self.scene.addPolygon(arrow, QPen(QColor(node.color)), QBrush(QColor(node.color)))
        selected = bool(node.field_id) and node.field_id == self.selected_id
        box = self.scene.addRect(
            node.rect,
            QPen(QColor("#55D6E8" if selected else node.color), 2.4 if selected else 1.2),
            QBrush(QColor(_TREE_COLORS["tree_group"]
                          if node.kind in ("SEQUENCE", "CHOICE", "SEQUENCE_OF")
                          else _TREE_COLORS["tree_card"])),
        )
        box.setToolTip(f"{node.label}\n{node.detail}")
        box.setData(0, node.key)
        label = self.scene.addSimpleText(f"{node.symbol}  {node.label}", _font(11, bold=True))
        # Kind colour keeps the symbol identifiable; label text uses the theme
        # foreground so it stays readable on both surfaces.
        label.setBrush(QBrush(QColor(node.color if node.depth == 0 else _TREE_COLORS["tree_text"])))
        label.setPos(node.x + 8, node.y + 7)
        label.setData(0, node.key)
        detail = self.scene.addSimpleText(node.detail, _font(8, italic=True))
        detail.setBrush(QBrush(QColor(_TREE_COLORS["tree_muted"])))
        detail.setPos(node.x + 9, node.y + 21)
        detail.setData(0, node.key)

    # ------------------------------------------------------------------ zoom
    def set_zoom(self, value) -> None:
        """Scale the tree around the view centre; the window size never changes."""
        previous = self.zoom
        self.zoom = max(ZOOM_MIN, min(ZOOM_MAX, int(value)))
        self.zoom_label.setText(f"{self.zoom}%")
        self.zoom_reset_button.setVisible(self.zoom != 100)
        self.zoom_out_button.setEnabled(self.zoom > ZOOM_MIN)
        self.zoom_in_button.setEnabled(self.zoom < ZOOM_MAX)
        self.zoom_changed.emit(self.zoom)
        if previous == self.zoom:
            return
        centre = self.view.mapToScene(self.view.viewport().rect().center()) \
            if self._all_roots else None
        self._apply_zoom(centre, previous)

    def _apply_zoom(self, scene_anchor, previous_zoom, cursor_screen=None) -> None:
        """Scale, size the scene, then put *scene_anchor* back under the cursor.

        Qt maps scene coordinates only after the view has laid out with the new
        transform and scene rectangle, so the anchor correction runs after
        ``_ensure_scene_covers_viewport`` and reads ``mapFromScene`` then.
        """
        factor = self.zoom / 100.0
        self.view.resetTransform()
        self.view.scale(factor, factor)
        self._ensure_scene_covers_viewport()
        if scene_anchor is None:
            return
        if cursor_screen is None:
            self.view.centerOn(scene_anchor)
            return
        # Iterate: each pass removes the measured on-screen drift.
        for _ in range(3):
            mapped = self.view.mapFromScene(scene_anchor)
            dx = mapped.x() - cursor_screen.x()
            dy = mapped.y() - cursor_screen.y()
            if abs(dx) <= 1 and abs(dy) <= 1:
                break
            hbar = self.view.horizontalScrollBar()
            vbar = self.view.verticalScrollBar()
            hbar.setValue(hbar.value() + dx)
            vbar.setValue(vbar.value() + dy)

    def _shortcut_zoom(self, keys: str) -> None:
        # Compare the literal spellings: Qt's normalised key text ("Ctrl++")
        # contains "-" and must not be mistaken for zoom out.
        if keys in ("Ctrl++", "Ctrl+="):
            self.set_zoom(self.zoom + ZOOM_STEP)
        elif keys in ("Ctrl+-", "Ctrl+_"):
            self.set_zoom(self.zoom - ZOOM_STEP)
        else:
            self.set_zoom(100)

    def _wheel(self, event) -> None:
        """Ctrl+wheel zooms around the cursor; plain wheel scrolls normally."""
        if event.modifiers() & Qt.KeyboardModifier.ControlModifier:
            steps = event.angleDelta().y() / 120 if event.angleDelta().y() else 0
            if steps:
                cursor = event.position().toPoint()
                anchor = self.view.mapToScene(cursor)
                previous = self.zoom
                target = self.zoom + int(round(steps * ZOOM_STEP))
                self.zoom = max(ZOOM_MIN, min(ZOOM_MAX, target))
                self.zoom_label.setText(f"{self.zoom}%")
                self.zoom_reset_button.setVisible(self.zoom != 100)
                self.zoom_out_button.setEnabled(self.zoom > ZOOM_MIN)
                self.zoom_in_button.setEnabled(self.zoom < ZOOM_MAX)
                if self.zoom != previous:
                    self._apply_zoom(anchor, previous, cursor_screen=cursor)
            event.accept()
            return
        QGraphicsView.wheelEvent(self.view, event)

    # ---------------------------------------------------------------- events
    def node_at(self, point) -> _Node | None:
        scene_point = self.view.mapToScene(point)
        for item in self.scene.items(scene_point):
            key = item.data(0)
            if key:
                return self._nodes.get(str(key))
        return None

    def _mouse_press(self, event) -> None:
        node = self.node_at(event.position().toPoint())
        if node is not None and node.field_id:
            self.selected_id = node.field_id
            self.field_selected.emit(node.field_id)
            # The main window reports back via set_project/selection; a full
            # rebuild here would delete the item still handling this event.
        QGraphicsView.mousePressEvent(self.view, event)

    def _mouse_double_click(self, event) -> None:
        node = self.node_at(event.position().toPoint())
        if node is not None and node.field_id and node.kind == "REFERENCE" and node.type_id:
            self.reference_open.emit(node.field_id)
        elif node is not None and node.kind in ("SEQUENCE", "CHOICE") and node.field_id:
            self.reference_open.emit(node.field_id)
        QGraphicsView.mouseDoubleClickEvent(self.view, event)


def _owner_type_id(owner, field) -> str:
    for definition in owner.types:
        if any(node.id == field.id for node in definition.root.walk()):
            return definition.id
    return ""


def _font(size: int, *, bold: bool = False, italic: bool = False) -> QFont:
    from PySide6.QtGui import QFont
    font = QFont()
    font.setPixelSize(size)
    font.setBold(bold)
    font.setItalic(italic)
    return font


__all__ = ["PacketTreeView", "KIND_STYLE"]
