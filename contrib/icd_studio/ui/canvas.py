# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Structured, ICD-inspired packet canvas with nested flow layouts and DnD."""
from __future__ import annotations

from PySide6.QtCore import QMimeData, QPoint, Qt, QTimer, Signal
from PySide6.QtGui import QCursor, QDrag, QFont
from PySide6.QtWidgets import (
    QFrame, QHBoxLayout, QLabel, QMenu, QMessageBox, QPlainTextEdit, QScrollArea,
    QSizePolicy, QToolButton, QVBoxLayout, QWidget,
)

try:
    from .flow_layout import FlowLayout
    from .icons import icon
    from .palette import PALETTE_MIME
    from .theme import packet_colors
except ImportError:  # pragma: no cover - direct script imports
    from flow_layout import FlowLayout  # type: ignore
    from icons import icon  # type: ignore
    from palette import PALETTE_MIME  # type: ignore
    from theme import packet_colors  # type: ignore

FIELD_MIME = "application/x-asn1-editor-field"
GROUPS = {"SEQUENCE", "SEQUENCE_OF", "CHOICE"}
#: True for the dark theme; the canvas reads colours for its inline styles.
_DARK_THEME = [True]


def canvas_colors() -> dict[str, str]:
    """Packet-view colours for the current theme (ICD Generator compact look)."""
    return packet_colors(_DARK_THEME[0])


def set_canvas_theme(dark: bool) -> None:
    """Switch the palette used by inline widget styles on the packet canvas."""
    _DARK_THEME[0] = bool(dark)


def _clear(layout):
    while layout.count():
        item = layout.takeAt(0)
        widget = item.widget()
        if widget is not None:
            widget.hide()
            widget.deleteLater()
        child = item.layout()
        if child is not None:
            _clear(child)


def _transparent(widget):
    widget.setAttribute(Qt.WidgetAttribute.WA_TransparentForMouseEvents, True)
    return widget


class FieldBlock(QFrame):
    """One field card; the canvas owns all model mutations."""
    def __init__(self, canvas, field, row=None, depth=0, alternative=False, root=False):
        super().__init__(canvas)
        self.canvas = canvas
        self.field = field
        self.field_id = str(field.id)
        self.kind = str(field.kind)
        self.reference_kind = self._resolve_reference_kind()
        self.depth = depth
        self.root = root
        self.collapsed = self.field_id in canvas.collapsed
        self._drag_start = QPoint()
        self._drop_mode = None
        self._drop_edge = None
        self.setObjectName("fieldBlock")
        self.setProperty("class", "fieldBlock")
        self.setProperty("alternative", bool(alternative))
        self.setProperty("composite", self.kind in GROUPS)
        self.setProperty("rootBlock", bool(root))
        self.setAcceptDrops(True)
        # Cells in one row share a height (see PacketCanvas._align_rows); this
        # policy lets a scalar body fill the row instead of floating mid-cell.
        self.setSizePolicy(QSizePolicy.Policy.Preferred, QSizePolicy.Policy.MinimumExpanding)
        self.setMinimumWidth(178 if self.kind not in GROUPS else 260)
        self.setMaximumWidth(10000)
        navigation = ("\nDouble-click to edit the referenced type"
                      if self.reference_kind in {"SEQUENCE", "CHOICE"} else "")
        self.setToolTip(
            f"{field.name or '(unnamed)'}\n{self.display_kind}\n"
            "Click to select · drag to move" + navigation + "\n"
            "Drop on an edge: before/after · container center/header: inside"
        )
        outer = QVBoxLayout(self)
        outer.setContentsMargins(0, 0, 0, 0)
        outer.setSpacing(0)
        self.header = QFrame()
        self.header.setObjectName("groupHeader" if self.kind in GROUPS else "fieldHeader")
        self.header.setProperty("class", "groupHeader" if self.kind in GROUPS else "fieldHeader")
        self.header.setCursor(Qt.CursorShape.PointingHandCursor)
        self.header.installEventFilter(self)
        header_layout = QHBoxLayout(self.header)
        header_layout.setContentsMargins(9, 7, 6, 7)
        header_layout.setSpacing(5)
        if self.kind in GROUPS:
            colors = canvas_colors()
            color = {"SEQUENCE": colors["kind_sequence"],
                     "SEQUENCE_OF": colors["kind_sequence_of"],
                     "CHOICE": colors["kind_choice"]}[self.kind]
            self.header.setProperty("kind", self.kind)
            # Flat ICD-style header: neutral band, kind colour on the border.
            self.header.setStyleSheet(
                f"background:{colors['packet_header']};border-bottom:2px solid {color};"
                f"border-radius:3px 3px 0 0;")
            self.accent_color = color
        self.collapse_button = QToolButton()
        self.collapse_button.setIcon(icon("collapse" if not self.collapsed else "expand", 13, "#9AA8BC"))
        self.collapse_button.setToolTip("Collapse/expand this group")
        self.collapse_button.setVisible(self.kind in GROUPS)
        self.collapse_button.clicked.connect(self.toggle_collapsed)
        header_layout.addWidget(self.collapse_button)
        name = QLabel(str(field.name) or "(unnamed)")
        name.setStyleSheet("font-weight:700;background:transparent;border:none")
        _transparent(name)
        header_layout.addWidget(name)
        kind_label = QLabel(self.display_kind)
        kind_label.setObjectName("badge")
        kind_label.setProperty("class", "badge")
        kind_label.setStyleSheet("font-size:9px;padding:1px 5px;background:transparent;border:none")
        _transparent(kind_label)
        header_layout.addWidget(kind_label)
        if alternative:
            alternative_label = QLabel("ALT")
            alternative_label.setObjectName("badge")
            alternative_label.setProperty("class", "badge")
            alternative_label.setStyleSheet("font-size:9px;padding:1px 5px;background:transparent;border:none")
            _transparent(alternative_label)
            header_layout.addWidget(alternative_label)
        header_layout.addStretch(1)
        more = QToolButton()
        more.setIcon(icon("more", 15, "#9AA8BC"))
        more.setToolTip("Field actions")
        more.clicked.connect(self.show_menu)
        header_layout.addWidget(more)
        outer.addWidget(self.header)

        self.body = QFrame()
        self.body.setObjectName("fieldBody")
        self.body.setSizePolicy(QSizePolicy.Policy.Preferred,
                                QSizePolicy.Policy.Expanding if self.kind not in GROUPS
                                else QSizePolicy.Policy.Minimum)
        body_layout = QVBoxLayout(self.body)
        body_layout.setContentsMargins(8, 7, 8, 7)
        body_layout.setSpacing(5)
        outer.addWidget(self.body)
        if self.kind in GROUPS:
            self.children_layout = FlowLayout(spacing=7)
            body_layout.addLayout(self.children_layout)
            children = list(getattr(field, "children", []) or [])
            if not children:
                hint = QLabel("Drop a block here\nor use + Add child")
                hint.setObjectName("emptyDropHint")
                hint.setAlignment(Qt.AlignmentFlag.AlignCenter)
                hint.setMinimumHeight(54)
                colors = canvas_colors()
                hint.setStyleSheet(
                    f"color:{colors['packet_meta']};border:1px dashed {colors['packet_line']};"
                    "border-radius:4px;padding:8px;background:transparent")
                _transparent(hint)
                body_layout.addWidget(hint)
                self.empty_hint = hint
            else:
                self.empty_hint = None
            rows = canvas.rows_by_id
            for child in children:
                block = FieldBlock(canvas, child, rows.get(str(child.id)), depth + 1,
                                   alternative=self.kind == "CHOICE")
                self.children_layout.addWidget(block)
                canvas.blocks[str(child.id)] = block
        else:
            self.children_layout = None
            self.empty_hint = None
            meta = QHBoxLayout()
            meta.setSpacing(5)
            encoding = str((getattr(field, "properties", {}) or {}).get("encoding", "") or "uPER")
            badge = QLabel(encoding)
            badge.setObjectName("badge")
            badge.setProperty("class", "badge")
            badge.setStyleSheet("font-size:10px;padding:2px 6px")
            _transparent(badge)
            meta.addWidget(badge)
            if row:
                bits = self._bits_text(row)
                if bits:
                    label = QLabel(bits)
                    label.setStyleSheet(
                        f"color:{canvas_colors()['packet_meta']};font-size:10px;"
                        "background:transparent;border:none")
                    _transparent(label)
                    meta.addWidget(label)
            meta.addStretch(1)
            body_layout.addLayout(meta)
            details = []
            if row and row.get("offset") not in (None, ""):
                details.append(f"offset {row['offset']}")
            constraint = row.get("constraint", "") if row else ""
            if constraint:
                details.append(str(constraint))
            reference = str(getattr(field, "reference_name", "") or "")
            if reference:
                target = f" ({self.reference_kind})" if self.reference_kind else ""
                details.append(f"→ {reference}{target}")
            constraints = self._constraint_text(row)
            if constraints:
                details.append(constraints)
            if details:
                label = QLabel(" · ".join(details))
                label.setWordWrap(True)
                label.setStyleSheet(
                    f"color:{canvas_colors()['packet_meta']};font-size:10px;"
                    "background:transparent;border:none")
                _transparent(label)
                body_layout.addWidget(label)
        flags = []
        if getattr(field, "optional", False):
            flags.append("OPTIONAL")
        if getattr(field, "acn_only", False) or self.kind.startswith("ACN_"):
            flags.append("ACN ONLY")
        if self.kind == "SEQUENCE_OF":
            flags.append(self._sequence_of_size_text())
        present = (getattr(field, "properties", {}) or {}).get("present_when", "")
        if present:
            flags.append(f"WHEN {present}")
        if flags:
            footer = QLabel("  ·  ".join(flags))
            # ICD "packetMeta": small italic line under the cell, muted not amber.
            footer.setStyleSheet(
                f"color:{canvas_colors()['packet_meta']};font-size:9px;font-style:italic;"
                "font-weight:600;letter-spacing:.3px;padding:0 9px 6px;background:transparent;border:none")
            _transparent(footer)
            outer.addWidget(footer)
        # Raised above nested headers/children, but transparent to mouse and
        # drag events so it never changes the actual drop target.
        self.drop_indicator = QFrame(self)
        self.drop_indicator.setObjectName("dropIndicator")
        self.drop_indicator.setAttribute(Qt.WidgetAttribute.WA_TransparentForMouseEvents, True)
        self.drop_indicator.hide()
        self.body.setVisible(not self.collapsed)
        self.set_selected(canvas.selected_id == self.field_id)

    def hasHeightForWidth(self):
        return self.children_layout is not None

    def heightForWidth(self, width):
        layout = self.children_layout
        if layout is None:
            return self.sizeHint().height()
        # QFrame does not forward heightForWidth from its layout, so the group
        # card would otherwise keep a collapsed (one-line) body height.
        margins = self.layout().contentsMargins()
        inner = max(0, width - margins.left() - margins.right())
        base = super().sizeHint().height() - self.layout().sizeHint().height()
        return base + self.layout().heightForWidth(inner) + \
            margins.top() + margins.bottom()

    def sizeHint(self):
        layout = self.children_layout
        hint = super().sizeHint()
        if layout is not None:
            hint.setHeight(self.heightForWidth(self.width() if self.isVisible() else 400))
        return hint

    @property
    def display_kind(self):
        if self.kind == "REFERENCE" and self.reference_kind:
            return f"{self.reference_kind.replace('_', ' ')} REF"
        return self.kind.replace("_", " ")

    def _resolve_reference_kind(self):
        if self.kind != "REFERENCE":
            return ""
        project = getattr(self.canvas, "project", None)
        definition = getattr(self.canvas, "definition", None)
        reference = str(getattr(self.field, "reference_name", "") or "")
        if project is None or not reference:
            return ""
        owner = project.module_for_type(definition) if definition is not None else None
        try:
            resolved = project.resolve_reference(reference, owner)
        except (AttributeError, TypeError):
            resolved = None
        return resolved[1].root.kind if resolved is not None else ""

    def _sequence_of_size_text(self):
        """Show the ASN.1 SIZE constraint, plus a distinct ACN determinant.

        The ASN.1 SIZE always leads ("SIZE 4", "SIZE 0..4"), so the count that
        produces the bit estimate is recognisable.  ACN length information
        follows only when it differs from that constraint: an external or
        determinant field is reported by its name ("ACN ·payloadLength"), never
        as a redundant "size …", and null-terminated/deduced are stated plainly.
        """
        props = getattr(self.field, "properties", {}) or {}
        get_min = getattr(self.field, "get_min", None)
        get_max = getattr(self.field, "get_max", None)
        low = str(get_min() if get_min else props.get("min_count", "") or "")
        high = str(get_max() if get_max else props.get("max_count", "") or "")
        mode = str(props.get("length_mode", "embedded") or "embedded")
        size = str(props.get("size", "") or props.get("fixed_size", "") or "").strip()
        external = str(props.get("external_field", "") or "").strip()
        plain_mode = mode in ("null_terminated", "deduced") or size in ("null-terminated", "deduced")

        parts = ["REPEAT"]
        if low or high:
            parts.append(f"SIZE {low}" if low == high and low
                         else f"SIZE {low or 'MIN'}..{high or 'MAX'}")
        if mode == "null_terminated" or size == "null-terminated":
            parts.append("null-terminated")
            return " · ".join(parts)
        if mode == "deduced" or size == "deduced":
            parts.append("deduced")
            return " · ".join(parts)
        # An ACN determinant only adds information when it is a separate field
        # or an expression; a bare number just repeats the ASN.1 SIZE above.
        determinant = external if mode == "external" else ""
        if not determinant and external and size == external:
            determinant = external  # legacy projects stored it in ``size`` only
        if not determinant and size and not plain_mode and size not in (low, high):
            determinant = size
        if determinant:
            parts.append(f"ACN ·{determinant}")
        return " · ".join(parts)

    def _open_reference(self):
        if self.reference_kind in {"SEQUENCE", "CHOICE"}:
            canvas = self.canvas
            field_id = self.field_id
            # Do not rebuild/delete this block during its own double-click event.
            QTimer.singleShot(0, lambda: canvas.reference_open_requested.emit(field_id))

    def _constraint_text(self, row):
        """ASN.1 constraint summary for the meta line.

        Sized kinds already prove their size with the bit count next to it, so
        the size is stated once and ACN determinants/null-termination are not
        repeated here (they belong to the footer).
        """
        props = getattr(self.field, "properties", {}) or {}
        mode = str(props.get("length_mode", "embedded") or "embedded")
        size = str(props.get("size", "") or "").strip()
        external = str(props.get("external_field", "") or "").strip()
        if self.kind in ("SEQUENCE_OF", "OCTET_STRING", "BIT_STRING", "IA5String",
                         "NumericString", "ACN_STRING"):
            if mode in ("external", "deduced", "null_terminated") or size in ("null-terminated", "deduced"):
                return ""  # shown in the footer, not as "size …"
            return f"size {size}" if size else ""
        if self.kind in ("INTEGER", "ACN_INTEGER"):
            return f"size {size} bit" if size.isdigit() else (f"size {size}" if size else "")
        return ""

    @staticmethod
    def _bits_text(row):
        low, high = row.get("min_bits", ""), row.get("max_bits", "")
        if low in (None, "") and high in (None, ""):
            return ""
        return f"{low} bit" if str(low) == str(high) else f"{low}–{high} bits"

    def set_selected(self, selected):
        self.setProperty("selected", bool(selected))
        self.setStyleSheet(self.styleSheet())  # retain kind-specific header inline QSS
        # Dynamic properties need an explicit polish after a rebuild/selection.
        self.style().unpolish(self)
        self.style().polish(self)
        for child in self.findChildren(FieldBlock):
            child.setProperty("selected", child.field_id == self.canvas.selected_id)
            child.style().unpolish(child)
            child.style().polish(child)

    def toggle_collapsed(self):
        self.collapsed = not self.collapsed
        if self.collapsed:
            self.canvas.collapsed.add(self.field_id)
        else:
            self.canvas.collapsed.discard(self.field_id)
        self.body.setVisible(not self.collapsed)
        self.collapse_button.setIcon(icon("expand" if self.collapsed else "collapse", 13, "#9AA8BC"))
        self.canvas.content.adjustSize()

    def show_menu(self):
        # QToolButton.clicked is emitted during mouse release.  Defer the nested
        # menu event loop until that delivery has finished, and keep the menu
        # under the stable canvas rather than a replaceable FieldBlock.
        canvas = self.canvas
        field_id = self.field_id
        canvas.field_selected.emit(field_id)
        menu = QMenu(canvas)
        actions = [
            ("Add child…", "add", self.kind in GROUPS),
            ("Move up", "up", not self.root),
            ("Move down", "down", not self.root),
            ("Indent", "indent", not self.root),
            ("Outdent", "outdent", not self.root),
            ("Duplicate", "duplicate", not self.root),
            ("Delete", "delete", not self.root),
        ]
        for text, action, enabled in actions:
            item = menu.addAction(icon(action if action in {"up", "down", "left", "right", "duplicate", "delete", "add"} else "more", 15), text)
            item.setEnabled(enabled)
            item.triggered.connect(
                lambda _checked=False, a=action, fid=field_id:
                canvas.action_requested.emit(a, {"field_id": fid})
            )
        QTimer.singleShot(0, lambda: menu.exec(QCursor.pos()))

    def eventFilter(self, watched, event):
        if watched is self.header:
            if event.type() == event.Type.MouseButtonDblClick and event.button() == Qt.MouseButton.LeftButton:
                self._open_reference()
                event.accept()
                return True
            if event.type() == event.Type.MouseButtonPress and event.button() == Qt.MouseButton.LeftButton:
                self._drag_start = event.position().toPoint()
                self.canvas.field_selected.emit(self.field_id)
                event.accept()
                # Do not let an ignored QFrame press propagate to parent blocks.
                return True
            if (event.type() == event.Type.MouseMove
                    and event.buttons() & Qt.MouseButton.LeftButton
                    and not self.root and not self.canvas._drag_in_progress):
                if (event.position().toPoint() - self._drag_start).manhattanLength() > 8:
                    self._start_drag()
                    return True
        return super().eventFilter(watched, event)

    def mouseDoubleClickEvent(self, event):
        if event.button() == Qt.MouseButton.LeftButton:
            self._open_reference()
            event.accept()
            return
        super().mouseDoubleClickEvent(event)

    def mousePressEvent(self, event):
        if event.button() == Qt.MouseButton.LeftButton:
            self._drag_start = event.position().toPoint()
            self.canvas.field_selected.emit(self.field_id)
            event.accept()
            return
        super().mousePressEvent(event)

    def mouseMoveEvent(self, event):
        if (event.buttons() & Qt.MouseButton.LeftButton and not self.root
                and not self.canvas._drag_in_progress):
            if (event.position().toPoint() - self._drag_start).manhattanLength() > 8:
                self._start_drag()
                return
        super().mouseMoveEvent(event)

    def _start_drag(self):
        canvas = self.canvas
        if canvas._drag_in_progress:
            return
        canvas._drag_in_progress = True
        field_id = self.field_id
        field_name = self.field.name
        pixmap = self.grab()
        mime = QMimeData()
        mime.setData(FIELD_MIME, field_id.encode("utf-8"))
        mime.setText(field_name)
        # Keep the drag object and state on the stable canvas.  Drops are
        # emitted only after exec() and the initiating mouse event have returned,
        # so this method never dereferences a potentially rebuilt FieldBlock.
        drag = QDrag(canvas)
        drag.setMimeData(mime)
        drag.setPixmap(pixmap)
        try:
            drag.exec(Qt.DropAction.MoveAction)
        finally:
            # Do not rebuild FieldBlocks inside QDrag's nested event loop or
            # inside the mouseMoveEvent that started this drag.
            canvas.complete_drag()

    def drop_mode_at(self, position):
        """Return (before/after/inside, indicator edge) for a local position."""
        point = position.toPoint() if hasattr(position, "toPoint") else position
        if self.root:
            return "inside", "inside"
        x, y = point.x(), point.y()
        width, height = max(1, self.width()), max(1, self.height())
        # A container's header is an explicit, easy-to-hit nested drop zone.
        if self.kind in GROUPS and self.header.geometry().contains(point):
            if x < width * 0.20:
                return "before", "left"
            if x > width * 0.80:
                return "after", "right"
            return "inside", "inside"
        distances = {
            "left": x / width,
            "right": (width - x) / width,
            "top": y / height,
            "bottom": (height - y) / height,
        }
        edge = min(distances, key=distances.get)
        if distances[edge] <= 0.22:
            return ("before" if edge in ("left", "top") else "after"), edge
        if self.kind in GROUPS:
            return "inside", "inside"
        # Scalar cards cannot contain children; their center still reorders.
        return ("before", "left") if x < width / 2 else ("after", "right")

    def set_drop_indicator(self, mode, edge):
        self._drop_mode, self._drop_edge = mode, edge
        indicator = self.drop_indicator
        if mode == "inside":
            indicator.setStyleSheet(
                "background:rgba(85,214,232,22);border:2px solid #55D6E8;"
                "border-radius:8px;"
            )
        else:
            indicator.setStyleSheet("background:#55D6E8;border:none;border-radius:2px;")
        self._position_drop_indicator()
        indicator.show()
        indicator.raise_()

    def _position_drop_indicator(self):
        if self._drop_mode is None:
            return
        rect = self.rect()
        indicator = self.drop_indicator
        if self._drop_mode == "inside":
            indicator.setGeometry(rect.adjusted(1, 1, -1, -1))
        elif self._drop_edge == "left":
            indicator.setGeometry(1, 5, 4, max(1, rect.height() - 10))
        elif self._drop_edge == "right":
            indicator.setGeometry(rect.width() - 5, 5, 4, max(1, rect.height() - 10))
        elif self._drop_edge == "top":
            indicator.setGeometry(5, 1, max(1, rect.width() - 10), 4)
        else:
            indicator.setGeometry(5, rect.height() - 5, max(1, rect.width() - 10), 4)

    def clear_drop_indicator(self):
        self._drop_mode = self._drop_edge = None
        self.drop_indicator.hide()

    def resizeEvent(self, event):
        super().resizeEvent(event)
        self._position_drop_indicator()

    def _update_drag(self, event):
        mode, edge = self.drop_mode_at(event.position())
        self.canvas.set_drop_indicator(self, mode, edge)
        event.acceptProposedAction()

    def dragEnterEvent(self, event):
        mime = event.mimeData()
        if mime.hasFormat(FIELD_MIME) or mime.hasFormat(PALETTE_MIME):
            self._update_drag(event)
        else:
            event.ignore()

    def dragMoveEvent(self, event):
        self._update_drag(event)

    def dragLeaveEvent(self, event):
        self.canvas.clear_drop_indicator(self)
        super().dragLeaveEvent(event)

    def dropEvent(self, event):
        canvas = self.canvas
        field_id = self.field_id
        mode, _ = self.drop_mode_at(event.position())
        mime = event.mimeData()
        if mime.hasFormat(FIELD_MIME):
            action = "drop_field"
            payload = {
                "source_id": bytes(mime.data(FIELD_MIME)).decode("utf-8"),
                "target_id": field_id,
                "mode": mode,
            }
        elif mime.hasFormat(PALETTE_MIME):
            action = "drop_new"
            payload = {
                "kind": bytes(mime.data(PALETTE_MIME)).decode("utf-8"),
                "target_id": field_id,
                "mode": mode,
            }
        else:
            event.ignore()
            return
        event.acceptProposedAction()
        canvas.queue_drop(action, payload)


class PacketCanvas(QWidget):
    field_selected = Signal(str)
    action_requested = Signal(str, object)
    reference_open_requested = Signal(str)
    navigation_back_requested = Signal()
    zoom_changed = Signal(int)

    def __init__(self, parent=None):
        super().__init__(parent)
        self.project = None
        self.definition = None
        self.selected_id = ""
        self.blocks = {}
        self.rows_by_id = {}
        self.collapsed = set()
        self.zoom = 100
        self._drop_block = None
        self._drag_in_progress = False
        self._pending_drop = None
        outer = QVBoxLayout(self)
        outer.setContentsMargins(0, 0, 0, 0)
        outer.setSpacing(0)
        self.header = QFrame()
        self.header.setObjectName("canvasHeader")
        self.header.setProperty("class", "canvasHeader")
        header_layout = QHBoxLayout(self.header)
        header_layout.setContentsMargins(16, 10, 12, 10)
        self.back_button = self._header_button("left", "Back to referring field", self.navigation_back_requested)
        self.back_button.setText("Back")
        self.back_button.setToolButtonStyle(Qt.ToolButtonStyle.ToolButtonTextBesideIcon)
        self.back_button.hide()
        header_layout.addWidget(self.back_button)
        self.title = QLabel("Packet canvas")
        self.title.setStyleSheet("font-size:16px;font-weight:700;background:transparent;border:none")
        header_layout.addWidget(self.title)
        self.subtitle = QLabel("Structured wire view")
        self.subtitle.setObjectName("muted")
        self.subtitle.setProperty("class", "muted")
        header_layout.addWidget(self.subtitle)
        header_layout.addStretch(1)
        self.stats = QLabel("—")
        self.stats.setObjectName("badge")
        self.stats.setProperty("class", "badge")
        header_layout.addWidget(self.stats)
        self.zoom_out = self._header_button("minus", "Zoom out", lambda: self.set_zoom(self.zoom - 10))
        self.zoom_label = QLabel("100%")
        self.zoom_label.setMinimumWidth(42)
        self.zoom_label.setAlignment(Qt.AlignmentFlag.AlignCenter)
        self.zoom_in = self._header_button("plus", "Zoom in", lambda: self.set_zoom(self.zoom + 10))
        header_layout.addWidget(self.zoom_out)
        header_layout.addWidget(self.zoom_label)
        header_layout.addWidget(self.zoom_in)
        outer.addWidget(self.header)
        self.tool_header = QFrame()
        tool_layout = QHBoxLayout(self.tool_header)
        tool_layout.setContentsMargins(12, 5, 12, 5)
        tool_layout.setSpacing(4)
        tool_layout.addWidget(QLabel("SELECTED FIELD"))
        self.tool_buttons = {}
        for action, name, text in (("add", "add", "Add child"), ("up", "up", "Up"),
                                   ("down", "down", "Down"), ("outdent", "left", "Outdent"),
                                   ("indent", "right", "Indent"), ("duplicate", "duplicate", "Duplicate"),
                                   ("delete", "delete", "Delete")):
            button = QToolButton()
            button.setIcon(icon(name, 16))
            button.setText(text)
            button.setToolButtonStyle(Qt.ToolButtonStyle.ToolButtonTextBesideIcon)
            button.setToolTip(f"{text} (selection)")
            button.clicked.connect(lambda _checked=False, a=action: self.action_requested.emit(a, {"field_id": self.selected_id}))
            tool_layout.addWidget(button)
            self.tool_buttons[action] = button
        tool_layout.addStretch(1)
        hint = QLabel("Drop on edges to insert · container center/header to nest · Delete / Ctrl+D")
        hint.setObjectName("muted")
        hint.setProperty("class", "muted")
        # Transient drag text must not change the toolbar's minimum width or
        # ask the main window to grow.  Keep a stable footprint and elide only
        # the visible label when space is tight.
        hint.setMinimumWidth(330)
        hint.setMaximumWidth(330)
        hint.setSizePolicy(QSizePolicy.Policy.Fixed, QSizePolicy.Policy.Fixed)
        hint.setAlignment(Qt.AlignmentFlag.AlignRight | Qt.AlignmentFlag.AlignVCenter)
        self.hint = hint
        self._hint_full_text = hint.text()
        tool_layout.addWidget(hint, 0, Qt.AlignmentFlag.AlignRight)
        outer.addWidget(self.tool_header)
        self.scroll = QScrollArea()
        self.scroll.setWidgetResizable(True)
        self.scroll.setFrameShape(QFrame.Shape.NoFrame)
        self.scroll.setAcceptDrops(True)
        self.content = QWidget()
        self.content.setObjectName("canvasContent")
        self.content.setAcceptDrops(True)
        self.content_layout = QVBoxLayout(self.content)
        self.content_layout.setContentsMargins(18, 18, 18, 28)
        self.content_layout.setSpacing(12)
        self.scroll.setWidget(self.content)
        outer.addWidget(self.scroll, 1)
        self.content.installEventFilter(self)
        self.empty = QLabel("Select a named type or create one to begin.\nDrag building blocks from the left palette into a Sequence.")
        self.empty.setAlignment(Qt.AlignmentFlag.AlignCenter)
        self.empty.setStyleSheet(
            f"color:{canvas_colors()['packet_meta']};font-size:15px;padding:60px;"
            "background:transparent;border:none")
        self.content_layout.addWidget(self.empty)
        self.content_layout.addStretch(1)

    def queue_drop(self, action, payload):
        """Queue a drop without destroying widgets during Qt event delivery."""
        self.clear_drop_indicator()
        if self._drag_in_progress:
            # complete_drag() emits this after QDrag.exec() has returned.
            self._pending_drop = (action, payload)
        else:
            # Palette drags and synthetic/external drops have no FieldBlock
            # drag loop to finish, so defer until the current event returns.
            QTimer.singleShot(
                0, lambda: self.action_requested.emit(action, payload)
            )

    def complete_drag(self):
        self._drag_in_progress = False
        self.clear_drop_indicator()
        pending, self._pending_drop = self._pending_drop, None
        if pending is not None:
            action, payload = pending
            QTimer.singleShot(
                0, lambda: self.action_requested.emit(action, payload)
            )

    def set_drop_indicator(self, block, mode, edge):
        if self._drop_block is not None and self._drop_block is not block:
            self.clear_drop_indicator(self._drop_block)
        self._drop_block = block
        block.set_drop_indicator(mode, edge)
        self._set_hint_text(f"Drop {mode} {block.field.name or block.kind}", active=True)

    def clear_drop_indicator(self, block=None):
        if block is None:
            block = self._drop_block
        if block is not None:
            block.clear_drop_indicator()
        if block is self._drop_block or self._drop_block is None:
            self._drop_block = None
            self._set_hint_text(self._hint_full_text, active=False)

    def _set_hint_text(self, text, active=False):
        self._hint_current_text = str(text)
        metrics = self.hint.fontMetrics()
        self.hint.setText(metrics.elidedText(
            self._hint_current_text, Qt.TextElideMode.ElideMiddle, self.hint.width()
        ))
        self.hint.setToolTip(self._hint_current_text)
        self.hint.setStyleSheet(
            "color:#55D6E8;background:transparent;border:none" if active else ""
        )

    def resizeEvent(self, event):
        super().resizeEvent(event)
        if hasattr(self, "hint"):
            self._set_hint_text(
                getattr(self, "_hint_current_text", self._hint_full_text),
                self._drop_block is not None,
            )

    def _header_button(self, name, tooltip, callback):
        button = QToolButton()
        button.setIcon(icon(name, 15))
        button.setToolTip(tooltip)
        button.clicked.connect(callback)
        return button

    def set_reference_back_available(self, available, tooltip="Back to referring field"):
        self.back_button.setVisible(bool(available))
        self.back_button.setToolTip(str(tooltip))

    def set_document(self, project, definition, selected_id="", rows=None, totals=None):
        self.project = project
        self.definition = definition
        self.selected_id = selected_id or (str(definition.root.id) if definition is not None else "")
        self.blocks = {}
        self.rows_by_id = {str(row.get("field_id")): row for row in (rows or []) if isinstance(row, dict)}
        self.clear_drop_indicator()
        _clear(self.content_layout)
        self._layout_passes = 0
        self.empty = None
        if definition is None:
            self.title.setText("Packet canvas")
            self.subtitle.setText("No type selected")
            self.stats.setText("—")
            self.empty = QLabel("Select a named type or create one to begin.\nDrag building blocks from the left palette into a Sequence.")
            self.empty.setAlignment(Qt.AlignmentFlag.AlignCenter)
            self.empty.setStyleSheet(
                f"color:{canvas_colors()['packet_meta']};font-size:15px;padding:60px;"
                "background:transparent;border:none")
            self.content_layout.addWidget(self.empty)
            self.content_layout.addStretch(1)
            return
        root = definition.root
        if root.kind == "RAW":
            self.title.setText(str(definition.name))
            self.subtitle.setText("Advanced compiler-backed assignment · raw ASN.1 / ACN editor")
            self.stats.setText("Layout determined by asn1scc")
            panel = QFrame()
            panel.setObjectName("card")
            panel.setProperty("class", "card")
            layout = QVBoxLayout(panel)
            layout.addWidget(QLabel("This assignment has no structured packet-block representation. Its original compiler-backed source is preserved."))
            editor = QPlainTextEdit(definition.raw_asn1 or definition.raw_acn)
            editor.setReadOnly(True)
            editor.setMinimumHeight(240)
            layout.addWidget(editor)
            hint = QLabel("Use Tools → Edit Raw ASN.1 / ACN Module… to change it.")
            hint.setWordWrap(True)
            layout.addWidget(hint)
            self.content_layout.addWidget(panel)
            self.content_layout.addStretch(1)
            self.blocks = {}
            self._update_tools()
            return
        self.title.setText(str(definition.name))
        self.subtitle.setText(f"{root.kind.replace('_', ' ')} · {len(list(root.walk())) - 1} fields" + (" · PDU" if definition.pdu else ""))
        totals = totals or {}
        low, high = totals.get("min_bits", 0), totals.get("max_bits", 0)
        self.stats.setText(f"≈ {low}–{high} bits  ·  {self._bytes(low)}–{self._bytes(high)} bytes")
        block = FieldBlock(self, root, self.rows_by_id.get(str(root.id)), root=True)
        self.blocks[str(root.id)] = block
        self.content_layout.addWidget(block)
        self.content_layout.addStretch(1)
        # A fixed cell height is an absolute size: lay the cards out before
        # measuring, otherwise their sizeHint() silently falls back to the
        # labels' minimum and the uniform heights are computed twice.
        self.set_zoom(self.zoom)
        self._align_rows()
        self._settle_layout()
        self._update_tools()

    def _align_rows(self):
        """Give every cell of a flow row the same outer height.

        ICD draws its compact cells as a grid; a row whose cards float at their
        own natural heights reads as ragged.  Each row is set to its tallest
        card and the cards receive that height, so scalar bodies (expanding)
        fill the row while group headers stay at the top, where drops are
        computed.
        """
        for container in [None, *self.blocks.values()]:
            layout = self.content_layout if container is None else getattr(container, "children_layout", None)
            if layout is None:
                continue
            row: list[FieldBlock] = []
            row_top = None
            for index in range(layout.count() + 1):
                item = layout.itemAt(index) if index < layout.count() else None
                widget = item.widget() if item is not None else None
                if not isinstance(widget, FieldBlock):
                    self._even_row(row)
                    row, row_top = [], None
                    continue
                top = widget.geometry().top()
                if row and row_top is not None and abs(top - row_top) > 1:
                    self._even_row(row)
                    row, row_top = [], top
                if row_top is None:
                    row_top = top
                row.append(widget)

    def _settle_layout(self):
        """Force the nested flow layouts through their first pass.

        Setting a card's height makes Qt clamp its size hint, and a group's
        body only takes its wrapped height after its flow has laid out once.
        Left alone, the root would be painted at a collapsed height and grow
        over the next frames; activating the layouts here settles it first.
        """
        if self._layout_passes >= 2:
            return  # the guard keeps a pathological tree from looping forever
        self._layout_passes += 1
        self.content.adjustSize()
        self.content_layout.activate()
        for block in sorted(self.blocks.values(), key=lambda b: -b.depth):
            if block.children_layout is not None and not block.collapsed:
                block.layout().activate()
        self.content.adjustSize()
        self.content_layout.activate()

    def showEvent(self, event):
        # Heights are only final once the canvas has a real size; remember the
        # requested selection so the rows can be evened out again afterwards.
        super().showEvent(event)
        QTimer.singleShot(0, self._ensure_even_rows)

    def resizeEvent(self, event):
        super().resizeEvent(event)
        QTimer.singleShot(0, self._ensure_even_rows)

    def _ensure_even_rows(self):
        """Re-even rows after a size change (hidden cards report minimums)."""
        if not self.blocks or getattr(self, "_evening", False):
            return
        self._evening = True
        try:
            self._align_rows()
        finally:
            self._evening = False

    @staticmethod
    def _natural_height(block: FieldBlock) -> int:
        """Preferred height ignoring any previously imposed fixed height.

        sizeHint() is clamped by maximumHeight(), so measuring an already-evened
        row would feed the previous row height back in; unlock first.
        """
        if block.maximumHeight() != 16777215:  # QWIDGETSIZE_MAX
            block.setMaximumHeight(16777215)
            block.setMinimumHeight(0)
        return block.sizeHint().height()

    @classmethod
    def _even_row(cls, row: list[FieldBlock]):
        if len(row) < 2:
            return
        heights = [cls._natural_height(widget) for widget in row]
        tallest = max(heights)
        for widget, natural in zip(row, heights):
            if widget.height() != natural or widget.minimumHeight() != natural:
                widget.setFixedHeight(tallest)

    @staticmethod
    def _bytes(bits):
        try:
            value = float(bits) / 8.0
            return str(int(value)) if value.is_integer() else f"{value:.1f}"
        except (TypeError, ValueError):
            return "?"

    def set_selected(self, field_id):
        self.selected_id = str(field_id or "")
        for block in self.blocks.values():
            block.setProperty("selected", block.field_id == self.selected_id)
            block.style().unpolish(block)
            block.style().polish(block)
        self._update_tools()

    def _update_tools(self):
        block = self.blocks.get(self.selected_id)
        for action, button in self.tool_buttons.items():
            button.setEnabled(block is not None and (action == "add" and block.kind in GROUPS or action != "add" and not block.root))

    def set_zoom(self, value):
        self.zoom = max(70, min(140, int(value)))
        self.zoom_label.setText(f"{self.zoom}%")
        size = max(9, round(13 * self.zoom / 100))
        self.content.setStyleSheet(f"QLabel,QPushButton,QToolButton {{ font-size:{size}px; }}")
        self.content.setMinimumWidth(int(620 * self.zoom / 100))
        self.zoom_changed.emit(self.zoom)

    def eventFilter(self, watched, event):
        if watched is self.content:
            if event.type() == event.Type.DragEnter:
                if event.mimeData().hasFormat(FIELD_MIME) or event.mimeData().hasFormat(PALETTE_MIME):
                    event.acceptProposedAction()
                    return True
            elif event.type() == event.Type.DragMove:
                if event.mimeData().hasFormat(FIELD_MIME) or event.mimeData().hasFormat(PALETTE_MIME):
                    event.acceptProposedAction()
                    return True
            elif event.type() == event.Type.DragLeave:
                self.clear_drop_indicator()
            elif event.type() == event.Type.Drop:
                mime = event.mimeData()
                target = str(self.definition.root.id) if self.definition is not None else ""
                if mime.hasFormat(FIELD_MIME):
                    action = "drop_field"
                    payload = {
                        "source_id": bytes(mime.data(FIELD_MIME)).decode(),
                        "target_id": target, "mode": "inside",
                    }
                elif mime.hasFormat(PALETTE_MIME):
                    action = "drop_new"
                    payload = {
                        "kind": bytes(mime.data(PALETTE_MIME)).decode(),
                        "target_id": target, "mode": "inside",
                    }
                else:
                    event.ignore()
                    return True
                event.acceptProposedAction()
                self.queue_drop(action, payload)
                return True
        return super().eventFilter(watched, event)


__all__ = ["PacketCanvas", "FieldBlock", "FIELD_MIME", "GROUPS"]
