# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Second, thin left column holding the draggable building blocks.

The palette used to share the project sidebar and wrapped two buttons per line
to fit; one block per line keeps the column narrow and aligns the labels, which
reads much better next to the compact packet view.
"""
from __future__ import annotations

from PySide6.QtCore import QMimeData, QPoint, Qt, Signal
from PySide6.QtGui import QDrag
from PySide6.QtWidgets import (
    QFrame,
    QHBoxLayout,
    QLabel,
    QPushButton,
    QScrollArea,
    QSizePolicy,
    QVBoxLayout,
    QWidget,
)

try:
    from .core_adapter import PALETTE_ITEMS
    from .icons import icon
except ImportError:  # pragma: no cover - direct script imports
    from core_adapter import PALETTE_ITEMS  # type: ignore
    from icons import icon  # type: ignore

PALETTE_MIME = "application/x-asn1-editor-palette"

#: Group accents ("structure" / "wire") kept in sync with the packet view.
GROUP_ICON_COLORS = {"Scalar": "#7EA6E0", "Structure": "#C9A227", "ACN wire fields": "#3FA76B"}


class PaletteButton(QPushButton):
    """Click inserts; drag supplies a canonical model kind to a container."""

    def __init__(self, item, parent=None):
        super().__init__(parent)
        self.item = item
        self.setObjectName("paletteButton")
        self.setProperty("class", "paletteButton")
        self.setProperty("group", item.group.lower().replace(" ", "_"))
        self.setIcon(icon(item.icon, 17, GROUP_ICON_COLORS.get(item.group, "#7EA6E0")))
        self.setText(item.label)
        self.setToolTip(f"{item.tooltip}\n\nClick to add to the selected container, or drag onto a packet group.")
        self.setCursor(Qt.CursorShape.PointingHandCursor)
        self.setSizePolicy(QSizePolicy.Policy.Expanding, QSizePolicy.Policy.Fixed)
        self.setMinimumHeight(30)
        self._drag_start = QPoint()

    def mousePressEvent(self, event):
        if event.button() == Qt.MouseButton.LeftButton:
            self._drag_start = event.position().toPoint()
        super().mousePressEvent(event)

    def mouseMoveEvent(self, event):
        if not event.buttons() & Qt.MouseButton.LeftButton or \
                (event.position().toPoint() - self._drag_start).manhattanLength() < 8:
            return super().mouseMoveEvent(event)
        mime = QMimeData()
        mime.setData(PALETTE_MIME, self.item.kind.encode("utf-8"))
        mime.setText(self.item.label)
        drag = QDrag(self)
        drag.setMimeData(mime)
        drag.setPixmap(self.grab())
        drag.exec(Qt.DropAction.CopyAction)


class BuildingBlocks(QWidget):
    """Narrow palette column: one building block per row."""

    palette_activated = Signal(str)

    def __init__(self, parent=None):
        super().__init__(parent)
        self.setObjectName("buildingBlocks")
        self.setProperty("class", "buildingBlocks")
        self.setFixedWidth(168)
        outer = QVBoxLayout(self)
        outer.setContentsMargins(8, 10, 6, 8)
        outer.setSpacing(6)

        title = QLabel("BUILDING BLOCKS")
        title.setObjectName("muted")
        title.setProperty("class", "muted")
        title.setStyleSheet("font-size:10px;font-weight:700;letter-spacing:1.1px;background:transparent;border:none")
        outer.addWidget(title)
        hint = QLabel("click or drag")
        hint.setObjectName("muted")
        hint.setProperty("class", "muted")
        hint.setStyleSheet("font-size:10px;background:transparent;border:none")
        outer.addWidget(hint)

        scroll = QScrollArea()
        scroll.setWidgetResizable(True)
        scroll.setHorizontalScrollBarPolicy(Qt.ScrollBarPolicy.ScrollBarAlwaysOff)
        scroll.setFrameShape(QFrame.Shape.NoFrame)
        content = QWidget()
        content.setObjectName("paletteContent")
        self.palette_layout = QVBoxLayout(content)
        self.palette_layout.setContentsMargins(0, 0, 2, 0)
        self.palette_layout.setSpacing(3)
        self.palette_buttons: dict[str, PaletteButton] = {}
        groups: dict[str, list] = {}
        for item in PALETTE_ITEMS:
            groups.setdefault(item.group, []).append(item)
        for group, items in groups.items():
            caption = QLabel(group.upper())
            caption.setObjectName("muted")
            caption.setProperty("class", "muted")
            caption.setStyleSheet(
                "font-size:9px;font-weight:700;letter-spacing:1px;padding-top:7px;background:transparent;border:none")
            self.palette_layout.addWidget(caption)
            for item in items:
                button = PaletteButton(item)
                button.clicked.connect(
                    lambda _checked=False, kind=item.kind: self.palette_activated.emit(kind))
                self.palette_buttons[item.kind] = button
                self.palette_layout.addWidget(button)
        self.palette_layout.addStretch(1)
        scroll.setWidget(content)
        outer.addWidget(scroll, 1)

    def kinds(self) -> list[str]:
        """Model kinds in display order (palette buttons, one per line)."""
        return list(self.palette_buttons)


__all__ = ["BuildingBlocks", "PaletteButton", "PALETTE_MIME"]
