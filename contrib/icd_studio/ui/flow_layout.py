# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""A small height-for-width flow layout used by the packet canvas."""
from PySide6.QtCore import QPoint, QRect, QSize, Qt
from PySide6.QtWidgets import QLayout


class FlowLayout(QLayout):
    def __init__(self, parent=None, margin=0, spacing=8):
        super().__init__(parent)
        self._items = []
        self._spacing = spacing
        self.setContentsMargins(margin, margin, margin, margin)

    def addItem(self, item):
        self._items.append(item)

    def count(self):
        return len(self._items)

    def itemAt(self, index):
        return self._items[index] if 0 <= index < len(self._items) else None

    def takeAt(self, index):
        return self._items.pop(index) if 0 <= index < len(self._items) else None

    def expandingDirections(self):
        return Qt.Orientation(0)

    def hasHeightForWidth(self):
        return True

    def heightForWidth(self, width):
        margins = self.contentsMargins()
        inner = max(0, width - margins.left() - margins.right())
        return self._flow_height(inner) + margins.top() + margins.bottom()

    def setGeometry(self, rect):
        super().setGeometry(rect)
        self._do_layout(rect, True)

    def sizeHint(self):
        # Natural height of the currently visible children.  Hidden children
        # (a collapsed group) must not reserve space, or the group's body
        # would keep its expanded height after collapsing.
        height = self._line_height()
        margins = self.contentsMargins()
        return QSize(0, height + margins.top() + margins.bottom())

    def minimumSize(self):
        size = QSize()
        for item in self._items:
            if not self._is_visible(item):
                continue
            size = size.expandedTo(item.minimumSize())
        margins = self.contentsMargins()
        size += QSize(margins.left() + margins.right(), margins.top() + margins.bottom())
        return size

    def _is_visible(self, item):
        widget = item.widget()
        return widget is None or widget.isVisible()

    def _line_height(self):
        heights = [item.sizeHint().height() for item in self._items if self._is_visible(item)]
        return max(heights) if heights else 0

    def _flow_height(self, width):
        """Height of the wrapped rows for an inner width (no margins).

        Offsets mirror ``_do_layout`` exactly, so a flow that fits on one line
        reports one line of height rather than the height of a full row.
        """
        x, line, top, bottom = 0.0, 0.0, 0.0, 0.0
        for item in self._items:
            if not self._is_visible(item):
                continue
            hint = item.sizeHint()
            if x + hint.width() > width and line > 0:
                x = 0
                top += line + self._spacing
                line = 0
            x += hint.width() + self._spacing
            bottom = max(bottom, hint.height())
            line = max(line, hint.height())
        return top + bottom

    def _do_layout(self, rect, apply):
        margins = self.contentsMargins()
        effective = rect.adjusted(margins.left(), margins.top(), -margins.right(), -margins.bottom())
        x, y, line_height = effective.x(), effective.y(), 0
        for item in self._items:
            if not self._is_visible(item):
                continue
            hint = item.sizeHint()
            if x + hint.width() > effective.right() and line_height > 0:
                x = effective.x()
                y += line_height + self._spacing
                line_height = 0
            if apply:
                item.setGeometry(QRect(QPoint(x, y), hint))
            x += self._spacing + hint.width()
            line_height = max(line_height, hint.height())
        return y + line_height - rect.y() + margins.bottom()


__all__ = ["FlowLayout"]
