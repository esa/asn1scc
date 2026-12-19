# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Tiny, dependency-free vector icons drawn with QPainter."""

from __future__ import annotations

from PySide6.QtCore import QPointF, QRectF, Qt
from PySide6.QtGui import QColor, QFont, QIcon, QPainter, QPainterPath, QPen, QPixmap


def _path(painter: QPainter, points) -> None:
    path = QPainterPath(QPointF(*points[0]))
    for point in points[1:]:
        path.lineTo(QPointF(*point))
    painter.drawPath(path)


def _rect(painter: QPainter, box, radius: float = 2) -> None:
    painter.drawRoundedRect(QRectF(*box), radius, radius)


def _circle(painter: QPainter, x: float, y: float, radius: float, fill: bool = False) -> None:
    old = painter.brush()
    if fill:
        color = QColor(painter.pen().color())
        painter.setBrush(color)
    painter.drawEllipse(QPointF(x, y), radius, radius)
    painter.setBrush(old)


def _label(painter: QPainter, text: str, box=(2, 5, 20, 14), size: int = 8) -> None:
    font = QFont(painter.font())
    font.setPixelSize(size)
    font.setBold(True)
    painter.setFont(font)
    painter.drawText(QRectF(*box), Qt.AlignmentFlag.AlignCenter, text)


def _arrow(painter: QPainter, direction: str) -> None:
    shaft, head = {
        "up": ([(12, 19), (12, 5)], [(7, 10), (12, 5), (17, 10)]),
        "down": ([(12, 5), (12, 19)], [(7, 14), (12, 19), (17, 14)]),
        "left": ([(19, 12), (5, 12)], [(10, 7), (5, 12), (10, 17)]),
        "right": ([(5, 12), (19, 12)], [(14, 7), (19, 12), (14, 17)]),
    }[direction]
    _path(painter, shaft)
    _path(painter, head)


def _file(painter: QPainter, plus: bool = False) -> None:
    _path(painter, [(6, 3), (14, 3), (19, 8), (19, 21), (6, 21), (6, 3)])
    _path(painter, [(14, 3), (14, 8), (19, 8)])
    if plus:
        _path(painter, [(9, 13), (16, 13)])
        _path(painter, [(12.5, 9.5), (12.5, 16.5)])


def _save(painter: QPainter) -> None:
    _path(painter, [(4, 4), (17, 4), (20, 7), (20, 20), (4, 20), (4, 4)])
    _rect(painter, (7, 4, 9, 6), 1)
    _rect(painter, (7, 13, 10, 7), 1)


def _draw(painter: QPainter, name: str) -> None:
    if name == "new":
        _file(painter, True)
    elif name == "open":
        _path(painter, [(3, 7), (3, 19), (21, 19), (21, 8), (10, 8), (8, 5), (3, 5), (3, 7)])
        _path(painter, [(3, 10), (21, 10)])
    elif name in {"save", "save_as"}:
        _save(painter)
        if name == "save_as":
            _path(painter, [(13, 16), (19, 10), (21, 12), (15, 18), (12, 19), (13, 16)])
    elif name in {"export", "export_asn1", "export_acn", "export_pair", "export_html", "export_excel"}:
        if name == "export_excel":
            _rect(painter, (3, 4, 18, 16), 2)
            _path(painter, [(3, 9), (21, 9), (9, 9), (9, 20), (15, 9), (15, 20)])
            _label(painter, "X", (15, 11, 5, 7), 7)
        elif name == "export_html":
            _path(painter, [(9, 5), (3, 12), (9, 19)])
            _path(painter, [(15, 5), (21, 12), (15, 19)])
            _path(painter, [(4, 21), (20, 21)])
        else:
            _path(painter, [(4, 14), (4, 20), (20, 20), (20, 14)])
            _path(painter, [(12, 16), (12, 3), (8, 7)])
            _path(painter, [(12, 3), (16, 7)])
            if name == "export_asn1":
                _label(painter, "A", (15, 11, 7, 8), 7)
            elif name == "export_acn":
                _label(painter, "C", (15, 11, 7, 8), 7)
            elif name == "export_pair":
                _rect(painter, (2, 3, 9, 11), 1)
                _rect(painter, (13, 3, 9, 11), 1)
    elif name == "validate":
        _path(painter, [(12, 3), (20, 6), (19, 14), (16, 19), (12, 21), (8, 19), (5, 14), (4, 6), (12, 3)])
        _path(painter, [(8, 12), (11, 15), (16, 9)])
    elif name in {"undo", "redo"}:
        path = QPainterPath(QPointF(18 if name == "undo" else 6, 18))
        path.cubicTo(18 if name == "undo" else 6, 9, 5 if name == "undo" else 19, 12, 5 if name == "undo" else 19, 6)
        painter.drawPath(path)
        _path(painter, [(5, 6), (10, 6)] if name == "undo" else [(19, 6), (14, 6)])
        _path(painter, [(5, 6), (8, 10)] if name == "undo" else [(19, 6), (16, 10)])
    elif name in {"add", "remove", "plus", "minus"}:
        if name in {"add", "remove"}:
            _circle(painter, 12, 12, 9)
        _path(painter, [(6, 12), (18, 12)])
        if name in {"add", "plus"}:
            _path(painter, [(12, 6), (12, 18)])
    elif name == "duplicate":
        _rect(painter, (3, 3, 12, 14), 2)
        _rect(painter, (7, 7, 12, 14), 2)
        _circle(painter, 18, 18, 5)
        _path(painter, [(15, 18), (21, 18)])
        _path(painter, [(18, 15), (18, 21)])
    elif name == "delete":
        _path(painter, [(5, 7), (19, 7), (18, 21), (6, 21), (5, 7)])
        _path(painter, [(3, 7), (21, 7)])
        _path(painter, [(9, 7), (9, 4), (15, 4), (15, 7)])
        _path(painter, [(10, 11), (10, 17), (14, 17), (14, 11)])
    elif name in {"up", "down", "left", "right"}:
        _arrow(painter, name)
    elif name == "search":
        _circle(painter, 10, 10, 6)
        _path(painter, [(15, 15), (21, 21)])
    elif name in {"collapse", "expand"}:
        if name == "collapse":
            _path(painter, [(4, 9), (9, 9), (9, 4)])
            _path(painter, [(20, 15), (15, 15), (15, 20)])
            _path(painter, [(9, 9), (4, 4), (15, 15), (20, 20)])
        else:
            _path(painter, [(4, 4), (10, 4), (10, 10), (4, 10), (4, 4)])
            _path(painter, [(20, 20), (14, 20), (14, 14), (20, 14), (20, 20)])
            _path(painter, [(10, 10), (15, 5), (14, 14), (19, 19)])
    elif name == "settings":
        _circle(painter, 12, 12, 4)
        _circle(painter, 12, 12, 8)
        for x1, y1, x2, y2 in [(12, 1, 12, 4), (12, 20, 12, 23), (1, 12, 4, 12), (20, 12, 23, 12), (4, 4, 6, 6), (18, 18, 20, 20), (4, 20, 6, 18), (18, 6, 20, 4)]:
            _path(painter, [(x1, y1), (x2, y2)])
    elif name == "copy":
        _rect(painter, (7, 3, 13, 15), 2)
        _rect(painter, (4, 7, 13, 14), 2)
    elif name == "code":
        _path(painter, [(9, 6), (3, 12), (9, 18)])
        _path(painter, [(15, 6), (21, 12), (15, 18)])
        _path(painter, [(14, 4), (10, 20)])
    elif name == "diagnostics":
        _rect(painter, (3, 3, 18, 18), 4)
        _path(painter, [(5, 13), (9, 13), (11, 7), (14, 17), (16, 13), (19, 13)])
    elif name == "layout":
        _rect(painter, (3, 3, 18, 18), 2)
        _path(painter, [(12, 3), (12, 21), (3, 12), (21, 12)])
    elif name == "sun":
        _circle(painter, 12, 12, 4)
        for line in [(12, 2, 12, 5), (12, 19, 12, 22), (2, 12, 5, 12), (19, 12, 22, 12), (5, 5, 7, 7), (17, 17, 19, 19), (5, 19, 7, 17), (17, 7, 19, 5)]:
            _path(painter, [(line[0], line[1]), (line[2], line[3])])
    elif name == "moon":
        path = QPainterPath(QPointF(15, 3))
        path.cubicTo(7, 4, 5, 15, 12, 20)
        path.cubicTo(16, 23, 20, 20, 21, 18)
        path.cubicTo(13, 20, 8, 10, 15, 3)
        painter.drawPath(path)
    elif name == "folder":
        _path(painter, [(3, 6), (9, 6), (11, 9), (21, 9), (19, 20), (3, 20), (3, 6)])
    elif name == "file":
        _file(painter)
    elif name == "sequence":
        for y in (5, 12, 19):
            _rect(painter, (3, y - 2, 4, 4), 1)
            _path(painter, [(10, y), (21, y)])
    elif name == "choice":
        _path(painter, [(12, 3), (12, 8), (5, 8), (5, 13)])
        _path(painter, [(12, 8), (19, 8), (19, 13)])
        _path(painter, [(12, 3), (15, 6), (12, 9), (9, 6), (12, 3)])
        _rect(painter, (2, 14, 6, 6), 1)
        _rect(painter, (16, 14, 6, 6), 1)
    elif name in {"module", "import"}:
        _rect(painter, (3, 3, 18, 18), 3)
        _path(painter, [(3, 8), (21, 8)])
        if name == "import":
            _path(painter, [(7, 16), (17, 16), (13, 12)])
            _path(painter, [(17, 16), (13, 20)])
        else:
            _label(painter, "M", (6, 10, 12, 9), 8)
    elif name == "reference":
        _rect(painter, (3, 4, 10, 10), 2)
        _rect(painter, (11, 11, 10, 9), 2)
        _path(painter, [(8, 16), (8, 19), (16, 19), (16, 14)])
        _path(painter, [(13, 17), (16, 20), (19, 17)])
    elif name == "integer":
        _label(painter, "123", size=8)
    elif name == "boolean":
        _rect(painter, (2, 7, 20, 10), 5)
        _circle(painter, 16, 12, 3, True)
    elif name == "string":
        _label(painter, "Aa", size=11)
    elif name == "real":
        _label(painter, "1.5", size=9)
    elif name == "enum":
        for y in (6, 12, 18):
            _path(painter, [(3, y), (5, y + 2), (8, y - 2)])
            _path(painter, [(11, y), (21, y)])
    elif name == "null":
        _circle(painter, 12, 12, 9)
        _path(painter, [(6, 18), (18, 6)])
    elif name == "octet":
        for y in (6, 15):
            for x in (4, 10, 16, 22):
                _rect(painter, (x - 2, y - 2, 4, 4), 0.5)
    elif name == "bit":
        _label(painter, "01", size=11)
    elif name == "acn":
        _path(painter, [(7, 3), (17, 3), (22, 12), (17, 21), (7, 21), (2, 12), (7, 3)])
        _label(painter, "ACN", (3, 7, 18, 10), 6)
    elif name == "star":
        points = []
        import math
        for index in range(10):
            angle = -math.pi / 2 + index * math.pi / 5
            radius = 9 if index % 2 == 0 else 4
            points.append((12 + radius * math.cos(angle), 12 + radius * math.sin(angle)))
        _path(painter, points + [points[0]])
    elif name == "more":
        for x in (5, 12, 19):
            _circle(painter, x, 12, 1.6, True)
    elif name == "check":
        _circle(painter, 12, 12, 9)
        _path(painter, [(7, 12), (10, 15), (17, 8)])
    elif name == "warning":
        _path(painter, [(12, 3), (22, 20), (2, 20), (12, 3)])
        _path(painter, [(12, 9), (12, 14)])
        _circle(painter, 12, 17, 0.8, True)
    elif name == "error":
        _circle(painter, 12, 12, 9)
        _path(painter, [(8, 8), (16, 16)])
        _path(painter, [(16, 8), (8, 16)])
    else:
        _circle(painter, 12, 12, 4, True)


def icon(name: str, size: int = 20, color: str = "#C4B5FD") -> QIcon:
    """Return a transparent vector icon; unknown names produce a simple dot."""
    side = max(1, int(size))
    pixmap = QPixmap(side, side)
    pixmap.fill(Qt.GlobalColor.transparent)
    painter = QPainter(pixmap)
    try:
        painter.setRenderHint(QPainter.RenderHint.Antialiasing, True)
        painter.scale(side / 24.0, side / 24.0)
        ink = QColor(color)
        if not ink.isValid():
            ink = QColor("#C4B5FD")
        painter.setPen(QPen(ink, 1.7, Qt.PenStyle.SolidLine, Qt.PenCapStyle.RoundCap, Qt.PenJoinStyle.RoundJoin))
        painter.setBrush(Qt.BrushStyle.NoBrush)
        key = str(name or "").strip().lower().replace("-", "_").replace(" ", "_")
        _draw(painter, key)
    finally:
        painter.end()
    return QIcon(pixmap)


__all__ = ["icon"]
