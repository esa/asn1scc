# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Editing for one module's generated filenames and ASN.1 IMPORTS/EXPORTS."""
from __future__ import annotations

import re

from PySide6.QtWidgets import (
    QDialog, QDialogButtonBox, QFormLayout, QLabel, QLineEdit,
    QPlainTextEdit, QVBoxLayout,
)


class ModuleSettingsDialog(QDialog):
    """Return edited module settings without depending on the GUI owner."""

    def __init__(self, module, project, parent=None):
        super().__init__(parent)
        self.module = module
        self.project = project
        self.setWindowTitle(f"Module settings — {module.name}")
        self.setMinimumWidth(560)
        layout = QVBoxLayout(self)
        explanation = QLabel(
            "Each module generates its own ASN.1 and ACN files. "
            "Imports use: TypeA, TypeB FROM OtherModule; one source module per line."
        )
        explanation.setWordWrap(True)
        layout.addWidget(explanation)
        form = QFormLayout()
        self.asn1_filename = QLineEdit(module.asn1_filename or f"{module.name}.asn1")
        self.acn_filename = QLineEdit(module.acn_filename or f"{module.name}.acn")
        form.addRow("ASN.1 filename", self.asn1_filename)
        form.addRow("ACN filename", self.acn_filename)
        layout.addLayout(form)
        layout.addWidget(QLabel("IMPORTS (TypeA, TypeB, valueName FROM Module; one module per line)"))
        self.imports_edit = QPlainTextEdit()
        self.imports_edit.setPlainText("\n".join(
            f"{', '.join(list(rule.get('types', [])) + list(rule.get('values', [])))} FROM {rule['module']};"
            for rule in module.imports
            if rule.get("types") or rule.get("values")
        ))
        self.imports_edit.setMinimumHeight(110)
        layout.addWidget(self.imports_edit)
        layout.addWidget(QLabel("EXPORTS (ALL; or a comma-separated list of local type and value names)"))
        exported = list(module.exports) if module.exports != ["ALL"] else ["ALL"]
        exported += [name for name in module.value_exports if name not in exported]
        self.exports_edit = QLineEdit(", ".join(exported) + (";" if exported else ""))
        layout.addWidget(self.exports_edit)
        self.error_label = QLabel("")
        self.error_label.setWordWrap(True)
        self.error_label.setStyleSheet("color:#FB7185")
        layout.addWidget(self.error_label)
        buttons = QDialogButtonBox(
            QDialogButtonBox.StandardButton.Ok | QDialogButtonBox.StandardButton.Cancel
        )
        buttons.accepted.connect(self._accept)
        buttons.rejected.connect(self.reject)
        layout.addWidget(buttons)

    def _accept(self):
        try:
            imports, exports = self.values()
        except ValueError as exc:
            self.error_label.setText(str(exc))
            return
        self.module.asn1_filename = self.asn1_filename.text().strip()
        self.module.acn_filename = self.acn_filename.text().strip()
        self.module.imports = imports
        # ASN.1 has one EXPORTS list shared by types and values.
        self.module.exports = exports
        self.module.value_exports = list(exports)
        self.accept()

    def values(self):
        imports = []
        for line_number, raw in enumerate(self.imports_edit.toPlainText().splitlines(), 1):
            line = raw.strip()
            if not line:
                continue
            match = re.fullmatch(r"(.+?)\s+FROM\s+([A-Za-z][A-Za-z0-9]*(?:-[A-Za-z0-9]+)*)\s*;?", line)
            if not match:
                raise ValueError(f"Invalid IMPORTS line {line_number}: {raw}")
            names = [name.strip() for name in match.group(1).split(",") if name.strip()]
            if not names or any(not re.fullmatch(r"[A-Za-z][A-Za-z0-9]*(?:-[A-Za-z0-9]+)*", name) for name in names):
                raise ValueError(f"Invalid imported type/value name on line {line_number}")
            types = [name for name in names if name[0].isupper()]
            values = [name for name in names if name[0].islower()]
            imports.append({"module": match.group(2), "types": types, "values": values})
        export_text = self.exports_edit.text().strip().rstrip(";").strip()
        exports = [name.strip() for name in export_text.split(",") if name.strip()]
        if not exports:
            exports = ["ALL"]
        if exports != ["ALL"] and any(
            not re.fullmatch(r"[A-Za-z][A-Za-z0-9]*(?:-[A-Za-z0-9]+)*", name)
            for name in exports
        ):
            raise ValueError("EXPORTS must be ALL or ASN.1 type/value names")
        for filename, suffix in (
            (self.asn1_filename.text().strip(), ".asn1"),
            (self.acn_filename.text().strip(), ".acn"),
        ):
            if not filename or "/" in filename or "\\" in filename \
                    or not filename.lower().endswith(suffix):
                raise ValueError(f"Output filename must be a local *{suffix} filename")
        return imports, exports


__all__ = ["ModuleSettingsDialog"]
