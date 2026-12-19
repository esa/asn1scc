# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Compiler-backed raw ASN.1/ACN module editor.

Raw text is validated by writing the *whole project* to a temporary directory
and invoking the same ICD Generator compiler pipeline used for source import.
Accepting reimports through that pipeline; this dialog never parses ASN.1/ACN
semantics itself.
"""
from __future__ import annotations

import tempfile
from pathlib import Path

from PySide6.QtCore import Qt
from PySide6.QtWidgets import (
    QCheckBox, QDialog, QDialogButtonBox, QHBoxLayout, QLabel, QPlainTextEdit,
    QPushButton, QSplitter, QTabWidget, QVBoxLayout, QWidget,
)

try:
    from ..exporter import export_module_acn, export_module_asn1, export_modules
    from ..source_import import import_sources
except ImportError:
    from exporter import export_module_acn, export_module_asn1, export_modules
    from source_import import import_sources


class RawSourceDialog(QDialog):
    def __init__(self, project, module, parent=None):
        super().__init__(parent)
        self.project = project
        self.module = module
        self.result_project = None
        self.setWindowTitle(f"Raw ASN.1 / ACN — {module.name}")
        self.resize(1050, 760)
        layout = QVBoxLayout(self)
        explanation = QLabel(
            "Edit complete compiler-supported source for this module. Validate writes "
            "all project modules together and runs the ICD Generator/asn1scc XML+JSON "
            "pipeline. Accept reimports this module; other modules are preserved. "
            "Structured visual editing resumes from the reimported XML model."
        )
        explanation.setWordWrap(True)
        layout.addWidget(explanation)
        self.tabs = QTabWidget()
        layout.addWidget(self.tabs, 1)
        self.asn1_edit = self._editor(
            module.raw_asn1_module or export_module_asn1(project, module), "ASN.1"
        )
        self.acn_edit = self._editor(
            module.raw_acn_module or export_module_acn(project, module), "ACN"
        )
        self.acn_v2 = QCheckBox("Use --acn-v2")
        self.acn_v2.setChecked(False)
        layout.addWidget(self.acn_v2)
        controls = QHBoxLayout()
        self.validate_button = QPushButton("Validate with asn1scc")
        self.validate_button.clicked.connect(self.validate)
        controls.addWidget(self.validate_button)
        reset = QPushButton("Reset to current model")
        reset.clicked.connect(self.reset)
        controls.addWidget(reset)
        controls.addStretch(1)
        layout.addLayout(controls)
        self.output = QPlainTextEdit()
        self.output.setReadOnly(True)
        self.output.setMaximumHeight(180)
        self.output.setPlaceholderText("Compiler output appears here")
        layout.addWidget(self.output)
        buttons = QDialogButtonBox(QDialogButtonBox.StandardButton.Ok | QDialogButtonBox.StandardButton.Cancel)
        buttons.button(QDialogButtonBox.StandardButton.Ok).setText("Validate && apply")
        buttons.accepted.connect(self._accept)
        buttons.rejected.connect(self.reject)
        layout.addWidget(buttons)

    def _editor(self, text, title):
        page = QWidget()
        layout = QVBoxLayout(page)
        edit = QPlainTextEdit(text)
        edit.setLineWrapMode(QPlainTextEdit.LineWrapMode.NoWrap)
        edit.setTabStopDistance(32)
        layout.addWidget(edit)
        self.tabs.addTab(page, title)
        return edit

    def texts(self):
        return self.asn1_edit.toPlainText(), self.acn_edit.toPlainText()

    def reset(self):
        asn1, acn = self.texts()
        self.asn1_edit.setPlainText(export_module_asn1(self.project, self.module))
        self.acn_edit.setPlainText(export_module_acn(self.project, self.module))
        self.output.setPlainText("Editors reset to the current model. Previous edits: ASN.1 %d chars, ACN %d chars" % (len(asn1), len(acn)))

    def _temporary_sources(self, directory):
        """Write edited active module and generated companion modules."""
        root = Path(directory)
        asn1, acn = self.texts()
        paths = []
        for item in export_modules(self.project):
            if item["id"] == self.module.id:
                asn1_text, acn_text = asn1, acn
            else:
                asn1_text, acn_text = item["asn1"], item["acn"]
            asn1_path = root / item["asn1_filename"]
            acn_path = root / item["acn_filename"]
            asn1_path.write_text(asn1_text, encoding="utf-8")
            paths.append(asn1_path)
            if acn_text.strip():
                acn_path.write_text(acn_text, encoding="utf-8")
                paths.append(acn_path)
        return paths

    def validate(self):
        self.output.setPlainText("Running ICD Generator compiler pipeline…")
        self.validate_button.setEnabled(False)
        try:
            with tempfile.TemporaryDirectory(prefix="asn1-editor-raw-") as directory:
                paths = self._temporary_sources(directory)
                result = import_sources(paths, acn_v2=self.acn_v2.isChecked(), timeout=90)
            edited = next((item for item in result.project.modules if item.name == self.module.name), None)
            if edited is None:
                raise ValueError(f"Compiler output no longer contains module {self.module.name}")
            self.result_project = result.project
            self.output.setPlainText(
                f"Validation passed: {len(result.project.modules)} module(s), "
                f"{sum(len(item.types) for item in result.project.modules)} type(s), "
                f"{sum(len(item.value_assignments) for item in result.project.modules)} value assignment(s)."
            )
            return result.project
        except Exception as exc:
            self.result_project = None
            self.output.setPlainText(str(exc))
            return None
        finally:
            self.validate_button.setEnabled(True)

    def _accept(self):
        if self.validate() is not None:
            self.accept()


__all__ = ["RawSourceDialog"]
