# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Direct integration with the repository's contrib/icd-generator.py.

The editor deliberately does not render ICD HTML or Excel itself.  Generated
ASN.1/ACN files are compiled by asn1scc, then the original ICD Generator builds
its document and renders both formats from that same compiler-derived model.
"""
from __future__ import annotations

import importlib.util
import json
import os
import re
import subprocess
import sys
import tempfile
import xml.etree.ElementTree as ET
from dataclasses import dataclass
from pathlib import Path
from typing import Iterable, Mapping

try:
    from .ui.compiler import find_compiler
except ImportError:  # Direct sys.path execution.
    from ui.compiler import find_compiler


class IcdExportError(RuntimeError):
    """A compiler, generator, or output dependency failure suitable for the UI."""


@dataclass(frozen=True)
class ModuleSource:
    """One generated ASN.1/ACN module pair."""

    name: str
    asn1: str
    acn: str


@dataclass(frozen=True)
class IcdDocument:
    """Prepared original-generator objects shared by HTML and Excel output."""

    document: object
    grammar: object | None
    root_names: list[str] | None
    generator: object


def _generator_path() -> Path:
    configured = os.environ.get("ASN1SCC_ICD_GENERATOR")
    if configured:
        return Path(configured).expanduser().resolve()
    # icd_export.py -> asn1_editor -> contrib; the generator is beside us.
    return Path(__file__).resolve().parent.parent / "icd-generator.py"


def load_icd_generator(path: str | Path | None = None):
    """Load the hyphenated generator as a module without copying its logic."""
    source = Path(path) if path is not None else _generator_path()
    if not source.is_file():
        raise IcdExportError(f"ICD Generator not found: {source}")
    name = "_asn1_editor_icd_generator"
    try:
        spec = importlib.util.spec_from_file_location(name, source)
        if spec is None or spec.loader is None:
            raise ImportError("no Python module loader")
        module = importlib.util.module_from_spec(spec)
        # Dataclasses and other module-level introspection expect sys.modules.
        sys.modules[name] = module
        spec.loader.exec_module(module)
        return module
    except Exception as exc:
        sys.modules.pop(name, None)
        raise IcdExportError(f"Could not load ICD Generator {source}: {exc}") from exc


def sources_from_project(project, exporter_module=None, *, validate: bool = True) -> list[ModuleSource]:
    """Render all modules through the editor's normal ASN.1/ACN exporters."""
    if exporter_module is None:
        try:
            from . import exporter as exporter_module
        except ImportError:
            import exporter as exporter_module
    if validate:
        try:
            from .validation import ERROR, validate_project
        except ImportError:
            from validation import ERROR, validate_project
        errors = [issue for issue in validate_project(project) if issue.severity == ERROR]
        if errors:
            details = "\n".join(f"{issue.path}: {issue.message}" for issue in errors[:20])
            raise IcdExportError(
                "Fix editor validation errors before ICD export:\n" + details
            )
    if hasattr(exporter_module, "export_modules"):
        rendered = exporter_module.export_modules(project)
        return [
            ModuleSource(str(item["name"]), str(item["asn1"]), str(item["acn"]))
            for item in rendered
        ]
    # Backward-compatible fallback for a single-module Project.
    return [ModuleSource(
        str(project.module_name),
        exporter_module.export_asn1(project),
        exporter_module.export_acn(project),
    )]


def pdu_types_from_project(project) -> list[tuple[str, str]]:
    """Return (module name, bare type name) for every type marked as PDU."""
    modules = getattr(project, "modules", None)
    if modules is None:
        modules = [project]
    return [
        (str(getattr(module, "name", getattr(module, "module_name", ""))), str(definition.name))
        for module in modules
        for definition in getattr(module, "types", [])
        if bool(getattr(definition, "pdu", False))
    ]


def root_names_from_project(project) -> list[str] | None:
    """Return bare PDU names for the ICD Generator's ``--root`` mode.

    The generator CLI accepts repeated ``--root Type`` options, implemented
    internally as ``asn1scc -icdPdus`` plus ``render_plan(root_names)``. Those
    APIs use bare type names, not ``Module.Type``. Ambiguous names are rejected
    rather than silently selecting a type from the wrong module. No marked PDU
    means sequential all-table output, preserving the previous default.
    """
    pdu_types = pdu_types_from_project(project)
    modules = getattr(project, "modules", None) or [project]
    all_names: dict[str, list[str]] = {}
    for module in modules:
        module_name = str(getattr(module, "name", getattr(module, "module_name", "")))
        for definition in getattr(module, "types", []):
            all_names.setdefault(str(definition.name), []).append(module_name)
    ambiguous = {
        type_name: all_names.get(type_name, [module_name])
        for module_name, type_name in pdu_types
        if len(all_names.get(type_name, [])) > 1
    }
    if ambiguous:
        details = "; ".join(
            f"{name} ({', '.join(modules)})" for name, modules in sorted(ambiguous.items())
        )
        raise IcdExportError(
            "ICD --root uses bare type names and cannot distinguish a selected PDU "
            f"from same-named types in other modules: {details}. Rename the types "
            "or clear the conflicting PDU flags."
        )
    return [type_name for _, type_name in pdu_types] or None


def _safe_stem(name: str, index: int) -> str:
    stem = re.sub(r"[^A-Za-z0-9_-]+", "_", str(name)).strip("_-")
    return f"{index:02d}_{stem[:70].strip('_-') or 'module'}"


def _write_sources(directory: Path, sources: Iterable[ModuleSource]) -> list[str]:
    files: list[str] = []
    seen: set[str] = set()
    for index, source in enumerate(sources, 1):
        if source.name in seen:
            raise IcdExportError(f"Duplicate module name: {source.name}")
        seen.add(source.name)
        stem = _safe_stem(source.name, index)
        asn1 = directory / f"{stem}.asn1"
        acn = directory / f"{stem}.acn"
        asn1.write_text(source.asn1, encoding="utf-8", newline="\n")
        acn.write_text(source.acn, encoding="utf-8", newline="\n")
        files.extend((str(asn1), str(acn)))
    if not files:
        raise IcdExportError("The project has no ASN.1/ACN modules to export")
    return files


def _compiler_command(compiler: Path, json_path: Path, xml_path: Path,
                      files: list[str], root_names: list[str] | None,
                      acn_v2: bool) -> list[str]:
    """Match icd-generator.run_asn1scc, adding the editor's explicit v2 mode."""
    command = [
        str(compiler), "-icdRaw", str(json_path), "-x", str(xml_path),
        "-ACN", "-fp", "AUTO",
    ]
    if acn_v2:
        command.append("--acn-v2")
    if root_names:
        command += ["-icdPdus", ",".join(root_names)]
    # Keep the generator's file ordering: all ASN.1 inputs, then all ACN inputs.
    command += [name for name in files if Path(name).suffix.lower() in (".asn", ".asn1")]
    command += [name for name in files if Path(name).suffix.lower() == ".acn"]
    return command


def _run_compiler(files: list[str], root_names: list[str] | None,
                  acn_v2: bool, timeout: int) -> tuple[dict, ET.Element | None]:
    compiler = find_compiler()
    if compiler is None:
        raise IcdExportError(
            "asn1scc was not found. Set ASN1SCC or add it to PATH; "
            "ICD export needs compiler-derived wire fields and offsets."
        )
    with tempfile.TemporaryDirectory(prefix="asn1-editor-icd-") as work:
        directory = Path(work)
        json_path = directory / "icd.json"
        xml_path = directory / "model.xml"
        command = _compiler_command(
            compiler, json_path, xml_path, files, root_names, acn_v2
        )
        try:
            completed = subprocess.run(
                command, cwd=directory, shell=False, capture_output=True,
                text=True, timeout=timeout,
            )
        except subprocess.TimeoutExpired as exc:
            raise IcdExportError(f"asn1scc timed out after {timeout} seconds") from exc
        except OSError as exc:
            raise IcdExportError(f"Could not run asn1scc: {exc}") from exc
        if completed.returncode != 0 or not json_path.is_file():
            output = "\n".join(
                part for part in (completed.stdout.strip(), completed.stderr.strip()) if part
            )
            raise IcdExportError(
                f"asn1scc failed with exit code {completed.returncode}.\n{output}"
            )
        try:
            data = json.loads(json_path.read_text(encoding="utf-8"))
            xml_root = ET.parse(xml_path).getroot() if xml_path.is_file() else None
        except (OSError, ValueError, ET.ParseError) as exc:
            raise IcdExportError(f"Could not read asn1scc ICD output: {exc}") from exc
        return data, xml_root


def prepare_document(sources: Iterable[ModuleSource], root_names: list[str] | None = None,
                     *, acn_v2: bool = False, timeout: int = 60,
                     generator=None) -> IcdDocument:
    """Compile sources and build the original generator's document objects."""
    generator = generator or load_icd_generator()
    source_list = list(sources)
    with tempfile.TemporaryDirectory(prefix="asn1-editor-icd-input-") as work:
        files = _write_sources(Path(work), source_list)
        try:
            if not acn_v2 and hasattr(generator, "run_asn1scc"):
                # Reuse the original compiler entry point unchanged in legacy mode.
                data, xml_root = generator.run_asn1scc(files, root_names)
            else:
                data, xml_root = _run_compiler(files, root_names, acn_v2, timeout)
            document = generator.make_document(data, xml_root=xml_root)
            grammar = generator.GrammarModel(xml_root) if xml_root is not None else None
        except IcdExportError:
            raise
        except SystemExit as exc:
            raise IcdExportError(str(exc)) from exc
        except Exception as exc:
            raise IcdExportError(f"ICD Generator failed: {exc}") from exc
    return IcdDocument(document, grammar, root_names, generator)


def prepare_project(project, *, acn_v2: bool = False, timeout: int = 60,
                    exporter_module=None, generator=None, validate: bool = True,
                    root_names: list[str] | None = None) -> IcdDocument:
    # An explicit empty list requests all tables; None means use project PDUs.
    selected_roots = root_names_from_project(project) if root_names is None else list(root_names)
    return prepare_document(
        sources_from_project(project, exporter_module, validate=validate),
        selected_roots, acn_v2=acn_v2, timeout=timeout,
        generator=generator,
    )


def render_html(prepared: IcdDocument) -> str:
    """Render with contrib/icd-generator.py's own full HTML implementation."""
    try:
        return str(prepared.generator.render_document(
            prepared.document, prepared.grammar, prepared.root_names
        ))
    except SystemExit as exc:
        raise IcdExportError(str(exc)) from exc
    except Exception as exc:
        raise IcdExportError(f"ICD HTML rendering failed: {exc}") from exc


def render_excel(prepared: IcdDocument, output_path: str | Path) -> Path:
    """Render with the original generator's compact+detailed Excel workbook."""
    target = Path(output_path)
    if target.suffix.lower() not in (".xlsx", ".xlsm"):
        target = target.with_suffix(".xlsx")
    target.parent.mkdir(parents=True, exist_ok=True)
    try:
        prepared.generator.render_excel_document(
            prepared.document, prepared.grammar, prepared.root_names, str(target)
        )
    except SystemExit as exc:
        raise IcdExportError(str(exc)) from exc
    except ImportError as exc:
        raise IcdExportError(
            "Excel export requires openpyxl. Install the editor requirements first."
        ) from exc
    except Exception as exc:
        raise IcdExportError(f"ICD Excel rendering failed: {exc}") from exc
    return target


def export_html(project, output_path: str | Path, **kwargs) -> Path:
    """Convenience API: prepare once and write original-generator HTML."""
    prepared = prepare_project(project, **kwargs)
    target = Path(output_path)
    if target.suffix.lower() not in (".html", ".htm"):
        target = target.with_suffix(".html")
    target.parent.mkdir(parents=True, exist_ok=True)
    target.write_text(render_html(prepared), encoding="utf-8", newline="\n")
    return target


def export_excel(project, output_path: str | Path, **kwargs) -> Path:
    """Convenience API: prepare once and write original-generator Excel."""
    return render_excel(prepare_project(project, **kwargs), output_path)


__all__ = [
    "IcdExportError", "ModuleSource", "IcdDocument", "load_icd_generator",
    "sources_from_project", "pdu_types_from_project", "root_names_from_project", "prepare_document",
    "prepare_project", "render_html", "render_excel", "export_html", "export_excel",
]
