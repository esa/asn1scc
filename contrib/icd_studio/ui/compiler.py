# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Offline, best-effort asn1scc validation for the ASN.1 editor."""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
from pathlib import Path


_OUTPUT_LIMIT = 30_000


def _repository_compiler() -> Path:
    # compiler.py -> ui -> asn1_editor -> contrib -> repository root
    root = Path(__file__).resolve().parents[3]
    executable = "asn1scc.exe" if os.name == "nt" else "asn1scc"
    candidates = (
        root / "asn1scc/bin/Release/net10.0/linux-x64" / executable,
        root / "asn1scc/bin/Release/net10.0" / executable,
        root / "bin" / executable,
    )
    return next((path for path in candidates if _is_executable(path)), candidates[0])


def _environment_candidates() -> list[Path]:
    value = os.environ.get("ASN1SCC")
    if not value:
        return []
    path = Path(value).expanduser()
    try:
        if path.is_dir():
            return [path / "asn1scc", path / "asn1scc.exe"]
    except OSError:
        pass
    return [path]


def _is_executable(path: Path) -> bool:
    try:
        return path.is_file() and os.access(path, os.X_OK)
    except OSError:
        return False


def _absolute(path: Path) -> Path:
    """Make a found compiler independent of the subprocess working directory."""
    try:
        return path.resolve()
    except OSError:
        return Path(os.path.abspath(path))


def find_compiler() -> Path | None:
    """Find a local asn1scc executable, without installing or downloading anything."""
    for candidate in _environment_candidates():
        if _is_executable(candidate):
            return _absolute(candidate)

    discovered = shutil.which("asn1scc")
    if discovered:
        candidate = Path(discovered)
        if _is_executable(candidate):
            return _absolute(candidate)

    candidate = _repository_compiler()
    if _is_executable(candidate):
        return _absolute(candidate)
    return None


def _candidate_descriptions() -> str:
    """Describe the same search locations for a useful missing-compiler error."""
    descriptions: list[str] = []
    if os.environ.get("ASN1SCC"):
        descriptions.extend(str(path) for path in _environment_candidates())
    else:
        descriptions.append("ASN1SCC (not set)")
    discovered = shutil.which("asn1scc")
    descriptions.append(f"PATH asn1scc ({discovered or 'not found'})")
    descriptions.append(str(_repository_compiler()))
    return ", ".join(descriptions)


def _text(value: object) -> str:
    if value is None:
        return ""
    if isinstance(value, bytes):
        return value.decode("utf-8", errors="replace")
    return str(value)


def _tail(value: object) -> str:
    return _text(value)[-_OUTPUT_LIMIT:]


def _combined_output(stdout: object, stderr: object) -> str:
    parts = [_text(stdout), _text(stderr)]
    nonempty = [part for part in parts if part]
    if not nonempty:
        return ""
    separator = "\n" if len(nonempty) == 2 and not nonempty[0].endswith("\n") else ""
    return _tail(nonempty[0] + separator + (nonempty[1] if len(nonempty) == 2 else ""))


def _empty_result() -> dict:
    return {
        "ok": False,
        "compiler": None,
        "command": [],
        "returncode": None,
        "output": "",
        "error": None,
        "asn1": "",
        "acn": "",
        "timeout": False,
    }


def _module_stem(project: object) -> str:
    """Return a deterministic filename stem which cannot escape the temp directory."""
    module_name = str(getattr(project, "module_name", "module"))
    stem = re.sub(r"[^A-Za-z0-9_-]+", "_", module_name).strip("_-")
    return stem[:80].strip("_-") or "module"


def run_validation(project, exporter_module=None, timeout=30, acn_v2=False) -> dict:
    """Export and validate locally; optionally enable ACN deferred patching."""
    result = _empty_result()
    compiler = find_compiler()
    if compiler is None:
        result["error"] = _tail(
            "asn1scc compiler not found. Set ASN1SCC to an executable or a "
            "directory containing asn1scc/asn1scc.exe, or add it to PATH. "
            f"Searched: {_candidate_descriptions()}"
        )
        return result

    result["compiler"] = str(compiler)
    try:
        if exporter_module is None:
            try:
                from .. import exporter as exporter_module
            except (ImportError, ValueError):
                import exporter as exporter_module

        if hasattr(exporter_module, "export_modules"):
            modules = exporter_module.export_modules(project)
        else:
            modules = [{
                "name": str(project.module_name),
                "asn1": exporter_module.export_asn1(project),
                "acn": exporter_module.export_acn(project),
                "asn1_filename": f"{project.module_name}.asn1",
                "acn_filename": f"{project.module_name}.acn",
            }]
        result["modules"] = modules
        # Retain the original keys for callers of the single-module API.
        result["asn1"] = modules[0]["asn1"] if modules else ""
        result["acn"] = modules[0]["acn"] if modules else ""
    except Exception as exc:
        result["error"] = _tail(f"Export failed: {exc}")
        return result

    try:
        with tempfile.TemporaryDirectory(prefix="asn1-editor-") as directory:
            root = Path(directory)
            paths: list[Path] = []
            for index, module in enumerate(modules, 1):
                stem = _module_stem(type("Module", (), {"module_name": module["name"]})())
                asn1_name = module.get("asn1_filename") or f"{index:02d}_{stem}.asn1"
                acn_name = module.get("acn_filename") or f"{index:02d}_{stem}.acn"
                # Export filenames are validated by export_modules.  For legacy
                # injected exporters, force a safe local basename as well.
                asn1_path = root / Path(asn1_name).name
                acn_path = root / Path(acn_name).name
                asn1_path.write_text(module["asn1"], encoding="utf-8")
                acn_path.write_text(module["acn"], encoding="utf-8")
                paths.extend((asn1_path, acn_path))
            # Match contrib/icd-generator.py: explicitly select ACN and let
            # asn1scc choose an available backend. All modules share one invocation.
            command = [str(compiler), "-ACN", "-fp", "AUTO"]
            if acn_v2:
                command.append("--acn-v2")
            command.extend(str(path) for path in paths
                           if path.suffix.lower() in (".asn", ".asn1"))
            command.extend(str(path) for path in paths if path.suffix.lower() == ".acn")
            result["command"] = command
            try:
                completed = subprocess.run(
                    command,
                    shell=False,
                    capture_output=True,
                    text=True,
                    timeout=timeout,
                    cwd=directory,
                )
            except subprocess.TimeoutExpired as exc:
                result["timeout"] = True
                result["output"] = _combined_output(
                    getattr(exc, "stdout", None) or getattr(exc, "output", None),
                    getattr(exc, "stderr", None),
                )
                result["error"] = _tail(f"Compiler timed out after {timeout} seconds.")
                return result

            result["returncode"] = completed.returncode
            result["output"] = _combined_output(completed.stdout, completed.stderr)
            result["ok"] = completed.returncode == 0
            if not result["ok"]:
                result["error"] = f"Compiler exited with status {completed.returncode}."
            return result
    except OSError as exc:
        result["error"] = _tail(f"Validation failed: {exc}")
        return result


__all__ = ["find_compiler", "run_validation"]
