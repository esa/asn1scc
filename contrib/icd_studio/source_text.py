# Copyright ESA - Designed by Maxime Perrotin, Implemented with Orbit (Mistral 5 / Deepseek).
"""Lossless source-span helpers for ASN.1 and ACN import/export.

The compiler supplies semantic XML and source locations.  These helpers retain
original text for assignments which the structured editor does not understand.
They are lexical utilities, not a replacement ASN.1 parser.
"""
from __future__ import annotations

import re
from dataclasses import dataclass
from pathlib import Path
from typing import Iterable


@dataclass(frozen=True)
class ModuleSpan:
    name: str
    start: int
    begin_end: int
    end_start: int
    end: int
    text: str


@dataclass(frozen=True)
class AssignmentSpan:
    name: str
    start: int
    end: int
    text: str
    line: int
    column: int


def _advance(text: str, index: int, line: int, column: int) -> tuple[int, int]:
    chunk = text[:index]
    newlines = chunk.count("\n")
    if newlines:
        return line + newlines, len(chunk.rsplit("\n", 1)[-1])
    return line, column + len(chunk)


def offset_at(text: str, line: int, column: int) -> int:
    """Convert compiler's 1-based line / 0-based column to an offset."""
    if line <= 1:
        return max(0, min(len(text), column))
    current = 1
    offset = 0
    while current < line:
        found = text.find("\n", offset)
        if found < 0:
            return len(text)
        offset = found + 1
        current += 1
    return min(len(text), offset + max(0, column))


def mask_source(text: str, *, mask_strings: bool = True) -> str:
    """Replace comments and optionally literal contents with spaces.

    Offsets and newlines are preserved, so regular expressions can safely find
    structural tokens without being fooled by comments or quoted ``END`` text.
    Both ASN.1 ``--`` comments and ACN ``/* ... */`` comments are handled.
    """
    chars = list(text)
    result = list(text)
    index = 0
    length = len(text)
    quote = ""
    while index < length:
        char = text[index]
        if quote:
            if char == quote:
                if index + 1 < length and text[index + 1] == quote:
                    if mask_strings:
                        result[index + 1] = " "
                    index += 2
                    continue
                quote = ""
                index += 1
                continue
            if mask_strings and char != "\n":
                result[index] = " "
            index += 1
            continue
        if text.startswith("--{", index):
            # ASN.1 units of measure are a distinct UNITS token: '--{deg}--'.
            # Its closing '--' is not the start of another line comment.
            end = text.find("}--", index + 3)
            end = length if end < 0 else end + 3
            for position in range(index, end):
                if text[position] != "\n":
                    result[position] = " "
            index = end
            continue
        if text.startswith("--", index):
            end = text.find("\n", index)
            end = length if end < 0 else end
            for position in range(index, end):
                result[position] = " "
            index = end
            continue
        if text.startswith("/*", index):
            end = text.find("*/", index + 2)
            end = length if end < 0 else end + 2
            for position in range(index, end):
                if text[position] != "\n":
                    result[position] = " "
            index = end
            continue
        if char in "'\"":
            quote = char
            if mask_strings:
                result[index] = " "
            index += 1
            continue
        index += 1
    return "".join(result)


def module_spans(text: str) -> list[ModuleSpan]:
    """Locate module headers and END tokens without parsing assignments."""
    masked = mask_source(text)
    result: list[ModuleSpan] = []
    header_re = re.compile(r"\b([A-Z][A-Za-z0-9-]*)\s+DEFINITIONS\b")
    for match in header_re.finditer(masked):
        name = match.group(1)
        assign = re.search(r"::=", masked[match.end():])
        if assign is None:
            continue
        assign_start = match.end() + assign.start()
        begin = re.search(r"\bBEGIN\b", masked[assign_start + 3:])
        if begin is None:
            continue
        begin_start = assign_start + 3 + begin.start()
        begin_end = assign_start + 3 + begin.end()
        depth = 0
        index = begin_end
        end_start = -1
        end = -1
        token_re = re.compile(r"[{}()\[\]]|\bEND\b")
        while index < len(masked):
            token = token_re.search(masked, index)
            if token is None:
                break
            value = token.group(0)
            if value in "{([":
                depth += 1
            elif value in "})]":
                depth = max(0, depth - 1)
            elif value == "END" and depth == 0:
                end_start = token.start()
                end = token.end()
                break
            index = token.end()
        if end_start < 0:
            continue
        # Ignore a nested module header match; modules are top-level constructs.
        if result and match.start() < result[-1].end:
            continue
        result.append(ModuleSpan(
            name=name, start=match.start(), begin_end=begin_end,
            end_start=end_start, end=end, text=text[match.start():end],
        ))
    return result


def assignment_spans(text: str, module: ModuleSpan,
                     locations: Iterable[tuple[str, int, int]]) -> list[AssignmentSpan]:
    """Use compiler locations to slice original top-level assignments.

    Each segment ends at the next assignment's start (or module END), retaining
    comments and whitespace for lossless export of unedited assignments.
    """
    candidates: list[tuple[int, str, int, int]] = []
    for name, line, column in locations:
        start = offset_at(text, line, column)
        if module.begin_end <= start <= module.end_start:
            candidates.append((start, name, line, column))
    candidates.sort(key=lambda item: item[0])
    # Duplicate/synthetic XML assignments can share a location. Keep the first;
    # callers can detect synthetic named-integer values by their raw header.
    unique: list[tuple[int, str, int, int]] = []
    seen: set[tuple[int, str]] = set()
    for candidate in candidates:
        key = (candidate[0], candidate[1])
        if key not in seen:
            seen.add(key)
            unique.append(candidate)
    result: list[AssignmentSpan] = []
    for index, (start, name, line, column) in enumerate(unique):
        end = unique[index + 1][0] if index + 1 < len(unique) else module.end_start
        if end < start:
            continue
        result.append(AssignmentSpan(
            name=name, start=start, end=end, text=text[start:end],
            line=line, column=column,
        ))
    return result


def raw_value_text(assignment_text: str) -> tuple[str, str, str]:
    """Return (name, type expression, value expression) from an assignment.

    This deliberately accepts complex type expressions. It is used for raw
    fallback and for preserving the original value alongside structured XML.
    """
    masked = mask_source(assignment_text)
    match = re.search(r"::=", masked)
    if match is None:
        return "", "", ""
    header = assignment_text[:match.start()].strip()
    value = assignment_text[match.end():].strip()
    name_match = re.match(r"([A-Za-z][A-Za-z0-9-]*)\s+(.+)", header, re.DOTALL)
    if name_match is None:
        return "", "", value
    return name_match.group(1), name_match.group(2).strip(), value


def balanced_raw_assignment(text: str) -> list[str]:
    """Return lexical safety errors for a raw assignment editor."""
    errors: list[str] = []
    if "::=" not in mask_source(text):
        errors.append("Raw assignment must contain ::=")
    masked = mask_source(text)
    if re.search(r"\bEND\b", masked):
        errors.append("Raw assignment cannot contain a module END token")
    stack: list[str] = []
    pairs = {")": "(", "]": "[", "}": "{"}
    quote = ""
    index = 0
    while index < len(text):
        char = text[index]
        if quote:
            if char == quote:
                if index + 1 < len(text) and text[index + 1] == quote:
                    index += 2
                    continue
                quote = ""
            index += 1
            continue
        if text.startswith("--", index):
            end = text.find("\n", index)
            index = len(text) if end < 0 else end + 1
            continue
        if text.startswith("/*", index):
            end = text.find("*/", index + 2)
            if end < 0:
                errors.append("Unterminated block comment")
                break
            index = end + 2
            continue
        if char in "'\"":
            quote = char
        elif char in "([{":
            stack.append(char)
        elif char in ")]}":
            if not stack or stack[-1] != pairs[char]:
                errors.append(f"Unmatched {char}")
                break
            stack.pop()
        index += 1
    if quote:
        errors.append("Unterminated string literal")
    if stack:
        errors.append("Unclosed delimiters: " + "".join(stack))
    return errors


def read_texts(paths: Iterable[str | Path]) -> dict[Path, str]:
    result: dict[Path, str] = {}
    for path in paths:
        resolved = Path(path).expanduser().resolve()
        result[resolved] = resolved.read_text(encoding="utf-8-sig")
    return result


__all__ = [
    "ModuleSpan", "AssignmentSpan", "offset_at", "mask_source", "module_spans",
    "assignment_spans", "raw_value_text", "balanced_raw_assignment", "read_texts",
]
