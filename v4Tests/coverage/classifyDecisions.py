#!/usr/bin/env python3
"""Classify the uncovered decision and MC/DC obligations of statementCollector.py runs.

Reads measurement directories made with --level stmt+mcdc (each with units.jsonl
and units/<id>/work/ holding the generated sources). Every decision of a codec
file that misses an outcome in the stmt+decision report, and every condition
without MC/DC in the stmt+mcdc report, becomes one row, labelled with:
  - the enclosing generated function and its kind (classifyStatements.function_kind);
  - the template construct, a source pattern of the decision (see `construct`);
  - what is missing: outcome TRUE, outcome FALSE, never evaluated, or the
    independence pair of one condition;
  - single-condition decision (decision coverage = MC/DC) or compound;
  - `proven`: the ID of a documented exemption (Docs/statement-coverage-exemptions.md)
    when its precondition, checked on the source, proves the missing outcome
    impossible.
Labels other than `proven` are source patterns only, not reachability claims.
"""
import argparse
from collections import Counter
import csv
import json
from pathlib import Path
import re
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
from classifyStatements import (CHAR_GUARD, ada_code, ada_procedure_regions, configuration,  # noqa: E402
                                decoded_range, enclosing, function_kind, function_starts, split_args, table)

CONSTRUCTS = [
    # (label, pattern on the decision's source line); the first match wins.
    ("charIndex guard", re.compile(r"\(\s*charIndex\s*<\s*0")),
    ("errcode select", re.compile(r"\?\s*0\s*:|\(if\s+\w+(\.Success)?\s+then\s+0\s+else\b", re.I)),
    ("ret select", re.compile(r"\bret\s*\?")),
    ("ret and no error code", re.compile(r"\bret\s*&&\s*\*pErrCode\s*==\s*0"
                                        r"|\bresult\.success\s+and\s+(then\s+)?result\.ErrorCode\s*=\s*0", re.I)),
    ("alignment", re.compile(r"\bmod\s+8\b|%\s*8\b")),
    ("validity call", re.compile(r"IsConstraintValid|bCheckConstraints|_IsValid\b|Is_Valid\b", re.I)),
    ("ret check", re.compile(r"^\s*(\}\s*)?(else\s+)?(if|while)\s*\(?\s*(not\s+)?\(?\s*(ret|result)(\.Success)?\s*\)?\s*(\)|then|loop)", re.I)),
    ("loop with ret", re.compile(r"^\s*(for|while)\b.*\b(ret|result\.Success)\b", re.I)),
    ("presence / CHOICE selection", re.compile(r"\bexist\b|\.Exist\.|present|\.kind\b|_selection\b|PRESENT", re.I)),
    ("size / length", re.compile(r"nCount|\.Length\b|\bnSize|Length\s*\(|GetLength|nLength|_length\b|Last\b", re.I)),
    ("loop", re.compile(r"^\s*(for|while)\b", re.I)),
    ("range check", re.compile(r"(<=|>=|<|>)")),
    ("equality", re.compile(r"==|/=|!=|\s=\s")),
]


def construct(src):
    for label, pattern in CONSTRUCTS:
        if pattern.search(src):
            return label
    return "other"


def missing_outcome(decision):
    if decision["status"] == "-":
        return "never evaluated"
    found = {m.split()[1] for m in decision["messages"] if m.startswith("outcome ")}
    return {"TRUE": "TRUE", "FALSE": "FALSE"}.get("".join(sorted(found)), "+".join(sorted(found)) or "?")


# ASN1SCC-COV-013 (cycle g101-c, Ada): the `if result.Success then` before the PatchDet calls of an --acn-v2
# specialised encoder, where the last write of `result` on every path to it is a proved success. The generated text
# is parsed into a statement tree (keyword lines; the generated code opens compound statements on lines of their own)
# and `result`'s possible last writers at the join are computed forward over the statements before it.
ADA_REF_DECL = re.compile(r"^(\w+)\s*:\s*adaasn1rtl\.encoding\.acn\.AcnInsertedFieldRef\s*:=\s*\(\s*others\s*=>\s*<>\s*\)\s*;$",
                          re.I)
ADA_REF_FORMAL = re.compile(r"(\w+)\s*:\s*in\s+out\s+adaasn1rtl\.encoding\.acn\.AcnInsertedFieldRef\b", re.I)
ADA_ANNOTATE = re.compile(r"\bpragma\s+Annotate\s*\(\s*Xcov\b[^;]*;", re.I)
ADA_PATCH_CALL = re.compile(r"^(?:adaasn1rtl\.encoding\.acn\.)?Acn_PatchDet_\w+\s*\(", re.I)
ADA_INITDET_CALL = re.compile(r"^(?:adaasn1rtl\.encoding\.acn\.)?Acn_InitDet_\w+\s*\(", re.I)
ADA_CALL = re.compile(r"^([A-Za-z_][\w.]*)\s*\((.*)\)\s*;$")
ADA_ASSERT_SUCCESS = re.compile(r"^pragma\s+Assert\s*\(\s*result\.Success\s*\)\s*;$", re.I)
ADA_JUMP = re.compile(r"^(return|goto|exit|raise)\b|^exception$|^<<", re.I)


def _mentions(text, name):
    return re.search(r"(?<![\w.])" + re.escape(name) + r"(?![\w])", text, re.I) is not None


def ada_logical_lines(lines, start, end):
    """[(line number, text)] of lines start..end (1-based, inclusive): code without comments and without
    `pragma Annotate (Xcov, ...)`, continuation lines joined (open parentheses, or no statement end yet)."""
    out, text, number, depth = [], "", None, 0
    for n in range(start, end + 1):
        code = ADA_ANNOTATE.sub("", ada_code(lines[n - 1])).strip()
        if not code:
            continue
        if number is None:
            number = n
        text = (text + " " + code).strip()
        depth += code.count("(") - code.count(")")
        if depth <= 0 and re.search(r"(;|\bthen|\bis|\bloop|^else|^begin|^declare|=>)$", text, re.I):
            out.append((number, text))
            text, number, depth = "", None, 0
    if text:
        out.append((number, text))
    return out


def ada_parse_statements(items, i, stop):
    """Statement list from items[i:] up to a logical line matching `stop`: ("simple", n, text), ("if", n, [(cond,
    stmts)], else_stmts or None), ("case", n, [stmts]), ("block", n, declarations text, stmts), ("loop", n, text,
    stmts), ("jump", n, text). Returns (statements, index of the stopping line) or None when not understood."""
    out = []
    while i < len(items):
        n, text = items[i]
        if stop.match(text):
            return out, i
        if ADA_JUMP.search(text):
            out.append(("jump", n, text))
            i += 1
        elif re.match(r"^if\b.*\bthen$", text, re.I):
            arms, else_part, cond = [], None, text
            i += 1
            while True:
                parsed = ada_parse_statements(items, i, re.compile(r"^(elsif\b.*\bthen|else|end\s+if\s*;)$", re.I))
                if parsed is None:
                    return None
                body, i = parsed
                if i >= len(items):
                    return None
                head = items[i][1]
                if cond is not None:
                    arms.append((cond, body))
                else:
                    else_part = body
                i += 1
                if re.match(r"^end\s+if\s*;$", head, re.I):
                    break
                cond = head if head.lower().startswith("elsif") else None
            out.append(("if", n, arms, else_part))
        elif re.match(r"^if\b", text, re.I):
            # a one-line if (`if c then s; end if;`): understood only when it does not touch result
            if _mentions(text, "result"):
                return None
            out.append(("simple", n, text))
            i += 1
        elif re.match(r"^case\b.*\bis$", text, re.I):
            arms = []
            i += 1
            while i < len(items) and re.match(r"^when\b", items[i][1], re.I):
                rest = re.sub(r"^when\b.*?=>", "", items[i][1], count=1, flags=re.I).strip()
                sub = [(items[i][0], rest)] if rest else []
                parsed = ada_parse_statements(sub + items[i + 1:], 0, re.compile(r"^(when\b.*|end\s+case\s*;)$", re.I))
                if parsed is None:
                    return None
                body, j = parsed
                arms.append(body)
                i = i + 1 + j - len(sub)
            if i >= len(items) or not re.match(r"^end\s+case\s*;$", items[i][1], re.I):
                return None
            out.append(("case", n, arms))
            i += 1
        elif re.match(r"^declare$", text, re.I):
            j = i + 1
            while j < len(items) and not re.match(r"^begin$", items[j][1], re.I):
                j += 1
            parsed = ada_parse_statements(items, j + 1, re.compile(r"^end\s*;$", re.I))
            if j >= len(items) or parsed is None or parsed[1] >= len(items):
                return None
            out.append(("block", n, " ".join(t for _, t in items[i + 1:j]), parsed[0]))
            i = parsed[1] + 1
        elif re.match(r"^((for|while)\b.*\s)?loop$", text, re.I):
            parsed = ada_parse_statements(items, i + 1, re.compile(r"^end\s+loop\s*;$", re.I))
            if parsed is None or parsed[1] >= len(items):
                return None
            out.append(("loop", n, text, parsed[0]))
            i = parsed[1] + 1
        elif re.match(r"^(begin|elsif|else|end|when)\b", text, re.I):
            return None
        else:
            out.append(("simple", n, text))
            i += 1
    return out, i


def ada_procedure_body(lines, start, end):
    """(declarations [(n, text)], statements) of the procedure whose header is on line `start` and whose
    `end <name>;` is on line `end`, or None."""
    items = ada_logical_lines(lines, start + 2, end)
    begin = next((k for k, (_, t) in enumerate(items) if re.match(r"^begin$", t, re.I)), None)
    if begin is None or any(re.match(r"^(procedure|function)\b", t, re.I) for _, t in items[:begin]):
        return None
    parsed = ada_parse_statements(items, begin + 1, re.compile(r"^end\s+\w+\s*;$", re.I))
    if parsed is None or parsed[1] != len(items) - 1:
        return None
    return items[:begin], parsed[0]


def _writes_result(text):
    """A simple statement writes `result`: an assignment to it or a part of it, or a call that passes it."""
    return re.match(r"^result\b(\.\w+)?\s*:=", text, re.I) is not None or \
        re.search(r"[(,]\s*result\s*[,)]", text, re.I) is not None


def ada_last_writers(statements, state):
    """Forward over a statement list: the set of possible last writers of `result` (("call", n, text, asserted)
    for a simple statement that writes it, "START" when no write on some path, "UNKNOWN" when not understood)."""
    state = set(state)
    for k, st in enumerate(statements):
        kind = st[0]
        if kind == "simple":
            if _writes_result(st[2]):
                nxt = statements[k + 1] if k + 1 < len(statements) else None
                asserted = bool(nxt and nxt[0] == "simple" and ADA_ASSERT_SUCCESS.match(nxt[2]))
                state = {("call", st[1], st[2], asserted)}
        elif kind == "if":
            new = set()
            for cond, body in st[2]:
                if _mentions(cond, "result") and not re.match(r"^(els)?if\s+result\.Success\s+then$", cond, re.I):
                    return {"UNKNOWN"}
                new |= ada_last_writers(body, state)
            new |= ada_last_writers(st[3], state) if st[3] is not None else state
            state = new
        elif kind == "case":
            if not st[2]:
                return {"UNKNOWN"}
            state = set().union(*(ada_last_writers(body, state) for body in st[2]))
        elif kind == "block":
            if _mentions(st[2], "result"):
                return {"UNKNOWN"}
            state = ada_last_writers(st[3], state)
        elif kind == "loop":
            # a write inside a loop is not followed (a second iteration is no first patch)
            if any(_mentions(t, "result") for t in _texts(st[3])) or _mentions(st[2], "result"):
                return {"UNKNOWN"}
        else:
            return {"UNKNOWN"}
    return state


def _texts(statements):
    """Every text of a statement tree (headers, conditions, declarations, simple statements)."""
    for st in statements:
        if st[0] in ("simple", "jump"):
            yield st[2]
        elif st[0] == "if":
            for cond, body in st[2]:
                yield cond
                yield from _texts(body)
            if st[3] is not None:
                yield from _texts(st[3])
        elif st[0] == "case":
            for body in st[2]:
                yield from _texts(body)
        elif st[0] in ("block", "loop"):
            yield st[2]
            yield from _texts(st[3])


# position of the ref (`det`) among the arguments of the RTL Acn_PatchDet_* procedures (ADA_RTL2 adaasn1rtl-encoding-acn.ads)
ADA_PATCH_REF_POSITION = {"acn_patchdet_ia5string_fixsize": 3, "acn_patchdet_bits": 4}
ADA_PATCH_ARITY = {"acn_patchdet_ia5string_fixsize": 5, "acn_patchdet_bits": 6, "acn_patchdet_constsize": 5,
                   "acn_patchdet_twoscomplement_constsize": 5, "acn_patchdet_bcd_constsize": 5,
                   "acn_patchdet_uint_ascii_constsize": 5, "acn_patchdet_int_ascii_constsize": 5,
                   "acn_patchdet_twoscomplement_le": 5}


def _patch_ref(call):
    """The ref argument (lower case) of an Acn_PatchDet_* call whose last argument is `result`, or None."""
    name = call[0].split(".")[-1].lower()
    args = call[1]
    if len(args) != ADA_PATCH_ARITY.get(name, 4) or args[-1].lower() != "result":
        return None
    return args[ADA_PATCH_REF_POSITION.get(name, 2)].lower()


# arity of the RTL Acn_InitDet_* procedures (bs, det [, nBits / nChars]); the ref is always argument 2
ADA_INITDET_ARITY = {"acn_initdet_constsize": 3, "acn_initdet_twoscomplement_constsize": 3, "acn_initdet_bits": 3,
                     "acn_initdet_ia5string_fixsize": 3}


def _initdet_ref(call):
    """The ref argument (lower case) of an Acn_InitDet_* call, or None."""
    name = call[0].split(".")[-1].lower()
    if not name.startswith("acn_initdet_") or len(call[1]) != ADA_INITDET_ARITY.get(name, 2):
        return None
    return call[1][1].lower()


def _call(text):
    """(callee name, [arguments]) of a call statement, or None."""
    match = ADA_CALL.match(text)
    if not match:
        return None
    depth = 0
    for char in match[2]:
        depth += {"(": 1, ")": -1}.get(char, 0)
        if depth < 0:
            return None
    return match[1], split_args(match[2])


def _procedures(lines):
    """{name: (header line, end line)} of the procedure bodies of a source (cached per source)."""
    key = id(lines)
    if _PROCEDURES_CACHE and _PROCEDURES_CACHE[0][0] == key and _PROCEDURES_CACHE[0][1] is lines:
        return _PROCEDURES_CACHE[0][2]
    found = {}
    for start, end, name in ada_procedure_regions(lines):
        found.setdefault(name.lower(), []).append((start, end))
    _PROCEDURES_CACHE[:] = [(key, lines, found)]
    return found


_PROCEDURES_CACHE = []


def _formals(lines, start):
    """[(name, is ref)] of the formal parameters of the single-line procedure header on line `start`."""
    match = re.match(r"^\s*procedure\s+\w+\s*\((.*)\)\s*$", ada_code(lines[start - 1]), re.I)
    if not match:
        return None
    out = []
    for part in match[1].split(";"):
        names = [x.strip() for x in part.split(":")[0].split(",")]
        out += [(x, ADA_REF_FORMAL.search(part) is not None) for x in names]
    return out


def _body_of(lines, name):
    """(header line, formals, declarations, statements) of the only procedure body `name` (unqualified, or
    qualified with nothing) in the source, or None."""
    if "." in name:
        return None
    regions = _procedures(lines).get(name.lower(), [])
    if len(regions) != 1:
        return None
    start, end = regions[0]
    formals = _formals(lines, start)
    body = ada_procedure_body(lines, start, end)
    if formals is None or body is None:
        return None
    return start, formals, body[0], body[1]


def _only_initdet(lines, name, index):
    """The procedure `name` of this source uses its formal number `index` (a ref) only as the ref of
    Acn_InitDet_* calls (which leave it unset: `Post => det.Is_Set = False`)."""
    callee = _body_of(lines, name)
    if callee is None or index >= len(callee[1]) or not callee[1][index][1]:
        return False
    formal = callee[1][index][0]
    if any(_mentions(t, formal) for _, t in callee[2]):
        return False
    for text in _texts(callee[3]):
        if not _mentions(text, formal):
            continue
        call = _call(text)
        if not call or not ADA_INITDET_CALL.match(text) or [a.lower() for a in call[1]].count(formal.lower()) != 1 \
                or _initdet_ref(call) != formal.lower():
            return False
    return True


def _first_patch_end(lines, name, args):
    """The call `name(args)` of a procedure of this source with ref formals, whose every possible last write of
    `result` is an Acn_PatchDet_*, and whose every Acn_PatchDet_* is at the top level of its body (or of a top-level
    declare block) on a ref formal that the body mentions in no other statement (its first patch, no path check, no
    loop). Returns the set of the patched formals' indexes, or None."""
    callee = _body_of(lines, name)
    if callee is None or len(callee[1]) != len(args):
        return None
    _, formals, declarations, statements = callee
    refs = {f.lower(): k for k, (f, is_ref) in enumerate(formals) if is_ref}
    if not refs or "result" not in [a.lower() for a in args] or \
            formals[[a.lower() for a in args].index("result")][0].lower() != "result":
        return None
    writers = ada_last_writers(statements, {"START"})
    if not writers or writers & {"START", "UNKNOWN"}:
        return None
    texts = list(_texts(statements))
    # every patch of the body: at its top level or in a top-level declare block (no path check, no loop), on a ref
    # formal that the body mentions nowhere else (the backend's closed list: an unguarded block of first patches)
    patches = [st for st in statements if st[0] == "simple" and ADA_PATCH_CALL.match(st[2])] + \
        [x for st in statements if st[0] == "block" for x in st[3] if x[0] == "simple" and ADA_PATCH_CALL.match(x[2])]
    if sum(1 for t in texts if ADA_PATCH_CALL.match(t)) != len(patches) or not patches:
        return None
    patched = set()
    for _, n, text in patches:
        call = _call(text)
        ref = _patch_ref(call) if call else None
        if ref is None or ref not in refs or sum(_mentions(t, ref) for t in texts) != 1 or \
                any(_mentions(t, ref) for _, t in declarations):
            return None
        patched.add(refs[ref])
    for _, n, text, _ in writers:
        if not ADA_PATCH_CALL.match(text):
            return None
    return patched


def _post_states_success(sources, file_name, callee):
    """The declaration of procedure `callee` (`Pkg.Name`: in pkg.ads; `Name`: in the spec or body of `file_name`)
    has a contract whose `Post` starts with the conjunct `result.Success` (the encoder's contract states its
    success). sources: {file name: lines} of the unit."""
    if not sources or not file_name:
        return False
    parts = callee.split(".")
    stem = file_name.rsplit(".", 1)[0]
    if len(parts) == 1:
        files = [stem + ".ads", file_name]
    else:
        files = ["-".join(parts[:-1]).lower() + ".ads"]
    found = []
    for f in files:
        lines = sources.get(f)
        if lines is None:
            continue
        for n, line in enumerate(lines):
            if not re.match(r"^\s*procedure\s+" + re.escape(parts[-1]) + r"\s*\(", ada_code(line), re.I):
                continue
            text = ""
            for k in range(n, min(n + 40, len(lines))):
                code = ada_code(lines[k]).strip()
                if k > n and re.match(r"^is$", code, re.I):
                    text = None
                    break
                text += " " + code
                if code.endswith(";"):
                    break
            if text is not None:
                found.append(text)
    return bool(found) and all(re.search(r"\bPost\s*=>\s*result\.Success\s*(\band\b|[,;])", t, re.I) for t in found)


def cov013_ada(lines, first, sources=None, file_name=None):
    """ASN1SCC-COV-013: the decision on line `first` is `if result.Success then` (no elsif / else) at the top level
    of a procedure body (no loop around it) that guards Acn_PatchDet_* calls of the procedure's own ref formals,
    and on every path to it the last write of `result` is
      (a) a call followed by `pragma Assert (result.Success);` (a contract that states the success), or
      (b) a call of a procedure of this source whose own last writes of `result` are first patches of its ref
          formals (_first_patch_end), where the caller passes for each such formal a distinct local of its own,
          declared `(others => <>)`, that it mentions elsewhere only as the ref of calls of procedures of this
          source that only Acn_InitDet_* it (_only_initdet), and passes no ref twice in the call;
    so the FALSE outcome cannot happen (RTL: a PatchDet of an unset ref succeeds; InitDet leaves it unset).
    A call not followed by the Assert counts as (a) when its declaration's Post starts with `result.Success`
    (_post_states_success; needs the unit's sources). A local may also be the ref of a direct Acn_InitDet_* call."""
    if not re.match(r"^if\s+result\.Success\s+then$", ADA_ANNOTATE.sub("", ada_code(lines[first - 1])).strip(), re.I):
        return False
    region = next(((s, e) for s, e, _ in ada_procedure_regions(lines) if s < first < e), None)
    if region is None:
        return False
    body = ada_procedure_body(lines, *region)
    if body is None:
        return False
    declarations, statements = body
    index = next((k for k, st in enumerate(statements) if st[0] == "if" and st[1] == first), None)
    if index is None:
        return False
    # the closed list: the check guards the PatchDet calls of the procedure's own ref formals (an --acn-v2
    # specialised encoder), nothing else
    formals = _formals(lines, region[0]) or []
    own_refs = {f.lower() for f, is_ref in formals if is_ref}
    guarded = statements[index]
    if len(guarded[2]) != 1 or guarded[3] is not None:
        return False
    patches = [_call(t) for t in _texts(guarded[2][0][1]) if ADA_PATCH_CALL.match(t)]
    if not patches or any(c is None or _patch_ref(c) not in own_refs for c in patches):
        return False
    before = statements[:index]
    if any(st[0] == "jump" for st in before) or any(re.match(r"^(return|goto|exit)\b", t, re.I) for t in _texts(before)):
        return False
    writers = ada_last_writers(before, {"START"})
    if not writers or writers & {"START", "UNKNOWN"}:
        return False
    locals_ = {m[1].lower() for _, t in declarations for m in [ADA_REF_DECL.match(t)] if m}
    all_texts = list(_texts(statements))
    for _, n, text, asserted in writers:
        call = _call(text)
        if call and (asserted or _post_states_success(sources, file_name, call[0])):
            continue
        if not call:
            return False
        name, args = call
        patched = _first_patch_end(lines, name, args)
        callee = _body_of(lines, name) if patched is not None else None
        if callee is None:
            return False
        ref_args = [args[k].lower() for k, (_, is_ref) in enumerate(callee[1]) if is_ref]
        if len(set(ref_args)) != len(ref_args):
            return False
        for k in patched:
            actual = args[k].lower()
            if actual not in locals_ or sum(_mentions(t, actual) for _, t in declarations) != 1:
                return False
            for other in all_texts:
                if other is text or not _mentions(other, actual):
                    continue
                other_call = _call(other)
                if not other_call:
                    return False
                if ADA_INITDET_CALL.match(other) and [a.lower() for a in other_call[1]].count(actual) == 1 \
                        and _initdet_ref(other_call) == actual:
                    continue
                positions = [j for j, a in enumerate(other_call[1]) if a.lower() == actual]
                if len(positions) != 1 or not _only_initdet(lines, other_call[0], positions[0]):
                    return False
            if sum(1 for t in all_texts if t is text) != 1 or [a.lower() for a in args].count(actual) != 1:
                return False
    return True


def decision_proven(language, lines, first, missing, sources=None, file_name=None):
    """ASN1SCC-COV-002, decision form: the charIndex guard right after
    BitStream_DecodeConstraintWholeNumber(.., &charIndex, 0, N) can never be TRUE,
    so neither its TRUE outcome nor the independence pairs of its range conditions
    can be exercised. ASN1SCC-COV-013 (Ada): the FALSE outcome of a result check after proved
    last writes (cov013_ada), only on a line inside a COV-013 region; `missing` is "FALSE" for the
    decision row and "condition" for its MC/DC condition rows."""
    if language != "c":
        # evaluated only inside a COV-013 region (the region's line carries the marker): never proved but unmarked
        return "ASN1SCC-COV-013" if missing in ("FALSE", "condition") and "ASN1SCC-COV-013" in lines[first - 1] \
            and cov013_ada(lines, first, sources, file_name) else ""
    if missing == "FALSE":
        return ""
    match = CHAR_GUARD.search(lines[first - 1])
    if match and decoded_range(lines, first, "charIndex") == (0, int(match[1])):
        return "ASN1SCC-COV-002"
    return ""


def track(kind, label, missing):
    """Candidate track of plan §4 for a missing outcome (a hint, not a claim)."""
    if label == "charIndex guard":
        return "T4"
    if kind == "equal":
        return "T1 (unequal pairs)"
    if kind == "validate":
        return "T2 (invalid values)"
    if label in {"errcode select", "ret select", "ret check", "ret and no error code", "loop with ret"} \
            and missing == "FALSE":
        return "T1/T3 (failing decode)" if kind.endswith("decode") else "T4/T5 (encode cannot fail)"
    if label == "validity call":
        return "T2 (invalid values)"
    return "?"


def config_name(run):
    """classifyStatements.configuration, with '/pusc' for the PUS-C cohort."""
    name, language = configuration(run)
    config = json.loads((run / "manifest.json").read_text())["configuration"]
    if config.get("pusc_units"):
        name = re.sub(r"/acn$", "", name) + "/pusc"
    return name, language


def classify(run):
    name, language = config_name(run)
    decision_rows, mcdc_rows, units = [], [], []
    for record in map(json.loads, (run / "units.jsonl").read_text().splitlines()):
        work = run / record["directory"] / "work"
        exempt = bool(record.get("legacy_line_gate_exempt"))
        entry = {"config": name, "unit": record["unit"], "status": record["status"], "exempt": exempt,
                 "decisions": 0, "decisions_covered": 0, "conditions": 0, "conditions_covered": 0}
        for file_name, data in record.get("files", {}).items():
            if data["component"] != "codec" or "decision" not in data:
                continue
            for key, prefix in (("decision", "decisions"), ("mcdc", "conditions")):
                if key in data:
                    entry[prefix] += data[key]["counts"]["total"]
                    entry[prefix + "_covered"] += data[key]["counts"]["covered"]
            lines = (work / file_name).read_text(errors="replace").splitlines()
            starts = function_starts(lines, "c" if language == "c" else "Ada")
            unit_sources = None
            if language != "c":
                # ASN1SCC-COV-013 reads the contracts of called encoders in the unit's specs
                unit_sources = {p.name: p.read_text(errors="replace").splitlines()
                                for p in (work / file_name).parent.iterdir() if p.suffix in {".ads", ".adb"}}

            def base(decision):
                first = int(decision["spans"][0]["num"])
                src = lines[first - 1].strip()
                function = enclosing(starts, first)
                return first, {"config": name, "unit": record["unit"], "exempt": exempt, "file": file_name,
                               "line": first, "function": function, "function_kind": function_kind(function),
                               "construct": construct(src),
                               "shape": "single" if len(decision["conditions"]) <= 1 else "compound",
                               "conditions": len(decision["conditions"]), "src": src[:200]}

            for decision in data["decision"]["decisions"]:
                if decision["status"] not in {"!", "-"}:
                    continue
                first, row = base(decision)
                row["missing"] = missing_outcome(decision)
                row["proven"] = decision_proven(language, lines, first, row["missing"], unit_sources, Path(file_name).name)
                row["exempted"] = decision.get("exempted")
                row["track"] = track(row["function_kind"], row["construct"], row["missing"])
                decision_rows.append(row)
            for decision in data.get("mcdc", {}).get("decisions", []):
                if decision["status"] == ".":
                    continue
                for condition in decision["conditions"]:
                    if condition["status"] == "+":
                        continue
                    first, row = base(decision)
                    row["condition"] = condition["text"][:80]
                    row["missing"] = ("independence pair" if condition["status"] == "-" else
                                      "decision outcome" if decision["status"] in {"-", "!"} or
                                      decision["messages"] else "not evaluated")
                    row["proven"] = decision_proven(language, lines, first, "condition", unit_sources, Path(file_name).name)
                    row["exempted"] = decision.get("exempted")
                    mcdc_rows.append(row)
        units.append(entry)
    return name, decision_rows, mcdc_rows, units


def exemption_mismatches(rows):
    """Rows where the exemption region (GNATcoverage) and the classifier's check of the
    documented precondition disagree; runs without the `exempted` field are not checked."""
    return [r for r in rows if r["exempted"] is not None and bool(r["exempted"]) != bool(r["proven"])]


def write_csv(path, rows):
    with path.open("w", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=list(rows[0]) if rows else ["config"])
        writer.writeheader()
        writer.writerows(rows)


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("runs", nargs="+", type=Path, help="measurement directories (with units.jsonl)")
    ap.add_argument("--outdir", type=Path, required=True)
    ap.add_argument("--top", type=int, default=25)
    args = ap.parse_args(argv)
    args.outdir.mkdir(parents=True, exist_ok=False)
    decisions, conditions, units, configs = [], [], [], []
    for run in args.runs:
        name, d, m, u = classify(run)
        configs.append(name)
        decisions += d
        conditions += m
        units += u
    write_csv(args.outdir / "uncovered-decisions.csv", decisions)
    write_csv(args.outdir / "uncovered-conditions.csv", conditions)
    write_csv(args.outdir / "units.csv", units)

    report = ["# Uncovered generated-code decisions and MC/DC conditions", "",
              "Decision = control-flow decision of the `stmt+decision` report (both outcomes needed).",
              "MC/DC = condition of the `stmt+mcdc` report (independent influence needed; this report",
              "also counts Boolean expressions outside control flow). Source-pattern labels only,",
              "except `proven` (Docs/statement-coverage-exemptions.md, checked per decision).", "",
              "| configuration | scope | units ok | decisions covered / total | proven | covered or proven "
              "| MC/DC conditions covered / total | proven | covered or proven |",
              "|---|---|---:|---:|---:|---:|---:|---:|---:|"]
    summary = {}
    for name in configs:
        for scope, keep in (("all", lambda u: True), ("non-exempt", lambda u: not u["exempt"]),
                            ("exempt", lambda u: u["exempt"])):
            ok = [u for u in units if u["config"] == name and keep(u) and u["status"] == "ok"]
            names = {u["unit"] for u in ok}
            values = {k: sum(u[k] for u in ok) for k in
                      ("decisions", "decisions_covered", "conditions", "conditions_covered")}
            values["decisions_proven"] = sum(1 for r in decisions if r["config"] == name and r["proven"]
                                             and r["unit"] in names and keep(r))
            values["conditions_proven"] = sum(1 for r in conditions if r["config"] == name and r["proven"]
                                              and r["unit"] in names and keep(r))
            values["units_ok"] = len(ok)
            summary[f"{name}|{scope}"] = values
            pct = lambda n, t: f"{100 * n / t if t else 0:.1f}%"
            d, dc, dp = values["decisions"], values["decisions_covered"], values["decisions_proven"]
            m, mc, mp = values["conditions"], values["conditions_covered"], values["conditions_proven"]
            report.append(f"| {name} | {scope} | {len(ok)} | {dc} / {d} ({pct(dc, d)}) | {dp} | {pct(dc + dp, d)} "
                          f"| {mc} / {m} ({pct(mc, m)}) | {mp} | {pct(mc + mp, m)} |")
    labels = [label for label, _ in CONSTRUCTS] + ["other"]
    for name in configs:
        mine = [r for r in decisions if r["config"] == name and not r["proven"]]
        report += ["", f"## {name}: unproven missing decision outcomes, construct x missing outcome", "",
                   table(Counter((r["construct"], r["missing"]) for r in mine), labels,
                         ["FALSE", "TRUE", "never evaluated"], "construct", "missing")]
        fkinds = sorted({r["function_kind"] for r in mine})
        report += ["", f"## {name}: unproven missing decision outcomes, function kind x construct", "",
                   table(Counter((r["function_kind"], r["construct"]) for r in mine), fkinds, labels,
                         "function kind", "construct")]
        report += ["", f"## {name}: candidate track of the unproven missing decision outcomes", "",
                   "| track | decisions |", "|---|---:|"]
        report += [f"| {t} | {n} |" for t, n in Counter(r["track"] for r in mine).most_common()]
        cmine = [r for r in conditions if r["config"] == name and not r["proven"]]
        report += ["", f"## {name}: unproven MC/DC conditions, decision shape x reason", "",
                   table(Counter((r["shape"], r["missing"]) for r in cmine), ["single", "compound"],
                         ["decision outcome", "independence pair", "not evaluated"], "decision shape", "reason")]
    patterns = Counter((r["function_kind"], r["construct"], r["missing"],
                        re.sub(r"\b[A-Z][A-Za-z0-9_]*_([A-Za-z0-9_]+)\b", "<ID>", r["src"])[:90])
                       for r in decisions if not r["proven"])
    report += ["", f"## Top {args.top} decision patterns (all configurations, identifiers masked)", "",
               "| function kind | construct | missing | pattern | count |", "|---|---|---|---|---:|"]
    report += [f"| {f} | {c} | {m} | `{p.replace('|', '/')}` | {n} |"
               for (f, c, m, p), n in patterns.most_common(args.top)]
    compound = Counter((r["function_kind"], r["construct"],
                        re.sub(r"\b[A-Z][A-Za-z0-9_]*_([A-Za-z0-9_]+)\b", "<ID>", r["src"])[:90])
                       for r in conditions if r["shape"] == "compound" and r["missing"] == "independence pair"
                       and not r["proven"])
    report += ["", f"## Top {args.top} compound decisions without MC/DC (independence pair missing)", "",
               "| function kind | construct | pattern | conditions |", "|---|---|---|---:|"]
    report += [f"| {f} | {c} | `{p.replace('|', '/')}` | {n} |" for (f, c, p), n in compound.most_common(args.top)]
    (args.outdir / "report.md").write_text("\n".join(report) + "\n")
    (args.outdir / "summary.json").write_text(json.dumps({"configurations": summary}, indent=2,
                                                         sort_keys=True) + "\n")
    print(args.outdir / "report.md")
    mismatches = exemption_mismatches(decisions + conditions)
    if mismatches:
        write_csv(args.outdir / "exemption-mismatches.csv", mismatches)
        print(f"{len(mismatches)} decisions / conditions where exemption region and classifier disagree: "
              f"{args.outdir / 'exemption-mismatches.csv'}", file=sys.stderr)
    return 1 if mismatches else 0


if __name__ == "__main__":
    sys.exit(main())
