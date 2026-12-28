#!/usr/bin/env python3
"""-icdPdus corpus oracle and the corpus build without an encoding flag (Issues 379, 374).

-icdPdus generates only the functions the PDUs reach through the recorded call edges
(DAstConstruction.calculateFunctionToBeGenerated -> callersSet): a missing edge makes the output not build.
Several PDUs at once mask a missing edge (another root reaches the callee), so every run selects ONE PDU name
(every module that defines the name is a root, and every one is checked):
  - per corpus file of test-cases/acn: the last type assignment without ACN parameters that names another type
    assignment, else the last one without ACN parameters;
  - per group of v4Tests/coverage/pusc-units.json (--pusc K): K TC- / TM- type assignments (else ones that name
    another type assignment, else any), never NULL, never ACN-parameterised, chosen by a hash of (group, name).

The plan (--list) covers EVERY corpus .asn1 file and (with --pusc) EVERY pusc-units.json group, in every
configuration; each row is planned as
  run         generate + check (status OK / FAIL / XFAIL / XPASS / TIMEOUT / ERROR);
  error:<why> GRAMMAR_ERROR: generation must fail with the listed diagnostic (XFAIL), else FAIL / XPASS;
  skip:<why>  not run, for a reason the plan states (status SKIP): first-line markers as the regression (ACNV2_ONLY
              skips the legacy -ACN configurations, C_ONLY the Ada ones, ADA_BITSTRING_ALIGNMENT the C ones), the
              00-ExpectToFail folder, the no-encoding configurations for PUS-C, and NO_PICK (an input without an
              eligible PDU, with its reason; an entry whose input now has a pick, or that names no input, stops the
              plan: remove it).

Configurations (CONFIGS; the CI set = DEFAULT_CONFIGS):
  icd       -icdPdus P + an encoding: every body compiles, then a main that takes the address of the PDU's own
            functions in every module defining P -- init, validator (not for NULL), _Equal with -equal, each requested
            codec -- is linked (C: gcc -Wall -Werror; Ada: gnatmake, bind + link); a run that would check no codec of
            its encoding is FAIL;
  icd-atc   -icdPdus P -atc, no encoding, no -equal (the only legs where a missing Equal edge shows): the PDU's
            init and validator must be declared in every defining module, the automatic tests build (C: gcc -Wall
            -Werror, Ada: make) and run at least one test (a NO_AUTOMATIC_TEST_CASES file is built, not run);
  noenc     no -icdPdus, -equal -atc, no encoding flag (Issue 374): make, the automatic tests run at least one
            test (NO_AUTOMATIC_TEST_CASES: built only, as the regression's bNoAtc).

Verdict (a pass needs positive evidence): a failing run must be listed in EXPECTED with the exact functions its
failure is about; it is XFAIL only when its status is FAIL (never TIMEOUT / ERROR), generation succeeded, and every
diagnostic line of the run names one of those functions as not declared / undefined (and each of them is named);
else FAIL. A listed run that passes is XPASS ("remove its EXPECTED entry"). Exit 1 on FAIL / XPASS / TIMEOUT /
ERROR, or when nothing was checked. For each unexpected failure of an -icdPdus run the same configuration is
generated once more without -icdPdus (control, diagnostic only; the verdict stays FAIL):
  ctl=ok    it builds without -icdPdus: a call edge is missing (see -icdPdus in q/CLAUDE.md / Issue 379);
  ctl=fail  it fails without -icdPdus too: not a closure defect, but this configuration is built only here.
--control (local comparison: every run without -icdPdus) reports OK / FAIL only: no EXPECTED, no XPASS.

  icdPdusOracle.py [--configs a,b] [--shard k/N] [-j N] [--pusc K] [--out DIR] [--results FILE.tsv]
                   [--list] [--filter REGEX] [--keep] [--control] [--self-test]
Reproduce one failing run: icdPdusOracle.py --configs <config> [--pusc 1] --filter '^<case>$' --out d --keep.
ASN1SCC overrides the compiler (executable or .dll). Results: one tab-separated row per planned row (config case
pdu status seconds message note). CI: v4Tests/scripts/ciPlan.py runs the shards (ORACLE_SHARDS), writes the plan of
every shard into expected.tsv and checks in its summary that each shard reported exactly its planned rows."""

import argparse
import concurrent.futures
import hashlib
import json
import os
import re
import shutil
import signal
import subprocess
import sys
import tempfile
import time

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.environ.get("ICD_ORACLE_REPO") or os.path.dirname(os.path.dirname(HERE))
CORPUS = os.path.join(REPO, "v4Tests", "test-cases", "acn")
PUSC = os.path.join(REPO, "PUSCInteropTest", "asn1-pusc-lib-asn1CompilerTestInput")
PUSC_GROUPS = os.path.join(REPO, "v4Tests", "coverage", "pusc-units.json")
DEFAULT_COMPILER = os.path.join(REPO, "asn1scc", "bin", "Debug", "net10.0", "asn1scc")
COMMON = ["-typePrefix", "ASN1SCC_", "-renamePolicy", "3", "-fp", "AUTO"]
PREFIX = "ASN1SCC_"
CONTROL_CAP = 20     # control runs per shard (only after unexpected failures)
GEN_TIMEOUT, BUILD_TIMEOUT, RUN_TIMEOUT = 900, 900, 600

STATUSES = ("OK", "SKIP", "XFAIL", "FAIL", "XPASS", "TIMEOUT", "ERROR")   # closed set (ciPlan.py checks it)
BAD = ("FAIL", "XPASS", "TIMEOUT", "ERROR")

# name: (language, flags, encodings whose PDU codecs are required, kind)
CONFIGS = {
    "c-atc":           ("c",   ["-atc"], [], "icd-atc"),
    "ada-atc":         ("Ada", ["-atc"], [], "icd-atc"),
    # -equal on the uPER + ACN legs: the -equal -icdPdus path (every _Equal printed, Maxime's flags); Issue 251
    # (Ada package body) stays visible in the Ada legs without -equal
    "c-eq-uper-acn":   ("c",   ["-equal", "-uPER", "-ACN"], ["uper", "acn"], "icd"),
    "ada-eq-uper-acn": ("Ada", ["-equal", "-uPER", "-ACN"], ["uper", "acn"], "icd"),
    "c-acnv2":         ("c",   ["-ACN", "--acn-v2"], ["acn"], "icd"),
    "ada-acnv2":       ("Ada", ["-ACN", "--acn-v2"], ["acn"], "icd"),
    "c-xer":           ("c",   ["-XER"], ["xer"], "icd"),
    "ada-xer":         ("Ada", ["-XER"], ["xer"], "icd"),
    "c-noenc":         ("c",   ["-equal", "-atc"], [], "noenc"),
    "ada-noenc":       ("Ada", ["-equal", "-atc"], [], "noenc"),
    # not in the CI set (no detection beyond c-eq-uper-acn on the master data of cycle i379d): local use
    "c-ig-eq-acn":     ("c",   ["-ig", "-equal", "-ACN"], ["acn"], "icd"),
}
DEFAULT_CONFIGS = [c for c in CONFIGS if c != "c-ig-eq-acn"]

# Expected failures: (config, case) -> (the functions the failure is about, without the type prefix; reason).
_I380 = "Issue 380: the Ada 11c test test_case_constraint_site_* calls the referenced type's validator, which the " \
        "Ada merged validator does not call (AlwaysValid), so -icdPdus does not generate it"
EXPECTED = {
    ("ada-atc", "05b-ObjectIdentifier/008"): (["Ch3_IsConstraintValid"], _I380),
    ("ada-atc", "09-CHOICE/011"): (["T_Thing_IsConstraintValid"], _I380),
    ("ada-atc", "09-CHOICE/014"): (["T_Thing_IsConstraintValid"], _I380),
    ("ada-atc", "09-CHOICE/026"): (["Ch_IsConstraintValid"], _I380),
    ("ada-atc", "09-CHOICE/036c"): (["C3_IsConstraintValid"], _I380),
    ("ada-atc", "20-WithComponents/009"): (["Thing_IsConstraintValid"], _I380),
    ("ada-atc", "20-WithComponents/018"): (["Ch3_IsConstraintValid"], _I380),
    ("ada-atc", "24-DEDUCED-SIZE/009"): (["T_Thing_IsConstraintValid"], _I380),
}
# expected-error files (no --TCLS / --TCFS line): generation fails in every configuration with this diagnostic
GRAMMAR_ERROR = {"17-Parameterazation/05": (r"error: Expecting a 'Integer' value", "expected-error case"),
                 "20-WithComponents/007": (r"error: Duplicate definition: optionalItem1", "expected-error case"),
                 "22-modules/003": (r"error: No type assignment with name MyPDU exists \(or exported\) in module "
                                    r"RENAMED-MODULE", "renamed module import not supported (expected-error case)")}
# expected generation errors of some configurations only: (config, case) -> (diagnostic, reason), judged as
# GRAMMAR_ERROR in those configurations, run normally in the others
_IF1 = ("--acn-v2 rejects a variable-width deferred INTEGER determinant (cycle if1, q/issues.md Issue 450; the file "
        "carries KNOWN_FAILURE(c,acn-v2) KNOWN_FAILURE(Ada,acn-v2))")
CONFIG_GRAMMAR_ERROR = {
    (c, "09-CHOICE/037b"): (r"error: --acn-v2: the INTEGER determinant 'd' is encoded with (a null-terminated ASCII "
                            r"encoding \(variable width\)|a uPER encoding of variable width)", _IF1)
    for c in ("c-acnv2", "ada-acnv2")}


def grammar_error(config, case):
    """The expected generation error of a planned row: (diagnostic, reason), or None."""
    return GRAMMAR_ERROR.get(case) or CONFIG_GRAMMAR_ERROR.get((config, case))


SKIP_FOLDERS = {"00-ExpectToFail": "expected-error cases of the regression (00-ExpectToFail)"}
# inputs (corpus case / PUSC/<group>) without an eligible PDU: reason (checked: stale entries stop the plan)
NO_PICK = {}

CODEC_SUFFIXES = {"uper": ["_Encode", "_Decode"], "acn": ["_ACN_Encode", "_ACN_Decode"],
                  "xer": ["_XER_Encode", "_XER_Decode"]}


class PlanError(Exception):
    pass


class Timeout(Exception):
    pass


def read(path):
    with open(path, encoding="utf-8", errors="replace") as f:
        return f.read()


def write(path, text):
    with open(path, "w", encoding="utf-8") as f:
        f.write(text)


# ---------------------------------------------------------------------------------------------------- ASN.1 parse
TOKEN = re.compile(r'"(?:[^"]|"")*"|\'[^\']*\'[BHbh]?|::=|\.\.\.?|[A-Za-z][A-Za-z0-9]*(?:-[A-Za-z0-9]+)*|\S')


def strip_asn1_comments(txt):
    txt = re.sub(r"/\*.*?\*/", " ", txt, flags=re.S)
    return re.sub(r"--[^\n]*", " ", txt)


def is_upper_ident(t):
    return re.fullmatch(r"[A-Z][A-Za-z0-9-]*", t) is not None


def is_lower_ident(t):
    return re.fullmatch(r"[a-z][A-Za-z0-9-]*", t) is not None


RESERVED = set("""ABSENT ABSTRACT-SYNTAX ALL APPLICATION AUTOMATIC BEGIN BIT BMPString BOOLEAN BY CHARACTER CHOICE
CLASS COMPONENT COMPONENTS CONSTRAINED CONTAINING DATE DATE-TIME DEFAULT DEFINITIONS DURATION EMBEDDED ENCODED
ENCODING-CONTROL END ENUMERATED EXCEPT EXPLICIT EXPORTS EXTENSIBILITY EXTERNAL FALSE FROM GeneralizedTime GeneralString
GraphicString IA5String IDENTIFIER IMPLICIT IMPLIED IMPORTS INCLUDES INSTANCE INSTRUCTIONS INTEGER INTERSECTION
ISO646String MAX MIN MINUS-INFINITY NOT-A-NUMBER NULL NumericString OBJECT ObjectDescriptor OCTET OF OID-IRI OPTIONAL
PATTERN PDV PLUS-INFINITY PRESENT PrintableString PRIVATE REAL RELATIVE-OID RELATIVE-OID-IRI SEQUENCE SET SETTINGS
SIZE STRING SYNTAX T61String TAGS TeletexString TIME TIME-OF-DAY TRUE TYPE-IDENTIFIER UNION UNIQUE UNIVERSAL
UniversalString UTCTime UTF8String VideotexString VisibleString WITH""".split())


def module_names(txt):
    """The module names of an ASN.1 text ('M [{oid}] DEFINITIONS')."""
    return re.findall(r"([A-Z][A-Za-z0-9-]*)\s*(?:\{[^}]*\}\s*)?DEFINITIONS\b", strip_asn1_comments(txt))


def parse_asn1_text(txt):
    """[(module, name, body tokens)] of the type assignments of one ASN.1 text, in order. Token based (no line
    anchors): module header 'M [{oid}] DEFINITIONS ... ::= BEGIN' ... 'END'; in a body every '::=' ends the start of
    an assignment: 'T ::=' a type assignment, 'v T ::=' a value assignment, 'T {..} ::=' a parameterised one."""
    toks = TOKEN.findall(strip_asn1_comments(txt))
    out, i, n = [], 0, len(toks)
    while i < n:
        if toks[i] != "DEFINITIONS":
            i += 1
            continue
        j = i - 1
        if j >= 0 and toks[j] == "}":
            depth = 0
            while j >= 0:
                depth += toks[j] == "}"
                depth -= toks[j] == "{"
                if depth == 0:
                    break
                j -= 1
            j -= 1
        module = toks[j] if j >= 0 else "?"
        k = i
        while k < n and not (toks[k] == "::=" and k + 1 < n and toks[k + 1] == "BEGIN"):
            k += 1
        body_start = k + 2
        end = body_start
        while end < n and toks[end] != "END":
            end += 1
        starts = []   # (start index, kind, name, '::=' index)
        for a in range(body_start, end):
            if toks[a] != "::=":
                continue
            if toks[a - 1] == "}":     # parameterised assignment
                b, depth = a - 1, 0
                while b > body_start:
                    depth += toks[b] == "}"
                    depth -= toks[b] == "{"
                    if depth == 0:
                        break
                    b -= 1
                starts.append((b - 1, "param", toks[b - 1], a))
            elif toks[a - 1] in RESERVED or (a - 2 >= body_start and is_lower_ident(toks[a - 2]) and
                                              not (a - 3 >= body_start and toks[a - 3] == "::=")):
                # 'v T ::=' (a value assignment; its type may be a reserved word: 'v OBJECT IDENTIFIER ::='), but
                # not 'red Pdu ::=' where 'red' is the whole value of the assignment before it
                starts.append((a - 2, "value", toks[a - 2], a))
            elif is_upper_ident(toks[a - 1]):
                starts.append((a - 1, "type", toks[a - 1], a))
        for x, (s, kind, name, a) in enumerate(starts):
            stop = starts[x + 1][0] if x + 1 < len(starts) else end
            if kind == "type":
                out.append((module, name, toks[a + 1:stop]))
        i = end + 1
    return out


def type_assignments(files):
    """[(module, name, 'ref'|'leaf', body tokens)]: ref = its definition names a type assignment of the input."""
    tas = [ta for fn in files for ta in parse_asn1_text(read(fn))]
    names = {n for _, n, _ in tas}
    return [(m, n, "ref" if any(t in names and t != n for t in body) else "leaf", body) for m, n, body in tas]


def is_null(body):
    return list(body) == ["NULL"]


def first_success_acn(asn1):
    """ACN text of the first --TCLS / --TCFS line (as regression/Program.fs prepareFolderAndFiles), or None."""
    with open(asn1, encoding="utf-8", errors="replace") as f:
        for line in f:
            line = line.rstrip("\r\n")
            if line.startswith("--TCLS"):
                return "-- Auto generated file\nTEST-CASE DEFINITIONS ::= BEGIN\n\n\t%s\nEND\n" % line[len("--TCLS"):]
            if line.startswith("--TCFS"):
                return read(os.path.join(os.path.dirname(asn1), line[len("--TCFS"):].strip()))
    return None


def is_acn_parameterised(acn_texts, name):
    """An ACN type assignment with parameters, 'T <INTEGER:k> [...]': it has no ACN codec of its own."""
    pat = re.compile(r"(?<![A-Za-z0-9_-])%s\s*<" % re.escape(name))
    return any(pat.search(t) for t in acn_texts)


def corpus_pick(path):
    tas = type_assignments([path])
    acn = first_success_acn(path)
    acns = [acn] if acn else []
    elig = [(n, k) for _, n, k, _ in tas if not is_acn_parameterised(acns, n)]
    refs = [n for n, k in elig if k == "ref"]
    return (refs or [n for n, _ in elig] or [None])[-1]


def pusc_picks(group, asn, acn, k):
    tas = type_assignments(asn)
    acns = [read(f) for f in acn]
    ok = [(n, kind) for _, n, kind, body in tas if not is_null(body) and not is_acn_parameterised(acns, n)]
    seen, cands = set(), []
    for rule in (lambda n, kind: re.match(r"T[CM]-", n), lambda n, kind: kind == "ref", lambda n, kind: True):
        cands = [n for n, kind in ok if rule(n, kind)]
        if cands:
            break
    cands = [n for n in cands if not (n in seen or seen.add(n))]
    return sorted(sorted(cands, key=lambda n: hashlib.sha256(f"379:{group}:{n}".encode()).hexdigest())[:k])


def corpus_files():
    out = []
    for d, _, xs in os.walk(CORPUS):
        for x in xs:
            rel = os.path.relpath(os.path.join(d, x), CORPUS).replace(os.sep, "/")
            if rel.endswith(".asn1"):
                out.append(rel)
    return sorted(out, key=lambda s: s.encode())


def marker_skip(marks, cfg):
    lang, flags, _, _ = CONFIGS[cfg]
    if "ACNV2_ONLY" in marks and "-ACN" in flags and "--acn-v2" not in flags:
        return "marker ACNV2_ONLY (legacy -ACN configuration)"
    if "C_ONLY" in marks and lang != "c":
        return "marker C_ONLY"
    if "ADA_BITSTRING_ALIGNMENT" in marks and lang != "Ada":
        return "marker ADA_BITSTRING_ALIGNMENT"
    return None


def plan(configs, pusc_k):
    """Every planned row: dict(config, case, pdu, plan, inputs) -- plan 'run' / 'error:<why>' / 'skip:<why>'."""
    rows, used_no_pick = [], set()

    def add(c, case, pdu, p, inputs):
        rows.append({"config": c, "case": case, "pdu": pdu, "plan": p, "inputs": inputs})

    for rel in corpus_files():
        case = rel[:-len(".asn1")]
        path = os.path.join(CORPUS, rel)
        folder = case.split("/")[0]
        if folder in SKIP_FOLDERS:
            for c in configs:
                add(c, case, None, "skip:" + SKIP_FOLDERS[folder], ("corpus", path))
            continue
        pdu = corpus_pick(path)
        if case in NO_PICK:
            used_no_pick.add(case)
            if pdu is not None:
                raise PlanError(f"NO_PICK entry {case}: the file now has an eligible PDU ({pdu}): remove the entry")
        marks = read(path).split("\n", 1)[0]
        for c in configs:
            kind = CONFIGS[c][3]
            why = marker_skip(marks, c)
            if grammar_error(c, case):
                add(c, case, None, "error:" + grammar_error(c, case)[1], ("corpus", path))
            elif why:
                add(c, case, None if kind == "noenc" else pdu, "skip:" + why, ("corpus", path))
            elif kind == "noenc":
                add(c, case, None, "run", ("corpus", path))
            elif pdu is None:
                if case not in NO_PICK:
                    raise PlanError(f"{case}: no eligible PDU (every type assignment ACN-parameterised or none "
                                    f"found): add a NO_PICK entry with the reason")
                add(c, case, None, "skip:no eligible PDU: " + NO_PICK[case], ("corpus", path))
            elif (c, case) in EXPECTED:
                add(c, case, pdu, "xfail:" + ",".join(EXPECTED[(c, case)][0]), ("corpus", path))
            else:
                add(c, case, pdu, "run", ("corpus", path))
    if pusc_k:
        with open(PUSC_GROUPS, encoding="utf-8") as f:
            groups = json.load(f)["groups"]
        for g in sorted(groups, key=lambda x: x.encode()):
            asn = [os.path.join(PUSC, u + ".asn1") for u in groups[g]]
            acn = [os.path.join(PUSC, u + ".acn") for u in groups[g] if os.path.exists(os.path.join(PUSC, u + ".acn"))]
            picks = pusc_picks(g, asn, acn, pusc_k)
            key = "PUSC/" + g
            if key in NO_PICK:
                used_no_pick.add(key)
                if picks:
                    raise PlanError(f"NO_PICK entry {key}: the group now has eligible PDUs: remove the entry")
                for c in configs:
                    add(c, key, None, "skip:no eligible PDU: " + NO_PICK[key], ("pusc", asn + acn))
                continue
            if not picks:
                raise PlanError(f"{key}: no eligible PDU: add a NO_PICK entry with the reason")
            for pdu in picks:
                for c in configs:
                    if CONFIGS[c][3] == "noenc":
                        add(c, f"{key}/{pdu}", None, "skip:no-encoding build of PUS-C not in the oracle (Issue 374 "
                                                     "is about the corpus)", ("pusc", asn + acn))
                    else:
                        add(c, f"{key}/{pdu}", pdu, "run", ("pusc", asn + acn))
    stale = [k for k in NO_PICK if k not in used_no_pick and (pusc_k or not k.startswith("PUSC/"))]
    stale += [k for k in GRAMMAR_ERROR if not os.path.exists(os.path.join(CORPUS, k + ".asn1"))]
    stale += [f"CONFIG_GRAMMAR_ERROR {k}" for k in CONFIG_GRAMMAR_ERROR
              if k[0] in configs and not os.path.exists(os.path.join(CORPUS, k[1] + ".asn1"))]
    planned_runs = {(r["config"], r["case"]) for r in rows if r["plan"].startswith("xfail:")}
    stale += [f"EXPECTED {k}" for k in EXPECTED if k[0] in configs and k not in planned_runs]
    if stale:
        raise PlanError("stale entries (no such input / not a planned run): " + ", ".join(map(str, stale)))
    return rows


def shard_of_rows(rows, n):
    """Shard index (0-based) of every case: every N-th input, all its configurations in the same shard."""
    cases = sorted({r["case"] for r in rows}, key=lambda c: c.encode())
    return {c: i % n for i, c in enumerate(cases)}


# ---------------------------------------------------------------------------------------------------- running
def run(cmd, cwd, log, timeout):
    """Run cmd in its own process group; on timeout kill the whole group (a test executable started by bash -c
    must not survive) and raise Timeout."""
    with open(log, "a", encoding="utf-8") as f:
        f.write("$ " + " ".join(cmd) + "\n")
        f.flush()
        p = subprocess.Popen(cmd, cwd=cwd, stdout=f, stderr=subprocess.STDOUT, start_new_session=True)
        try:
            return p.wait(timeout=timeout)
        except subprocess.TimeoutExpired:
            try:
                os.killpg(p.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            p.wait()
            f.write("TIMEOUT\n")
            raise Timeout(" ".join(cmd)[:200])


def c_ident(name):
    return PREFIX + name.replace("-", "_")


def suffixes(lang, encs, null, equal):
    return [("_Initialize" if lang == "c" else "_Init")] + ([] if null else ["_IsConstraintValid"]) + \
           (["_Equal"] if equal else []) + [s for e in encs for s in CODEC_SUFFIXES[e]]


def strip_c_comments(txt):
    return re.sub(r"//[^\n]*", " ", re.sub(r"/\*.*?\*/", " ", txt, flags=re.S))


def strip_ada_comments(txt):
    return re.sub(r"--[^\n]*", " ", txt)


ADA_PKG = re.compile(r"(?im)^\s*package\s+([A-Za-z0-9_.]+)\s+(?:is|with)\b")


def note(log, text):
    with open(log, "a", encoding="utf-8") as f:
        f.write(text + "\n")


def definitions(o, lang, pdu, modules, all_modules):
    """[(qualifier, type name, is NULL)] of every definition of the PDU name, taken from the generated output (C:
    the typedefs <prefix><T> / <prefix><Module>_<T> -- C names a type of a name another module already uses
    <Module>_<T>; Ada: the packages declaring type / subtype <prefix><T>), outside comments; or None after noting
    what is missing. Every module the parser found defining the name must have a definition in the output."""
    log = os.path.join(o, "build.log")
    if lang == "c":
        text = strip_c_comments("".join(read(os.path.join(o, h)) for h in sorted(os.listdir(o)) if h.endswith(".h")))
        defs = []
        for base in dict.fromkeys([c_ident(pdu)] + [c_ident(m + "_" + pdu) for m in all_modules]):
            b = re.escape(base)
            if re.search(r"(?:\}|\btypedef\b[^;{}]*?)\s*\b%s\s*(?:\[[^\]]*\]\s*)*;" % b, text):
                defs.append(("", base, re.search(r"\btypedef\s+NullType\s+%s\s*;" % b, text) is not None))
        if len(defs) < len(modules):
            note(log, f"PDU {pdu}: {len(modules)} defining modules ({', '.join(modules)}), {len(defs)} definitions in "
                      f"the generated headers ({', '.join(d[1] for d in defs) or 'none'})")
            return None
        return defs
    defs, pkg_of = [], {}
    base = c_ident(pdu)
    for ads in sorted(x for x in os.listdir(o) if x.endswith(".ads")):
        if ads.startswith(("adaasn1rtl", "board_config")):
            continue
        txt = strip_ada_comments(read(os.path.join(o, ads)))
        mm = ADA_PKG.search(txt)
        if not mm:
            continue
        pkg_of[mm.group(1).lower()] = mm.group(1)
        if re.search(r"(?im)^\s*(?:sub)?type\s+%s\b" % re.escape(base), txt):
            defs.append((mm.group(1), base, re.search(r"(?i)\bsubtype\s+%s\s+is\s+adaasn1rtl\.Asn1NullType\b"
                                                      % re.escape(base), txt) is not None))
    found = {d[0].lower() for d in defs}
    missing = [m for m in modules if m.replace("-", "_").lower() not in found]
    if missing:
        note(log, f"PDU {pdu}: no definition in the package of module(s) {', '.join(missing)}")
        return None
    return defs


def required_functions(o, lang, defs, encs, equal):
    """[(qualifier, function)] of every definition (validator not for a NULL one), or None after noting what is
    missing. Only declarations outside comments count."""
    log = os.path.join(o, "build.log")
    if lang == "c":
        text = strip_c_comments("".join(read(os.path.join(o, h)) for h in sorted(os.listdir(o)) if h.endswith(".h")))
    else:
        texts = {}
        for ads in sorted(x for x in os.listdir(o) if x.endswith(".ads")):
            txt = strip_ada_comments(read(os.path.join(o, ads)))
            mm = ADA_PKG.search(txt)
            if mm:
                texts[mm.group(1)] = txt
    out = []
    for q, base, null in defs:
        fns = [base + x for x in suffixes(lang, encs, null, equal)]
        if lang == "c":
            missing = [fn for fn in fns if not re.search(r"\b%s\s*\(" % re.escape(fn), text)]
        else:
            missing = [fn for fn in fns if not re.search(r"(?i)\b(procedure|function)\s+%s\b" % re.escape(fn), texts[q])]
        if missing:
            note(log, "PDU functions not declared" + (f" in {q}" if q else "") + ": " + " ".join(missing))
            return None
        out += [(q, fn) for fn in fns]
    return out


def check_c(o, funcs, std):
    """A main taking the address of each PDU function: an output without one does not compile / link."""
    hdrs = [h for h in sorted(os.listdir(o)) if h.endswith(".h") and not h.startswith("asn1crt")]
    write(os.path.join(o, "icd_main.c"),
          "".join(f'#include "{h}"\n' for h in hdrs) +
          "typedef void (*icd_fp)(void);\nstatic icd_fp const icd_fps[] = {\n" +
          "".join(f"    (icd_fp)&{fn},\n" for _, fn in funcs) +
          "};\nint main(void)\n{\n    return icd_fps[0] == 0;\n}\n")
    srcs = sorted(x for x in os.listdir(o) if x.endswith(".c"))
    return run(["gcc", std, "-Wall", "-Werror", "-I.", *srcs, "-o", "icd_main"], o, os.path.join(o, "build.log"),
               BUILD_TIMEOUT) == 0


def check_ada(o, funcs):
    log = os.path.join(o, "build.log")
    adbs = sorted(x for x in os.listdir(o) if x.endswith(".adb"))
    if run(["gnatmake", "-c", "-k", "-q", "-gnat2012", *adbs], o, log, BUILD_TIMEOUT) != 0:
        return False
    pkgs = []
    for ads in sorted(x for x in os.listdir(o) if x.endswith(".ads")):
        mm = ADA_PKG.search(strip_ada_comments(read(os.path.join(o, ads))))
        if mm and not ads.startswith(("adaasn1rtl", "board_config")):
            pkgs.append(mm.group(1))
    write(os.path.join(o, "icd_main.adb"),
          "".join(f"with {p};\n" for p in pkgs) + "with System;\nprocedure Icd_Main is\n" +
          "".join(f"   A{i} : constant System.Address := {p}.{fn}'Address;\n" for i, (p, fn) in enumerate(funcs)) +
          "   pragma Unreferenced (" + ", ".join(f"A{i}" for i in range(len(funcs))) + ");\n" +
          "begin\n   null;\nend Icd_Main;\n")
    return run(["gnatmake", "-q", "-gnat2012", "icd_main.adb"], o, log, BUILD_TIMEOUT) == 0


def run_tests(o, lang):
    """Run the automatic tests; at least one must run (an empty closure runs nothing and passes)."""
    log = os.path.join(o, "build.log")
    exe = "./mainprogram" if lang == "c" else "./obj_x86/debug/mainprogram"
    rc = run(["bash", "-c", f"ulimit -s unlimited; exec {exe} > run.log 2>&1"], o, log, RUN_TIMEOUT)
    txt = read(os.path.join(o, "run.log"))
    if rc == 0 and re.search(r"(?m)^All test cases \([1-9][0-9]*\) run successfully\.", txt):
        return True
    note(log, txt[-4000:] + "\n" + (f"automatic tests: exit code {rc}" if rc else "no automatic test ran"))
    return False


DIAG = re.compile(r": error: |undefined reference|^PDU functions not declared|^TIMEOUT$|^automatic tests: exit code|"
                  r"^no automatic test ran|^no codec|^PDU |" + r"(?i:fatal error|internal compiler error|killed|"
                  r"terminated|segmentation fault|core dumped|bug detected|storage_error|program_error|"
                  r"threw an exception|unhandled exception)")
# a crash of the compiler (a .NET exception) is ERROR, never FAIL / XFAIL: the oracle cannot judge that run
CRASH = re.compile(r"threw an exception|Unhandled exception|^\s+at \S+\(.*\)( in .*)?$", re.M)
MESSAGE_PATTERNS = [
    r"error:|undefined reference|is undefined|not declared|missing body|does not allow a body|TIMEOUT|^no codec|"
    r"threw an exception|Unhandled exception",
    r"automatic tests: exit code|no automatic test ran|(?i:failed)",
    r"(?i)\berror\b",
]


def log_lines(log_text):
    return [l.strip() for l in log_text.splitlines()
            if l.strip() and not l.startswith("$ ") and "will not be generated" not in l]


def failure_message(log_text):
    """The first line saying what failed: never a command line ('$ gcc ... -Werror'), never the compiler's
    'will not be generated' notes (type names may contain 'error')."""
    lines = log_lines(log_text)
    for pat in MESSAGE_PATTERNS:
        for l in lines:
            if re.search(pat, l):
                return l[:300]
    return "build failed"


def compiler_cmd(compiler):
    return ["dotnet", compiler] if compiler.endswith(".dll") else [compiler]


def prepare(row, o):
    """Work dir and input files; returns (files, extra flags, marker text)."""
    src, inp = row["inputs"]
    lang, flags, _, _ = CONFIGS[row["config"]]
    if src != "corpus":
        return inp, [], ""
    text = read(inp)
    extra = ["-adaBitStringAlignment"] if "ADA_BITSTRING_ALIGNMENT" in text.split("\n", 1)[0] and lang == "Ada" else []
    # as the regression: sample1.asn1 / sample1.acn (the .helpers include sample1.h)
    shutil.copy(inp, os.path.join(o, "sample1.asn1"))
    helpers = inp[:-len(".asn1")] + ".helpers"
    if os.path.isdir(helpers):
        for h in os.listdir(helpers):
            shutil.copy(os.path.join(helpers, h), o)
    files = ["sample1.asn1"]
    if "-ACN" in flags:
        acn = first_success_acn(inp)
        if acn is not None:
            write(os.path.join(o, "sample1.acn"), acn)
            files.append("sample1.acn")
    return files, extra, text


def execute(row, compiler, o, control):
    """Raw outcome of one planned run: (status OK / FAIL, generation ok). Raises Timeout."""
    cfg, pdu = row["config"], row["pdu"]
    lang, flags, encs, kind = CONFIGS[cfg]
    log = os.path.join(o, "build.log")
    files, extra, text = prepare(row, o)
    cmd = compiler_cmd(compiler) + ["-" + lang, *COMMON, *flags, *extra]
    if pdu and not control:
        cmd += ["-icdPdus", pdu]
    cmd += ["-o", o, *files]
    if run(cmd, o, log, GEN_TIMEOUT) != 0:
        if CRASH.search(read(log)):
            return "ERROR", False
        return "FAIL", False
    if row["plan"].startswith("error:"):
        return "OK", True
    std = "-std=c11"
    no_atc = "NO_AUTOMATIC_TEST_CASES" in text
    paths = [f if os.path.isabs(f) else os.path.join(o, f) for f in files]
    if kind == "noenc":
        ok = run(["make", "-s", "GNAT_STYLE=-gnatg"], o, log, BUILD_TIMEOUT) == 0 and (no_atc or run_tests(o, lang))
        return ("OK" if ok else "FAIL"), True
    asn1_paths = [p for p in paths if p.endswith(".asn1")]
    tas = type_assignments(asn1_paths)
    modules = list(dict.fromkeys(m for m, n, _, _ in tas if n == pdu))
    all_modules = list(dict.fromkeys(m for p in asn1_paths for m in module_names(read(p))))
    acn_texts = [read(p) for p in paths if p.endswith(".acn")]
    if "acn" in encs and is_acn_parameterised(acn_texts, pdu):
        note(log, f"no codec of {pdu} to check: it is ACN-parameterised (the pick rule excludes such PDUs)")
        return "FAIL", True
    defs = definitions(o, lang, pdu, modules, all_modules)
    funcs = None if defs is None else required_functions(o, lang, defs, encs, "-equal" in flags)
    if not funcs:
        if defs == []:
            note(log, f"PDU functions not declared: no definition of {pdu} in the generated output")
        return "FAIL", True
    if kind == "icd":
        ok = check_c(o, funcs, std) if lang == "c" else check_ada(o, funcs)
    elif lang == "c":
        srcs = sorted(x for x in os.listdir(o) if x.endswith(".c"))
        ok = run(["gcc", std, "-Wall", "-Werror", "-I.", *srcs, "-o", "mainprogram"], o, log,
                 BUILD_TIMEOUT) == 0 and (no_atc or run_tests(o, lang))
    else:
        ok = run(["make", "-s", "GNAT_STYLE=-gnatg"], o, log, BUILD_TIMEOUT) == 0 and (no_atc or run_tests(o, lang))
    return ("OK" if ok else "FAIL"), True


def explained(errs, i, explain):
    """errs[i] names one of the expected functions, or is GNAT's continuation 'error: possible misspelling of ...'
    of the explained diagnostic just before it on the same file:line."""
    if explain.search(errs[i]):
        return True
    m = re.match(r"([^:]+:\d+):\d+: error: possible misspelling of ", errs[i])
    return bool(m and i > 0 and explain.search(errs[i - 1]) and errs[i - 1].startswith(m.group(1) + ":"))


def judge(row, raw, gen_ok, log_text, control):
    """(status, note) of one planned run from its raw outcome. Pure: the self-test checks it."""
    key = (row["config"], row["case"])
    if raw in ("TIMEOUT", "ERROR") or control:
        return raw, ""
    if row["plan"].startswith("error:"):
        pat, why = grammar_error(row["config"], row["case"])
        errs = [l for l in log_lines(log_text) if DIAG.search(l)]
        if gen_ok:
            return "XPASS", "generation succeeds: remove its GRAMMAR_ERROR / CONFIG_GRAMMAR_ERROR entry"
        if errs and all(re.search(pat, l) for l in errs):
            return "XFAIL", why
        return "FAIL", f"generation fails differently from its GRAMMAR_ERROR entry ({pat!r})"
    if key not in EXPECTED:
        return raw, ""
    fns, reason = EXPECTED[key]
    if raw == "OK":
        return "XPASS", "passes: remove its EXPECTED entry"
    alt = "|".join(re.escape(PREFIX + f) for f in fns)
    explain = re.compile(r'error: "(%s)" (?:not declared in|is undefined)' % alt)
    errs = [l for l in log_lines(log_text) if DIAG.search(l)]
    named = {m.group(1) for l in errs for m in [explain.search(l)] if m}
    if gen_ok and errs and all(explained(errs, i, explain) for i in range(len(errs))) and \
            named == {PREFIX + f for f in fns}:
        return "XFAIL", reason
    return "FAIL", "fails differently from its EXPECTED entry (expected only: " + ", ".join(fns) + \
        " not declared / undefined)"


def one(row, compiler, root, control=False):
    cfg, case = row["config"], row["case"]
    o = os.path.join(root, "ctl" if control else "", cfg, work_name(case))
    t0 = time.time()
    res = {"config": cfg, "case": case, "pdu": row["pdu"], "dir": o, "note": "", "message": ""}
    if row["plan"].startswith("skip:") or (control and row["plan"].startswith("error:")):
        res.update(status="SKIP", message=row["plan"][len("skip:"):] if row["plan"].startswith("skip:")
                   else "control mode", seconds=0.0)
        return res
    shutil.rmtree(o, ignore_errors=True)
    os.makedirs(o)
    log = os.path.join(o, "build.log")
    gen_ok = False
    try:
        raw, gen_ok = execute(row, compiler, o, control)
        if raw == "ERROR":
            res["message"] = "compiler crashed: " + failure_message(read(log))
    except Timeout as e:
        raw = "TIMEOUT"
        res["message"] = "TIMEOUT: " + str(e)
    except Exception as e:   # a defect of the oracle itself: never a pass
        raw = "ERROR"
        res["message"] = f"oracle error: {type(e).__name__}: {e}"[:300]
    log_text = read(log) if os.path.exists(log) else ""
    status, why = judge(row, raw, gen_ok, log_text, control)
    if not res["message"] and status != "OK":
        res["message"] = ("" if gen_ok or row["plan"].startswith("error:") else "generation failed: ") + \
            failure_message(log_text)
    res.update(status=status, note=why, seconds=round(time.time() - t0, 2))
    return res


def work_name(case):
    """Collision-free folder name of a case id ('_' doubled, then '/' -> '_': A/B_C and A_B/C differ)."""
    return case.replace("_", "__").replace("/", "_")


def reproduce(r):
    pusc = " --pusc 1" if r["case"].startswith("PUSC/") else ""
    case = re.sub(r"([.^$*+?()|\[\]{}\\])", r"\\\1", r["case"])
    return (f"python3 v4Tests/scripts/icdPdusOracle.py --configs {r['config']}{pusc} "
            f"--filter '^{case}$' --out d --keep")


def control_note(row, compiler, root, keep):
    """Generate the failing run once more without -icdPdus (diagnostic only)."""
    c = one(row, compiler, root, control=True)
    if not keep:
        shutil.rmtree(c["dir"], ignore_errors=True)
    if c["status"] == "OK":
        return "ctl=ok: builds without -icdPdus, so a call edge is missing (-icdPdus closure, Issue 379)"
    flags = " ".join(CONFIGS[row["config"]][1])
    return (f"ctl=fail: fails without -icdPdus too ({c['status']}: {c['message'][:120]}): not a closure defect; "
            f"this configuration ({flags}) is built only here")


def pid_alive(pid):
    """A process that exists and is not a zombie. Without an init process (docker run without --init, Python as
    PID 1) a killed orphan stays a zombie (state Z) until someone reaps it: it no longer runs."""
    try:
        stat = read(f"/proc/{pid}/stat")
    except OSError:
        return False
    return stat[stat.rindex(")") + 2:].split()[0] != "Z"


def tsv_field(x):
    return re.sub(r"[\t\r\n]+", " ", str(x))


# ---------------------------------------------------------------------------------------------------- self-test
def self_test():
    """Fixtures for the verdict, the parser, the plan and the process-group timeout (cycle i379d, Codex review d)."""
    fails = []

    def check(what, got, want):
        if got != want:
            fails.append(f"{what}: got {got!r}, want {want!r}")

    row = {"config": "ada-atc", "case": "09-CHOICE/011", "pdu": "T-SubThing", "plan": "run"}
    good = ('$ gnatmake -c x -Werror\ntest_case_002.adb:74:33: error: "ASN1SCC_T_Thing_IsConstraintValid" not '
            'declared in "TEST_CASE"\ngprbuild: *** compilation phase failed\nmake: *** [Makefile:3: all] Error 4\n')
    check("expected failure", judge(row, "FAIL", True, good, False)[0], "XFAIL")
    spell = good.replace('"TEST_CASE"\n', '"TEST_CASE"\ntest_case_002.adb:74:34: error: possible misspelling of '
                         '"ASN1SCC_T_ThingA_IsConstraintValid"\n', 1)
    check("GNAT misspelling continuation", judge(row, "FAIL", True, spell, False)[0], "XFAIL")
    check("misspelling note elsewhere", judge(row, "FAIL", True, good + 'x.adb:9:1: error: possible misspelling of '
                                              '"Y"\n', False)[0], "FAIL")
    other = good + 'test_case_002.adb:80:3: error: "ASN1SCC_Unrelated_IsConstraintValid" not declared in "X"\n'
    check("unrelated validator", judge(row, "FAIL", True, other, False)[0], "FAIL")
    check("unrelated error alone", judge(row, "FAIL", True, other.replace(good, ""), False)[0], "FAIL")
    check("timeout is never XFAIL", judge(row, "TIMEOUT", True, good + "TIMEOUT\n", False)[0], "TIMEOUT")
    check("timeout line in a FAIL", judge(row, "FAIL", True, good + "TIMEOUT\n", False)[0], "FAIL")
    check("generation failed", judge(row, "FAIL", False, good, False)[0], "FAIL")
    check("oracle error", judge(row, "ERROR", True, good, False)[0], "ERROR")
    check("pass of an expected failure", judge(row, "OK", True, "", False)[0], "XPASS")
    check("control mode: no XPASS", judge(row, "OK", True, "", True)[0], "OK")
    check("control mode: no XFAIL", judge(row, "FAIL", True, good, True)[0], "FAIL")
    erow = {"config": "c-atc", "case": "20-WithComponents/007", "pdu": None, "plan": "error:x"}
    check("grammar error", judge(erow, "FAIL", False, "f.asn1:10:54: error: Duplicate definition: optionalItem1\n",
                                 False)[0], "XFAIL")
    check("grammar error, other diagnostic", judge(erow, "FAIL", False, "f:1:1: error: Something else\n", False)[0],
          "FAIL")
    check("grammar error now generates", judge(erow, "OK", True, "", False)[0], "XPASS")
    crow = {"config": "c-acnv2", "case": "09-CHOICE/037b", "pdu": None, "plan": "error:x"}
    check("configuration grammar error", judge(crow, "FAIL", False, "sample1.acn:4:12: error: --acn-v2: the INTEGER "
                                           "determinant 'd' is encoded with a null-terminated ASCII encoding (variable "
                                           "width), which ...\n", False)[0], "XFAIL")
    check("configuration grammar error, other diagnostic", judge(crow, "FAIL", False, "f:1:1: error: Something else\n",
                                                                 False)[0], "FAIL")
    check("message shows a compiler exception", failure_message("$ asn1scc -c x\nThe type initializer for 'A' threw an "
                                                                 "exception.\n   at ST.get_group(String f)\n"),
          "The type initializer for 'A' threw an exception.")
    check("unrelated fatal line", judge(row, "FAIL", True, good + "gnat1: fatal error: Killed signal terminated "
                                        "program gnat1\n", False)[0], "FAIL")
    check("GNAT bug box", judge(row, "FAIL", True, good + "| GNAT BUG DETECTED |\n", False)[0], "FAIL")
    check("compiler crash recognised", CRASH.search("The type initializer for 'A' threw an exception.\n"
                                                    "   at ST.get_group(String fileName)\n") is not None, True)
    check("plain compiler error is no crash", CRASH.search("x.asn1:1:2: error: Duplicate definition: a\n"), None)
    check("message skips command lines", failure_message("$ gcc -Werror x.c\nx.c:1: error: boom\n"), "x.c:1: error: boom")
    # parser
    one_line = "M DEFINITIONS ::= BEGIN Payload ::= INTEGER (0..5) END"
    check("one-line module", [(m, n) for m, n, _ in parse_asn1_text(one_line)], [("M", "Payload")])
    txt = ("A {iso 1} DEFINITIONS AUTOMATIC TAGS ::= BEGIN IMPORTS X FROM B; T ::= SEQUENCE { a INTEGER } "
           "v T ::= { a 1 } P {INTEGER:n} ::= SEQUENCE (SIZE(n)) OF T N ::= NULL U ::= T END "
           "B DEFINITIONS ::= BEGIN U ::= INTEGER X ::= BOOLEAN END")
    check("modules / value and parameterised assignments", [(m, n, b[:1]) for m, n, b in parse_asn1_text(txt)],
          [("A", "T", ["SEQUENCE"]), ("A", "N", ["NULL"]), ("A", "U", ["T"]), ("B", "U", ["INTEGER"]),
           ("B", "X", ["BOOLEAN"])])
    check("value 'red' then a type assignment", [n for _, n, _ in parse_asn1_text(
        "M DEFINITIONS ::= BEGIN Color ::= ENUMERATED {red, green} v Color ::= red Pdu ::= INTEGER "
        "o OBJECT IDENTIFIER ::= {1 2} w Color ::= green Last ::= BOOLEAN END")], ["Color", "Pdu", "Last"])
    check("module names", module_names("A {iso 1} DEFINITIONS ::= BEGIN END B DEFINITIONS ::= BEGIN END"), ["A", "B"])
    check("work dirs collision-free", work_name("A/B_C") != work_name("A_B/C"), True)
    # definitions of a PDU name from the generated output (r2-3, r2-7): two modules, one of them NULL
    d = tempfile.mkdtemp(prefix="icdpdus-selftest.")
    try:
        write(os.path.join(d, "s.h"), "typedef struct {\n int x;\n} ASN1SCC_Pdu;\nflag ASN1SCC_Pdu_IsConstraintValid(int);"
              "\nvoid ASN1SCC_Pdu_Initialize(int);\n/* void ASN1SCC_B_Pdu_IsConstraintValid(int); */\n"
              "typedef NullType ASN1SCC_B_Pdu;\nvoid ASN1SCC_B_Pdu_Initialize(int);\n")
        defs = definitions(d, "c", "Pdu", ["A"], ["A", "B"])
        check("C definitions from the output", defs, [("", "ASN1SCC_Pdu", False), ("", "ASN1SCC_B_Pdu", True)])
        check("C: no validator for the NULL one", [f for _, f in required_functions(d, "c", defs, [], False)],
              ["ASN1SCC_Pdu_Initialize", "ASN1SCC_Pdu_IsConstraintValid", "ASN1SCC_B_Pdu_Initialize"])
        check("C: parser module without output definition", definitions(d, "c", "Pdu", ["A", "B", "C"], ["A", "B"]),
              None)
        write(os.path.join(d, "a.ads"), "package A with SPARK_Mode is\ntype ASN1SCC_Pdu is record x : Integer; end record;\n"
              "function ASN1SCC_Pdu_Init return ASN1SCC_Pdu;\n-- function ASN1SCC_Pdu_IsConstraintValid\nend A;\n")
        write(os.path.join(d, "b.ads"), "package B is\nsubtype ASN1SCC_Pdu is adaasn1rtl.Asn1NullType;\n"
              "function ASN1SCC_Pdu_Init return ASN1SCC_Pdu;\nend B;\n")
        defs = definitions(d, "Ada", "Pdu", ["B"], ["A", "B"])
        check("Ada definitions from the output", defs, [("A", "ASN1SCC_Pdu", False), ("B", "ASN1SCC_Pdu", True)])
        check("Ada: validator only in a comment", required_functions(d, "Ada", defs, [], False), None)
    finally:
        shutil.rmtree(d, ignore_errors=True)
    check("ACN parameterised", is_acn_parameterised(["X [] Ch<Sel:sel> [determinant sel]"], "Ch"), True)
    # plan: every corpus file and every PUS-C group, each row planned once
    rows = plan(DEFAULT_CONFIGS, 1)
    cases = {r["case"] for r in rows}
    check("every corpus file planned", sorted(f[:-5] for f in corpus_files() if f[:-5] not in cases), [])
    with open(PUSC_GROUPS, encoding="utf-8") as f:
        groups = json.load(f)["groups"]
    check("every PUS-C group planned", sorted(g for g in groups if not any(c.startswith(f"PUSC/{g}/") or
                                                                         c == f"PUSC/{g}" for c in cases)), [])
    keys = [(r["config"], r["case"]) for r in rows]
    check("rows planned once", len(keys) - len(set(keys)), 0)
    check("work dirs unique", len({(c, work_name(cs)) for c, cs in keys}) - len(set(keys)), 0)
    check("EXPECTED rows planned as xfail", sorted(k for k, r in zip(keys, rows) if r["plan"].startswith("xfail:")),
          sorted(EXPECTED))
    check("no ACN-parameterised pick", [k for k, r in zip(keys, rows) if r["plan"] == "run" and r["pdu"]
                                        and "acn" in CONFIGS[r["config"]][2] and r["inputs"][0] == "corpus" and
                                        is_acn_parameterised([first_success_acn(r["inputs"][1]) or ""], r["pdu"])], [])
    # timeout kills the process group (a child of bash -c must not survive)
    d = tempfile.mkdtemp(prefix="icdpdus-selftest.")
    try:
        try:
            run(["bash", "-c", "sleep 60 & echo $! > child.pid; wait"], d, os.path.join(d, "log"), 1)
            fails.append("timeout: no Timeout raised")
        except Timeout:
            pass
        pid = int(read(os.path.join(d, "child.pid")))
        deadline = time.time() + 5
        while pid_alive(pid) and time.time() < deadline:
            time.sleep(0.1)
        if pid_alive(pid):
            fails.append(f"timeout: child {pid} of the timed-out command still runs")
            os.kill(pid, signal.SIGKILL)
    finally:
        shutil.rmtree(d, ignore_errors=True)
    for f in fails:
        print("SELF-TEST FAIL " + f)
    print(f"icdPdusOracle self-test: {'FAILED' if fails else 'OK'} ({len(fails)} failures)")
    return 1 if fails else 0


# ---------------------------------------------------------------------------------------------------- main
def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--configs", default=",".join(DEFAULT_CONFIGS))
    ap.add_argument("--shard", default="1/1", help="k/N: every N-th input (corpus file / PUS-C pick), all its configs")
    ap.add_argument("-j", type=int, default=4)
    ap.add_argument("--pusc", type=int, default=0, help="PDUs per PUS-C group (0 = no PUS-C)")
    ap.add_argument("--out", help="work folder (kept: failing runs only, unless --keep); default: a temporary folder")
    ap.add_argument("--results", help="write one tab-separated row per planned row to this file "
                                      "(config case pdu status seconds message note)")
    ap.add_argument("--filter", help="only the cases matching this regular expression (local reruns)")
    ap.add_argument("--list", action="store_true",
                    help="print the plan of the shard (k config case pdu plan, tab-separated) and exit")
    ap.add_argument("--keep", action="store_true", help="keep passing work folders")
    ap.add_argument("--control", action="store_true", help="generate without -icdPdus (local comparison)")
    ap.add_argument("--self-test", action="store_true", help="run the fixtures of the verdict / parser / plan")
    a = ap.parse_args()
    if a.self_test:
        return self_test()
    configs = a.configs.split(",")
    for c in configs:
        if c not in CONFIGS:
            sys.exit(f"unknown configuration {c}; known: {', '.join(CONFIGS)}")
    k, n = (int(x) for x in a.shard.split("/"))
    if not 1 <= k <= n:
        sys.exit(f"bad shard {a.shard}")
    try:
        rows = plan(configs, a.pusc)
    except PlanError as e:
        print(f"icdPdusOracle: plan error: {e}")
        return 1
    shard = shard_of_rows(rows, n)
    mine = [r for r in rows if shard[r["case"]] == k - 1]
    if a.filter:
        mine = [r for r in mine if re.search(a.filter, r["case"])]
    if a.list:
        for r in mine:
            print(f"{k}\t{r['config']}\t{r['case']}\t{r['pdu'] or '-'}\t{tsv_field(r['plan'])}")
        return 0
    compiler = os.path.abspath(os.environ.get("ASN1SCC") or DEFAULT_COMPILER)
    root = os.path.abspath(a.out or tempfile.mkdtemp(prefix="icdpdus-oracle."))
    os.makedirs(root, exist_ok=True)
    rf = open(a.results, "w", encoding="utf-8") if a.results else None
    results, controls = [], 0
    with concurrent.futures.ThreadPoolExecutor(a.j) as ex:
        for row, r in zip(mine, ex.map(lambda x: one(x, compiler, root, a.control), mine)):
            if r["status"] == "FAIL" and not a.control:
                if r["pdu"] and row["plan"].split(":")[0] in ("run", "xfail") and controls < CONTROL_CAP:
                    controls += 1
                    r["note"] = (r["note"] + "; " if r["note"] else "") + control_note(row, compiler, root, a.keep)
            if r["status"] in BAD:
                r["note"] = (r["note"] + "; " if r["note"] else "") + "reproduce: " + reproduce(r)
            print(f"{r['config']} {r['case']} {r['pdu'] or '-'} {r['status']} {r['seconds']}s {r['message']}"
                  + (f" [{r['note']}]" if r["note"] and r["status"] in BAD else ""), flush=True)
            results.append(r)
            if rf:
                rf.write("\t".join(tsv_field(r[x] if r[x] is not None else "-")
                                   for x in ("config", "case", "pdu", "status", "seconds", "message", "note")) + "\n")
                rf.flush()
            if r["status"] in ("OK", "XFAIL", "SKIP") and not a.keep:
                shutil.rmtree(r["dir"], ignore_errors=True)
    if rf:
        rf.close()
    counts = {s: sum(1 for r in results if r["status"] == s) for s in STATUSES}
    print(f"icdPdusOracle shard {a.shard}: {len(results)} rows, " + ", ".join(f"{s} {v}" for s, v in counts.items()))
    bad = [r for r in results if r["status"] in BAD]
    for r in bad:
        print(f"  {r['status']}: {r['config']} {r['case']} PDU {r['pdu']}: {r['message']} ({r['dir']})\n    {r['note']}")
    if not counts["OK"] + counts["XFAIL"]:
        print("  nothing was checked in this shard")
        return 1
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
