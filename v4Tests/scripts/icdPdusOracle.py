#!/usr/bin/env python3
"""-icdPdus corpus oracle and the corpus build without an encoding flag (Issues 379, 374).

-icdPdus generates only the functions the PDUs reach through the recorded call edges
(DAstConstruction.calculateFunctionToBeGenerated -> callersSet): a missing edge makes the output not build.
Several PDUs at once mask a missing edge (another root reaches the callee), so every run selects ONE PDU:
  - per corpus file of test-cases/acn (except 00-ExpectToFail): the last type assignment that names another one
    and has no ACN parameters, else the last one that names another one, else the last one;
  - per PUS-C service group of v4Tests/coverage/pusc-units.json (--pusc K): K TC- / TM- type assignments, not NULL,
    without ACN parameters, chosen by a hash of (group, name) (stable when a unit is added).

Configurations (CONFIGS; the CI set = DEFAULT_CONFIGS):
  icd       -icdPdus P + an encoding: every body compiles, then a main that takes the address of the PDU's own
            functions -- init, validator (not for NULL), _Equal with -equal, each requested codec (no ACN codec for
            an ACN-parameterised P) -- is linked (C: gcc -Wall -Werror; Ada: gnatmake, bind + link), so an
            output without them fails;
  icd-atc   -icdPdus P -atc, no encoding, no -equal (the only legs where a missing Equal edge shows): the PDU's
            init and validator must be declared, the automatic tests build (C: gcc -Wall -Werror, Ada: make) and
            run at least one test (a NO_AUTOMATIC_TEST_CASES file is built, not run);
  noenc     no -icdPdus, -equal -atc, no encoding flag (Issue 374): make, the automatic tests run at least one
            test (NO_AUTOMATIC_TEST_CASES: built only, as the regression's bNoAtc).
First-line markers as the regression: ACNV2_ONLY skips the legacy -ACN configurations, C_ONLY the Ada ones,
ADA_BITSTRING_ALIGNMENT the C ones (and adds -adaBitStringAlignment to the Ada ones). The files of GRAMMAR_ERROR
fail generation by design (expected-error cases only) and are not run.

Verdict (strict both ways, like KNOWN_FAILURE): a failing run must be listed in EXPECTED with a pattern of its
failure message (else FAIL, also when it fails differently); a listed run that passes is XPASS ("remove its
EXPECTED entry"). Exit 1 on FAIL / XPASS or an empty shard. For each unexpected failure of an -icdPdus run the same
configuration is generated once more without -icdPdus (control, diagnostic only; the verdict stays FAIL):
  ctl=ok    it builds without -icdPdus: a call edge is missing (see -icdPdus in q/CLAUDE.md / Issue 379);
  ctl=fail  it fails without -icdPdus too: not a closure defect, but this configuration is built only here.

  icdPdusOracle.py [--configs a,b] [--shard k/N] [-j N] [--pusc K] [--out DIR] [--results FILE.tsv]
                   [--list] [--filter REGEX] [--keep] [--control]
Reproduce one failing run: icdPdusOracle.py --configs <config> [--pusc 1] --filter '^<case>$' --out d --keep
(--control: generate without -icdPdus, to compare). ASN1SCC overrides the compiler (executable or .dll).
CI: v4Tests/scripts/ciPlan.py runs the shards (ORACLE_SHARDS) and checks in its summary that they together ran
exactly the --list of the build job (expected.tsv)."""

import argparse
import concurrent.futures
import hashlib
import json
import os
import re
import shutil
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
CONTROL_CAP = 20     # control runs per shard (only after unexpected failures)
GEN_TIMEOUT, BUILD_TIMEOUT, RUN_TIMEOUT = 900, 900, 600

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

# Expected failures: (config, case) -> (regular expression the failure message must match, reason).
_I380 = (r'error: "ASN1SCC_\w+_IsConstraintValid" not declared in ',
         "Issue 380: the Ada 11c test test_case_constraint_site_* calls the referenced type's validator, which the "
         "Ada merged validator does not call (AlwaysValid), so -icdPdus does not generate it")
EXPECTED = {
    ("ada-atc", "09-CHOICE/011"): _I380,
    ("ada-atc", "09-CHOICE/014"): _I380,
    ("ada-atc", "09-CHOICE/026"): _I380,
    ("ada-atc", "20-WithComponents/009"): _I380,
    ("ada-atc", "20-WithComponents/018"): _I380,
    ("ada-atc", "24-DEDUCED-SIZE/009"): _I380,
}
# expected-error files (no --TCLS / --TCFS line): every configuration fails generation by design; not run
GRAMMAR_ERROR = {"17-Parameterazation/05": "SEMANTICERROR: Expecting a 'Integer' value",
                 "20-WithComponents/007": "Duplicate definition: optionalItem1 (expected-error case)",
                 "22-modules/003": "renamed module import not supported (expected-error case)"}

CODEC_SUFFIXES = {"uper": ["_Encode", "_Decode"], "acn": ["_ACN_Encode", "_ACN_Decode"],
                  "xer": ["_XER_Encode", "_XER_Decode"]}


def read(path):
    with open(path, encoding="utf-8", errors="replace") as f:
        return f.read()


def write(path, text):
    with open(path, "w", encoding="utf-8") as f:
        f.write(text)


def type_assignments(files):
    """[(name, 'ref'|'leaf', body)]: ref = its definition names another type assignment of the same input."""
    names, defs = [], {}
    for fn in files:
        txt = re.sub(r"--[^\n]*", "", read(fn))
        txt = re.sub(r"/\*.*?\*/", "", txt, flags=re.S)
        parts = re.split(r"(?m)^\s*([A-Z][A-Za-z0-9-]*)\s*::=", txt)
        for i in range(1, len(parts), 2):
            n, body = parts[i], parts[i + 1]
            body = re.split(r"(?m)^\s*(?:[a-z][A-Za-z0-9-]*\s+[A-Z][A-Za-z0-9-]*\s*::=|END\b)", body)[0]
            if n in defs:
                continue
            names.append(n)
            defs[n] = body
    alln = set(names)
    return [(n, "ref" if (set(re.findall(r"[A-Z][A-Za-z0-9-]*", defs[n])) - {n}) & alln else "leaf", defs[n])
            for n in names]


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


def acn_param_pattern(name):
    """An ACN type assignment with parameters: 'T <INTEGER:k> [...]' (such a type has no ACN codec of its own)."""
    return re.compile(r"(?<![A-Za-z0-9_-])%s\s*<" % re.escape(name))


def is_acn_parameterised(acn_texts, name):
    pat = acn_param_pattern(name)
    return any(pat.search(t) for t in acn_texts)


def is_null(body):
    return re.match(r"\s*NULL\b", body) is not None


def corpus_pdu(path):
    tas = type_assignments([path])
    if not tas:
        return None
    acn = first_success_acn(path)
    acns = [acn] if acn else []
    refs = [n for n, k, _ in tas if k == "ref"]
    plain = [n for n in refs if not is_acn_parameterised(acns, n)]
    return (plain or refs or [tas[-1][0]])[-1]


def pusc_pdus(group, asn, acn, k):
    tas = type_assignments(asn)
    acns = [read(f) for f in acn]
    cands = [n for n, _, body in tas if re.match(r"T[CM]-", n) and not is_null(body)
             and not is_acn_parameterised(acns, n)]
    if not cands:
        cands = [n for n, kind, body in tas if kind == "ref" and not is_null(body)
                 and not is_acn_parameterised(acns, n)]
    return sorted(sorted(cands, key=lambda n: hashlib.sha256(f"379:{group}:{n}".encode()).hexdigest())[:k])


def corpus_files():
    out = []
    for d, _, xs in os.walk(CORPUS):
        for x in xs:
            rel = os.path.relpath(os.path.join(d, x), CORPUS).replace(os.sep, "/")
            if rel.endswith(".asn1") and not rel.startswith("00-ExpectToFail/"):
                out.append(rel)
    return sorted(out, key=lambda s: s.encode())


def jobs(configs, pusc_picks):
    """Deterministic list of (config, case, pdu or None, inputs); inputs: ('corpus', path) or ('pusc', [files])."""
    out = []
    for rel in corpus_files():
        case = rel[:-len(".asn1")]
        if case in GRAMMAR_ERROR:
            continue
        path = os.path.join(CORPUS, rel)
        pdu = corpus_pdu(path)
        if pdu is None:
            continue
        for c in configs:
            out.append((c, case, None if CONFIGS[c][3] == "noenc" else pdu, ("corpus", path)))
    if pusc_picks:
        with open(PUSC_GROUPS, encoding="utf-8") as f:
            groups = json.load(f)["groups"]
        for g in sorted(groups, key=lambda x: (len(x), x)):
            if not re.fullmatch(r"S\d+", g):
                continue
            asn = [os.path.join(PUSC, u + ".asn1") for u in groups[g]]
            acn = [os.path.join(PUSC, u + ".acn") for u in groups[g] if os.path.exists(os.path.join(PUSC, u + ".acn"))]
            for pdu in pusc_pdus(g, asn, acn, pusc_picks):
                for c in configs:
                    if CONFIGS[c][3] != "noenc":
                        out.append((c, f"PUSC/{g}/{pdu}", pdu, ("pusc", asn + acn)))
    return out


def run(cmd, cwd, log, timeout):
    with open(log, "a", encoding="utf-8") as f:
        f.write("$ " + " ".join(cmd) + "\n")
        f.flush()
        try:
            return subprocess.call(cmd, cwd=cwd, stdout=f, stderr=subprocess.STDOUT, timeout=timeout)
        except subprocess.TimeoutExpired:
            f.write("TIMEOUT\n")
            return 124


def c_ident(name):
    return "ASN1SCC_" + name.replace("-", "_")


def pdu_functions(lang, pdu, encs, null, equal):
    t = c_ident(pdu)
    return [t + ("_Initialize" if lang == "c" else "_Init")] + ([] if null else [t + "_IsConstraintValid"]) + \
           ([t + "_Equal"] if equal else []) + [t + s for e in encs for s in CODEC_SUFFIXES[e]]


def check_c(o, funcs, std):
    """A main taking the address of each PDU function: an output without one does not compile / link."""
    hdrs = [h for h in sorted(os.listdir(o)) if h.endswith(".h") and not h.startswith("asn1crt")]
    write(os.path.join(o, "icd_main.c"),
          "".join(f'#include "{h}"\n' for h in hdrs) +
          "typedef void (*icd_fp)(void);\nstatic icd_fp const icd_fps[] = {\n" +
          "".join(f"    (icd_fp)&{x},\n" for x in funcs) +
          "};\nint main(void)\n{\n    return icd_fps[0] == 0;\n}\n")
    srcs = sorted(x for x in os.listdir(o) if x.endswith(".c"))
    return run(["gcc", std, "-Wall", "-Werror", "-I.", *srcs, "-o", "icd_main"], o, os.path.join(o, "build.log"),
               BUILD_TIMEOUT) == 0


ADA_PKG = re.compile(r"(?im)^\s*package\s+([A-Za-z0-9_.]+)\s+(?:is|with)\b")


def ada_owners(o, funcs):
    """(packages of the generated specs, {function: package declaring it})."""
    pkgs, owner = [], {}
    for ads in sorted(x for x in os.listdir(o) if x.endswith(".ads")):
        if ads.startswith(("adaasn1rtl", "board_config")):
            continue
        txt = read(os.path.join(o, ads))
        m = ADA_PKG.search(txt)
        if not m:
            continue
        pkgs.append(m.group(1))
        for fn in funcs:
            if re.search(r"(?i)\b(procedure|function)\s+%s\b" % fn, txt):
                owner.setdefault(fn, m.group(1))
    return pkgs, owner


def note_missing(log, missing):
    with open(log, "a", encoding="utf-8") as f:
        f.write("PDU functions not declared: " + " ".join(missing) + "\n")


def check_ada(o, funcs):
    log = os.path.join(o, "build.log")
    adbs = sorted(x for x in os.listdir(o) if x.endswith(".adb"))
    if run(["gnatmake", "-c", "-k", "-q", "-gnat2012", *adbs], o, log, BUILD_TIMEOUT) != 0:
        return False
    pkgs, owner = ada_owners(o, funcs)
    missing = [fn for fn in funcs if fn not in owner]
    if missing:
        note_missing(log, missing)
        return False
    write(os.path.join(o, "icd_main.adb"),
          "".join(f"with {p};\n" for p in pkgs) + "with System;\nprocedure Icd_Main is\n" +
          "".join(f"   A{i} : constant System.Address := {owner[fn]}.{fn}'Address;\n" for i, fn in enumerate(funcs)) +
          "   pragma Unreferenced (" + ", ".join(f"A{i}" for i in range(len(funcs))) + ");\n" +
          "begin\n   null;\nend Icd_Main;\n")
    return run(["gnatmake", "-q", "-gnat2012", "icd_main.adb"], o, log, BUILD_TIMEOUT) == 0


def declared(o, lang, funcs):
    """The PDU functions declared in the generated headers / specs (an -atc output has its own main)."""
    if lang == "Ada":
        return [fn for fn in funcs if fn not in ada_owners(o, funcs)[1]]
    text = "".join(read(os.path.join(o, h)) for h in sorted(os.listdir(o)) if h.endswith(".h"))
    return [fn for fn in funcs if not re.search(r"\b%s\s*\(" % fn, text)]


def run_tests(o, lang):
    """Run the automatic tests; at least one must run (an empty closure runs nothing and passes)."""
    log = os.path.join(o, "build.log")
    exe = "./mainprogram" if lang == "c" else "./obj_x86/debug/mainprogram"
    rc = run(["bash", "-c", f"ulimit -s unlimited; {exe} > run.log 2>&1"], o, log, RUN_TIMEOUT)
    txt = read(os.path.join(o, "run.log"))
    if rc == 0 and re.search(r"(?m)^All test cases \([1-9][0-9]*\) run successfully\.", txt):
        return True
    with open(log, "a", encoding="utf-8") as f:
        f.write(txt[-4000:] + "\n" + (f"automatic tests: exit code {rc}" if rc else "no automatic test ran") + "\n")
    return False


MESSAGE_PATTERNS = [
    r"error:|undefined reference|is undefined|not declared|missing body|does not allow a body|TIMEOUT",
    r"automatic tests: exit code|no automatic test ran|(?i:failed)",
    r"(?i)\berror\b",
]


def failure_message(log):
    """The first line saying what failed: never a command line ('$ gcc ... -Werror'), never the compiler's
    'will not be generated' notes (type names may contain 'error')."""
    lines = [l.strip() for l in read(log).splitlines()
             if l.strip() and not l.startswith("$ ") and "will not be generated" not in l]
    for pat in MESSAGE_PATTERNS:
        for l in lines:
            if re.search(pat, l):
                return l[:300]
    return "build failed"


def compiler_cmd(compiler):
    return ["dotnet", compiler] if compiler.endswith(".dll") else [compiler]


def one(job, compiler, root, control=False):
    cfg, case, pdu, (src, inp) = job
    lang, flags, encs, kind = CONFIGS[cfg]
    o = os.path.join(root, cfg, case.replace("/", "_") + ("-ctl" if control else ""))
    shutil.rmtree(o, ignore_errors=True)
    os.makedirs(o)
    log = os.path.join(o, "build.log")
    t0 = time.time()

    def res(status, msg=""):
        return {"config": cfg, "case": case, "pdu": pdu, "status": status, "message": msg,
                "seconds": round(time.time() - t0, 2), "dir": o, "note": ""}

    text, extra = "", []
    if src == "corpus":
        text = read(inp)
        marks = text.splitlines()[0] if text else ""
        if "ACNV2_ONLY" in marks and "-ACN" in flags and "--acn-v2" not in flags:
            return res("SKIP", "ACNV2_ONLY")
        if "C_ONLY" in marks and lang != "c":
            return res("SKIP", "C_ONLY")
        if "ADA_BITSTRING_ALIGNMENT" in marks:
            if lang != "Ada":
                return res("SKIP", "ADA_BITSTRING_ALIGNMENT")
            extra.append("-adaBitStringAlignment")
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
    else:
        files = inp
    cmd = compiler_cmd(compiler) + ["-" + lang, *COMMON, *flags, *extra]
    if pdu and not control:
        cmd += ["-icdPdus", pdu]
    cmd += ["-o", o, *files]
    if run(cmd, o, log, GEN_TIMEOUT) != 0:
        return res("FAIL", "generation failed: " + failure_message(log))
    std = "-std=gnu11" if "-ig" in flags else "-std=c11"
    no_atc = "NO_AUTOMATIC_TEST_CASES" in text
    acn_texts = [read(f if os.path.isabs(f) else os.path.join(o, f)) for f in files if f.endswith(".acn")]
    if kind == "noenc":
        ok = run(["make", "-s"], o, log, BUILD_TIMEOUT) == 0 and (no_atc or run_tests(o, lang))
    else:
        tas = {n: body for n, _, body in type_assignments([f if os.path.isabs(f) else os.path.join(o, f)
                                                           for f in files if f.endswith(".asn1")])}
        null = pdu in tas and is_null(tas[pdu])
        if "acn" in encs and is_acn_parameterised(acn_texts, pdu):
            encs = [e for e in encs if e != "acn"]   # no ACN codec of its own: callers inline it
        funcs = pdu_functions(lang, pdu, encs, null, "-equal" in flags)
        if kind == "icd":
            ok = check_c(o, funcs, std) if lang == "c" else check_ada(o, funcs)
        else:  # icd-atc
            missing = declared(o, lang, funcs)
            if missing:
                note_missing(log, missing)
                ok = False
            elif lang == "c":
                srcs = sorted(x for x in os.listdir(o) if x.endswith(".c"))
                ok = run(["gcc", std, "-Wall", "-Werror", "-I.", *srcs, "-o", "mainprogram"], o, log,
                         BUILD_TIMEOUT) == 0 and (no_atc or run_tests(o, lang))
            else:
                ok = run(["make", "-s"], o, log, BUILD_TIMEOUT) == 0 and (no_atc or run_tests(o, lang))
    return res("OK") if ok else res("FAIL", failure_message(log))


def reproduce(r):
    pusc = " --pusc 1" if r["case"].startswith("PUSC/") else ""
    case = re.sub(r"([.^$*+?()|\[\]{}\\])", r"\\\1", r["case"])
    return (f"python3 v4Tests/scripts/icdPdusOracle.py --configs {r['config']}{pusc} "
            f"--filter '^{case}$' --out d --keep")


def control_note(job, compiler, root, keep):
    """Generate the failing run once more without -icdPdus (diagnostic only)."""
    c = one(job, compiler, root, control=True)
    if not keep:
        shutil.rmtree(c["dir"], ignore_errors=True)
    if c["status"] == "OK":
        return "ctl=ok: builds without -icdPdus, so a call edge is missing (-icdPdus closure, Issue 379)"
    flags = " ".join(CONFIGS[job[0]][1])
    return (f"ctl=fail: fails without -icdPdus too ({c['message'][:120]}): not a closure defect; this configuration "
            f"({flags}) is built only here")


def tsv_field(x):
    return re.sub(r"[\t\r\n]+", " ", str(x))


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--configs", default=",".join(DEFAULT_CONFIGS))
    ap.add_argument("--shard", default="1/1", help="k/N: every N-th input (corpus file / PUS-C pick), all its configs")
    ap.add_argument("-j", type=int, default=4)
    ap.add_argument("--pusc", type=int, default=0, help="PDUs per PUS-C service group (0 = none)")
    ap.add_argument("--out", help="work folder (kept: failing runs only, unless --keep); default: a temporary folder")
    ap.add_argument("--results", help="write one tab-separated line per run to this file "
                                      "(config case pdu status seconds message note)")
    ap.add_argument("--filter", help="only the cases matching this regular expression (local reruns)")
    ap.add_argument("--list", action="store_true", help="print the runs of the shard (config<TAB>case<TAB>pdu), exit")
    ap.add_argument("--keep", action="store_true", help="keep passing work folders")
    ap.add_argument("--control", action="store_true", help="generate without -icdPdus (local comparison)")
    a = ap.parse_args()
    configs = a.configs.split(",")
    for c in configs:
        if c not in CONFIGS:
            sys.exit(f"unknown configuration {c}; known: {', '.join(CONFIGS)}")
    k, n = (int(x) for x in a.shard.split("/"))
    if not 1 <= k <= n:
        sys.exit(f"bad shard {a.shard}")
    alljobs = jobs(configs, a.pusc)
    # shards by input: every configuration of an input in one shard, so each shard gets the same mix of
    # configurations (a position split k-1::N, N sharing a factor with the number of configurations, does not)
    inputs = sorted({j[1] for j in alljobs}, key=lambda c: c.encode())
    shard_of = {c: i % n for i, c in enumerate(inputs)}
    mine = [j for j in alljobs if shard_of[j[1]] == k - 1]
    if a.filter:
        mine = [j for j in mine if re.search(a.filter, j[1])]
    if a.list:
        for j in mine:
            print(f"{j[0]}\t{j[1]}\t{j[2] or '-'}")
        return 0
    if not mine:
        print(f"icdPdusOracle shard {a.shard}: no job in this shard")
        return 1
    compiler = os.path.abspath(os.environ.get("ASN1SCC") or DEFAULT_COMPILER)
    root = os.path.abspath(a.out or tempfile.mkdtemp(prefix="icdpdus-oracle."))
    os.makedirs(root, exist_ok=True)
    rf = open(a.results, "w", encoding="utf-8") if a.results else None
    results, controls = [], 0
    byjob = {(j[0], j[1]): j for j in mine}
    with concurrent.futures.ThreadPoolExecutor(a.j) as ex:
        for r in ex.map(lambda j: one(j, compiler, root, a.control), mine):
            key = (r["config"], r["case"])
            if key in EXPECTED:
                pat, reason = EXPECTED[key]
                if r["status"] == "FAIL" and re.search(pat, r["message"]):
                    r["status"], r["note"] = "XFAIL", reason
                elif r["status"] == "FAIL":
                    r["note"] = f"fails differently from its EXPECTED entry (pattern {pat!r})"
                elif r["status"] == "OK":
                    r["status"], r["note"] = "XPASS", "passes: remove its EXPECTED entry"
            if r["status"] == "FAIL":
                if r["pdu"] and not a.control and controls < CONTROL_CAP:
                    controls += 1
                    r["note"] = (r["note"] + "; " if r["note"] else "") + control_note(byjob[key], compiler, root, a.keep)
                r["note"] = (r["note"] + "; " if r["note"] else "") + "reproduce: " + reproduce(r)
            if r["status"] == "XPASS":
                r["note"] += "; reproduce: " + reproduce(r)
            print(f"{r['config']} {r['case']} {r['pdu'] or '-'} {r['status']} {r['seconds']}s {r['message']}"
                  + (f" [{r['note']}]" if r["note"] and r["status"] != "XFAIL" else ""), flush=True)
            results.append(r)
            if rf:
                rf.write("\t".join(tsv_field(r[x] if r[x] is not None else "-")
                                   for x in ("config", "case", "pdu", "status", "seconds", "message", "note")) + "\n")
                rf.flush()
            if r["status"] in ("OK", "XFAIL", "SKIP") and not a.keep:
                shutil.rmtree(r["dir"], ignore_errors=True)
    if rf:
        rf.close()
    counts = {s: sum(1 for r in results if r["status"] == s) for s in ("OK", "FAIL", "XFAIL", "XPASS", "SKIP")}
    print(f"icdPdusOracle shard {a.shard}: {len(results)} runs, " + ", ".join(f"{s} {v}" for s, v in counts.items()))
    bad = [r for r in results if r["status"] in ("FAIL", "XPASS")]
    for r in bad:
        why = "passes: remove its EXPECTED entry" if r["status"] == "XPASS" else "unexpected failure"
        print(f"  {why}: {r['config']} {r['case']} PDU {r['pdu']}: {r['message']} ({r['dir']})\n    {r['note']}")
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
