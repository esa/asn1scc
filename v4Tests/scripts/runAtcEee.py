#!/usr/bin/env python3
"""C automatic tests with -eee 1 (efficient enumerations: every ENUMERATED with at least one item) over the corpus
folders that hold the ENUMERATED / CHOICE / parameter shapes (cycle en2). No other leg uses -eee, and its defects
showed only here: a values array without its constrained items (Issue 462), an ENUMERATED used before its declaration
or from another input file (Issue 466), duplicate tables. Every --TCLS / --TCFS directive of the folders, legacy and
--acn-v2 (ACNV2_ONLY honoured), generated with the regression flags plus -eee 1, `make coverage` (build with the
generated -Werror flags, run every automatic test; the line gate of runTests is not applied: the switch-free code has
reject branches that the tests do not reach). ATC_SKIPS(c=<n>) on the first line is honoured as in runTests.py.
KNOWN_FAILURE(c[,legacy|acn-v2]) markers describe the build without -eee: a case under such a marker that fails here is
reported as a known failure; one that passes is reported as passing (not as "remove the marker", which the regression
runners decide on the build the marker is about).
usage (from v4Tests): python3 ./scripts/runAtcEee.py [-j N] [folder ...]   (ASN1SCC = compiler, default the build)"""
import os, re, sys, glob, shutil, subprocess, tempfile
from concurrent.futures import ThreadPoolExecutor

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)
FOLDERS = ["04-ENUMERATED", "09-CHOICE", "12-PARAM", "14-RealCases", "25-ACNV2-BOUNDARIES"]
SKIP_LINE = "Guarded checks skipped (counted as passed):"


def first_line(f):
    with open(f, encoding="utf-8", errors="replace") as h:
        return h.readline()


def known_failure(marks, mode):
    for m in re.finditer(r"KNOWN_FAILURE\(([^)]*)\)", marks):
        toks = [t.strip() for t in m.group(1).split(",") if t.strip()]
        if not toks or toks[0] != "c":
            continue
        modes = {"legacy": mode == "legacy", "acn-v2": mode == "acn-v2", "ws8": True}
        if all(modes.get(t, False) for t in toks[1:]):
            return m.group(0)
    return None


def expected_skips(marks):
    m = re.search(r"ATC_SKIPS\(([^)]*)\)", marks)
    if m is None:
        return 0
    body = m.group(1).strip()
    if body.isdigit():
        return int(body)
    for tok in body.split(","):
        lang, _, n = tok.strip().partition("=")
        if lang.strip() == "c":
            return int(n)
    return 0


def cases(folders):
    out = []
    for fo in folders:
        for f in sorted(glob.glob(os.path.join(ROOT, "test-cases", "acn", fo, "*.asn1"))):
            marks = first_line(f)
            if "ADA_BITSTRING_ALIGNMENT" in marks:  # Ada only (runTests.py isTestSelected)
                continue
            d, k = os.path.dirname(f), 0
            with open(f, encoding="utf-8", errors="replace") as h:
                lines = h.readlines()
            for line in lines:
                if line.startswith("--TCBREAK"):
                    break
                kind = next((t for t in ("--TCLS", "--TCFS") if line.startswith(t)), None)
                if kind is None:
                    continue
                rest = line.split(kind, 1)[1].strip()
                if "$$$" in rest:  # an expected compiler error
                    k += 1
                    continue
                if kind == "--TCLS":
                    acn = "-- Auto generated file\n\nTEST-CASE DEFINITIONS ::= BEGIN\n\t" + rest + "\nEND\n"
                else:
                    with open(os.path.join(d, rest), encoding="utf-8", errors="replace") as h:
                        acn = h.read()
                for mode in ("legacy", "acn-v2"):
                    if "ACNV2_ONLY" in marks and mode == "legacy":
                        continue
                    out.append((os.path.relpath(f, ROOT) + "#%d" % k, f, acn, mode, marks))
                k += 1
    return out


def run(compiler, work, case):
    name, f, acn, mode, marks = case
    wd = os.path.join(work, (name + mode).replace("/", "_").replace("#", "_"))
    os.makedirs(wd)
    shutil.copyfile(f, os.path.join(wd, "sample1.asn1"))
    with open(os.path.join(wd, "sample1.acn"), "w") as h:
        h.write(acn)
    cmd = [compiler, "-c", "-uPER", "-ACN", "-atc", "-eee", "1", "-typePrefix", "ASN1SCC_", "-renamePolicy", "3",
           "-fp", "AUTO", "-equal"] + (["--acn-v2"] if mode == "acn-v2" else []) + ["-o", "out", "sample1.asn1", "sample1.acn"]
    r = subprocess.run(cmd, cwd=wd, capture_output=True, text=True)
    if r.returncode != 0:
        ok, why = False, "compiler: " + r.stderr.strip().replace("\n", " | ")[:300]
    else:
        helpers = os.path.splitext(f)[0] + ".helpers"
        if os.path.isdir(helpers):
            for h in os.listdir(helpers):
                shutil.copy(os.path.join(helpers, h), os.path.join(wd, "out"))
        try:
            m = subprocess.run(["make", "coverage"], cwd=os.path.join(wd, "out"), capture_output=True, text=True, timeout=1800)
            rc, text = m.returncode, m.stdout + m.stderr
        except subprocess.TimeoutExpired:
            rc, text = 1, "timeout: make coverage ran over 1800 s"
        found = re.findall(re.escape(SKIP_LINE) + r"\s*(\d+)", text)
        skips = int(found[-1]) if found else 0
        ok = rc == 0 and "run successfully" in text and skips == expected_skips(marks)
        why = "" if ok else " | ".join([l for l in text.splitlines() if "rror" in l or "ail" in l or SKIP_LINE in l][:4])[:300]
    kf = known_failure(marks, mode)
    shutil.rmtree(wd, ignore_errors=True)
    if kf is None:
        return (ok, f"{'OK' if ok else 'FAILED'} {name} {mode}" + ("" if ok else ": " + why))
    return (True, f"{'known failure' if not ok else 'OK (passes with -eee; the marker is about the build without it)'} {name} {mode} {kf}")


def main():
    args = sys.argv[1:]
    jobs = os.cpu_count() or 4
    if args[:1] == ["-j"]:
        jobs, args = int(args[1]), args[2:]
    compiler = os.path.abspath(os.environ.get("ASN1SCC", os.path.join(ROOT, "..", "asn1scc", "bin", "Debug", "net10.0", "asn1scc")))
    todo = cases(args or FOLDERS)
    work = tempfile.mkdtemp(prefix="asn1scc-atc-eee-")
    try:
        with ThreadPoolExecutor(jobs) as ex:
            res = list(ex.map(lambda c: run(compiler, work, c), todo))
    finally:
        shutil.rmtree(work, ignore_errors=True)
    for ok, line in res:
        print(line)
    bad = [line for ok, line in res if not ok]
    print(f"runAtcEee: {len(res)} cases, {len(bad)} failed")
    for line in bad:
        print("Failed", line)
    sys.exit(1 if bad else 0)


if __name__ == "__main__":
    main()
