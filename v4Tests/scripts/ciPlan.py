#!/usr/bin/env python3
"""Plan of the parallel CI regression (.github/workflows/asn1scc-tests.yml).

The single source of the jobs, the regression legs and their shards:

  ciPlan.py --matrix               JSON list of job names (the matrix of the test jobs)
  ciPlan.py --expected OUT.tsv     the test cases every regression leg must run (regression --list)
  ciPlan.py --run JOB              run the steps of one job; every step runs, exit 1 if one failed
  ciPlan.py --summary RESULTS EXPECTED [--trx DIR]
                                   markdown report (stdout): per leg expected / ran / ok / failed /
                                   missing cases, the PUSCInteropTest methods, the failures, the slowest
                                   cases; exit 1 if a case / test failed or is missing
  ciPlan.py --update-timings RESULTS
                                   rewrite v4Tests/scripts/ci-timings.json from the results of a run
                                   (the regression --json files and the PUSCInteropTest .trx files)

Run from the repository root, inside the asn1scc image (except --summary and --matrix, plain python3).
A regression step writes ci-results/<job>-<n>.json (regression --json); the summary checks that the
shards of each leg together ran exactly the cases of the unsharded leg. The -icdPdus corpus oracle
(icdPdusOracle.py, ORACLE_SHARDS shards appended to existing jobs) writes ci-results/icdpdus-<k>.tsv (never a
.json: every .json there is read as regression results); --expected appends its run list to the expected file as
4-field lines (icdpdus, config, case, pdu), and the summary checks that the shards together ran exactly that list.

Shards are balanced by the measured durations in ci-timings.json (regression --timings: longest
processing time first; PUSCInteropTest: by PUS service, so that a shard builds each service once).
Refresh the file after a run whose shards came out uneven: download the results-* artifacts, run
--update-timings, commit.
"""

import argparse
import collections
import glob
import json
import os
import re
import subprocess
import sys
import xml.etree.ElementTree as ET

REGRESSION = "../regression/bin/Debug/net10.0/regression"
RESULTS_DIR = "ci-results"
PARALLEL = 4   # GitHub-hosted runners of public repositories: 4 vCPU
HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(os.path.dirname(HERE))
TIMINGS = os.path.join(HERE, "ci-timings.json")
PUSC_DIR = os.path.join(REPO, "PUSCInteropTest")
PUSC_KEY = "PUSCInteropTest"     # key of the per-service durations in ci-timings.json


def reg(leg, spark=None, shard=None):
    """A regression step: leg = regression arguments selecting one configuration (as in local-build.sh)."""
    return {"kind": "regression", "leg": leg, "spark": spark, "shard": shard}


def sh(cmd, cwd="v4Tests"):
    return {"kind": "shell", "cmd": cmd, "cwd": cwd}


def load_timings():
    if os.path.exists(TIMINGS):
        with open(TIMINGS) as f:
            return json.load(f)
    return {}


def pusc_methods():
    """(class, method) of every [TestMethod] (also the ignored ones) in the PUSCInteropTest sources."""
    out = []
    for fn in sorted(glob.glob(os.path.join(PUSC_DIR, "*", "*.cs"))):
        text = open(fn, encoding="utf-8-sig").read()
        cls = re.search(r"public class (\w+)", text)
        for m in re.finditer(r"\[TestMethod[^\]]*\]\s*public void (\w+)\(", text):
            out.append((cls.group(1), m.group(1)))
    return out


def service_of(method):
    return re.match(r"S\d+", method).group(0)


def lpt(weights, n):
    """Longest processing time first: {item: weight} -> n lists of items."""
    bins = [[] for _ in range(n)]
    loads = [0.0] * n
    for item, w in sorted(weights.items(), key=lambda kv: (-kv[1], kv[0])):
        j = loads.index(min(loads))
        bins[j].append(item)
        loads[j] += w
    return bins


def scala_shards(n):
    """PUSCInteropTest split by PUS service: every test of a service (all classes) in the same shard, so that
    the shard generates and builds that service once (BuildCache)."""
    methods = pusc_methods()
    services = sorted({service_of(m) for _, m in methods}, key=lambda x: int(x[1:]))
    known = load_timings().get(PUSC_KEY, {})
    default = sorted(known.values())[len(known) // 2] if known else 1.0
    bins = lpt({svc: known.get(svc, default) for svc in services}, n)
    shards = []
    for b in bins:
        names = sorted({m for _, m in methods if service_of(m) in b})
        shards.append("|".join(f"Name={x}" for x in names))
    return shards


def scala(test_filter):
    return [sh("dotnet build Antlr/ && dotnet build parseStg2/ && dotnet build asn1scc.sln", cwd="."),
            sh(f'dotnet test --no-build --filter "{test_filter}" '
               f'--logger "trx;LogFilePrefix=scala" --results-directory ../{RESULTS_DIR}/trx', cwd="PUSCInteropTest")]


def sharded(legs_, k, n):
    return [reg(leg, shard=f"{k}/{n}") for leg in legs_]


# -icdPdus corpus oracle (Issues 379 / 374): one PDU per corpus file and per PUS-C group in the configurations of
# icdPdusOracle.DEFAULT_CONFIGS, sharded by input; ~56 runner-min in all (cycle i379d)
ORACLE = "scripts/icdPdusOracle.py"
ORACLE_ARGS = "--pusc 1"
ORACLE_SHARDS = 7
# the jobs with most slack (means of 5 master runs, 11-12/12/2026: python 9.4 min, ada-rtl-x86 10.2, scala-1 15.2,
# scala-2 16.1, scala-3 17.0, c-4 17.7, ada-rtl-msp430 18.5, c-1 ~15 without the two script checks); the ada-ws8
# shards (27-30 min) are the critical path. The org runs at most 20 jobs at a time: no new job.
ORACLE_JOBS = ["c-1", "ada-rtl-x86", "scala-1", "scala-2", "scala-3", "c-4", "ada-rtl-msp430"]


def oracle_shard(k):
    step = sh(f"python3 ./{ORACLE} {ORACLE_ARGS} --shard {k}/{ORACLE_SHARDS} -j {PARALLEL} "
              f"--out work_dir/icdpdus-oracle-{k} --results ../{RESULTS_DIR}/icdpdus-{k}.tsv")
    step["oracle_shard"] = k
    return step


def check_oracle_shards(jobs):
    """Every shard 1..ORACLE_SHARDS exactly once (fails --matrix in the image job, before any runner minute)."""
    got = sorted(s["oracle_shard"] for steps in jobs.values() for s in steps if "oracle_shard" in s)
    if got != list(range(1, ORACLE_SHARDS + 1)):
        sys.exit(f"ciPlan: -icdPdus oracle shards {got}, expected 1..{ORACLE_SHARDS} once each")


ADA_WS8_SHARDS = 3
GNATA_SHARDS = 2
GNATA_LEGS = ["-l Ada -ws 8 -s false --ada-assertions", "-l Ada -ws 8 -s false -acnv2 --ada-assertions"]
C_SHARDS = 4
SCALA_SHARDS = 3
C_LEGS = ["-l c -ws 4 -s false", "-l c -ws 4 -s false -acnv2",
          "-l c -ws 8 -s true -ig", "-l c -ws 8 -s true", "-l c -ws 8 -s false",
          "-l c -ws 8 -s true -acnv2", "-l c -ws 8 -s false -acnv2"]


def build_jobs():
    jobs = collections.OrderedDict()
    jobs["ada-rtl-x86"] = [sh("./scripts/proveAdaRtl.sh x86")]
    jobs["ada-rtl-msp430"] = [sh("./scripts/proveAdaRtl.sh msp430")]
    jobs["ada-ws4"] = [reg("-l Ada -ws 4 -s false"), reg("-l Ada -ws 4 -s false -acnv2")]
    # -slim narrows the Ada types (Issues 99, 103 compiled in C but not in Ada); the RUN_SPARK proof runs without -slim
    jobs["ada-ws8-slim"] = [reg("-l Ada -ws 8 -s true")]
    for suffix, leg in [("", "-l Ada -ws 8 -s false"), ("-acnv2", "-l Ada -ws 8 -s false -acnv2")]:
        for k in range(1, ADA_WS8_SHARDS + 1):
            jobs[f"ada-ws8{suffix}-{k}"] = [reg(leg, shard=f"{k}/{ADA_WS8_SHARDS}")]
    # every C leg split over the C jobs; script checks: c-2 (below), the wire tests in python, the icd-pdus cases
    # in ada-rtl-x86 (c-1 ran both after its shards: 39-56 min, the critical path of every run until cycle i379d)
    for k in range(1, C_SHARDS + 1):
        jobs[f"c-{k}"] = sharded(C_LEGS, k, C_SHARDS)
    jobs["ada-rtl-x86"] += [sh("./scripts/runIcdPdusTests.sh")]
    jobs["c-2"] += [sh("python3 ./scripts/runIcdTests.py --require-excel"),
                    sh("python3 ./scripts/runTests.py -l c --xer"),
                    # the CHOICE selector comparisons of the guarded Equal checks: the same in Ada as in C (cycle 15i), ~1 min
                    sh("python3 ./scripts/checkAtcVrParity.py --self-test test-cases/acn/22-modules/*.asn1 "
                       "test-cases/acn/10-SEQEUENCE/033.asn1 test-cases/acn/10-SEQEUENCE/034.asn1")]
    jobs["ada-ws4"] += [sh("python3 ./scripts/runTests.py -l Ada --xer")]
    jobs["python"] = [reg("-l python -ws 4 -s false"), reg("-l python -ws 8 -s false"),
                      sh("uvx --python=3.11 pytest tests -v", cwd="asn1python"),
                      sh("./tools/check_generated_code.sh", cwd="asn1python"),
                      # property test of the range algebra (CommonTypes.uperIntersection / uperUnion, Issue 173): ~10 s
                      sh("./scripts/checkRangeAlgebra.sh"),
                      # byte-exact acn-v2 / uPER wire tests (C, Ada, ASan / UBSan), ~18-21 min
                      sh("./scripts/runWireTests.sh")]
    jobs["rust"] = [reg("-l Rust -ws 4 -s false"), reg("-l Rust -ws 8 -s false")]
    # Ada automatic tests with -gnata (Pre / Post / Assert / Assume / Loop_Invariant checked at run time, Issue 115):
    # two shards per mode, appended to the four shortest jobs (the org runs at most 20 jobs at a time: no new job)
    for (job, leg, k) in [("ada-rtl-msp430", GNATA_LEGS[0], 1), ("ada-ws8-slim", GNATA_LEGS[0], 2),
                          ("ada-ws4", GNATA_LEGS[1], 1), ("rust", GNATA_LEGS[1], 2)]:
        jobs[job].append(reg(leg, shard=f"{k}/{GNATA_SHARDS}"))
    for k, f in enumerate(scala_shards(SCALA_SHARDS), 1):
        jobs[f"scala-{k}"] = scala(f)
    # the oracle shards last: its kept work dirs (failing runs, work_dir/icdpdus-oracle-<k>) are uploaded with the
    # failed regression cases
    for k, job in enumerate(ORACLE_JOBS, 1):
        jobs[job].append(oracle_shard(k))
    check_oracle_shards(jobs)
    return jobs


def legs(jobs):
    """The distinct regression configurations, in plan order."""
    seen = []
    for steps in jobs.values():
        for s in steps:
            if s["kind"] == "regression" and s["leg"] not in seen:
                seen.append(s["leg"])
    return seen


def regression_cmd(step, out_json):
    cmd = f"{REGRESSION} {step['leg']} -p {PARALLEL}"
    if step["spark"]:
        cmd += f" --spark {step['spark']}"
    if step["shard"]:
        cmd += f" --shard {step['shard']}"
    if os.path.exists(TIMINGS):
        cmd += f" --timings {TIMINGS}"
    return cmd + f" --json {out_json}"


def run_job(name, jobs):
    root = os.getcwd()
    os.makedirs(RESULTS_DIR, exist_ok=True)
    failed = []
    for n, step in enumerate(jobs[name], 1):
        if step["kind"] == "regression":
            cwd = "v4Tests"
            cmd = regression_cmd(step, os.path.join(root, RESULTS_DIR, f"{name}-{n}.json"))
        else:
            cwd, cmd = step["cwd"], step["cmd"]
        print(f"=== [{name} {n}/{len(jobs[name])}] ({cwd}) {cmd}", flush=True)
        rc = subprocess.call(cmd, shell=True, cwd=os.path.join(root, cwd), executable="/bin/bash")
        print(f"=== [{name} {n}/{len(jobs[name])}] exit code {rc}", flush=True)
        if rc != 0:
            failed.append(f"step {n}: {cmd} (exit {rc})")
    with open(os.path.join(RESULTS_DIR, f"{name}.steps.json"), "w") as f:
        json.dump({"job": name, "failed": failed}, f)
    for line in failed:
        print(f"FAILED {line}")
    return 1 if failed else 0


def write_expected(out, jobs):
    with open(out, "w") as f:
        for leg in legs(jobs):
            listing = subprocess.run(f"{REGRESSION} {leg} --list", shell=True, cwd="v4Tests",
                                     executable="/bin/bash", check=True, capture_output=True, text=True).stdout
            for line in listing.splitlines():
                if line.strip():
                    f.write(line + "\n")
        # the runs of the -icdPdus oracle (all shards): icdpdus<TAB>config<TAB>case<TAB>pdu
        listing = subprocess.run(f"python3 ./{ORACLE} {ORACLE_ARGS} --list", shell=True, cwd="v4Tests",
                                 executable="/bin/bash", check=True, capture_output=True, text=True).stdout
        for line in listing.splitlines():
            if line.strip():
                f.write("icdpdus\t" + line + "\n")
    return 0


def leg_key(entry):
    # gnata (regression --ada-assertions) only when set: the keys of the other legs (and ci-timings.json) unchanged
    return f"l={entry['lang']} ws={entry['ws']} slim={str(entry['slim']).lower()} " \
           f"ig={str(entry['ig']).lower()} acnv2={str(entry['acnv2']).lower()}" + \
           (" gnata=true" if entry.get("gnata") else "")


def summary(results_dir, expected_file, trx_dir):
    expected = collections.defaultdict(set)
    oracle_expected = {}
    with open(expected_file) as f:
        for line in f:
            parts = line.rstrip("\n").split("\t")
            if len(parts) == 4 and parts[0] == "icdpdus":
                oracle_expected[(parts[1], parts[2])] = parts[3]
                continue
            if len(parts) < 6:
                continue
            cid, rest = parts[0], dict(p.split("=", 1) for p in parts[1:])
            key = f"l={rest['l']} ws={rest['ws']} slim={rest['slim']} ig={rest['ig']} acnv2={rest['acnv2']}" + \
                  (" gnata=true" if rest.get("gnata") == "true" else "")
            expected[key].add(cid)

    ran = collections.defaultdict(list)
    for fn in sorted(glob.glob(os.path.join(results_dir, "**", "*.json"), recursive=True)):
        if fn.endswith(".steps.json"):
            continue
        with open(fn) as f:
            for e in json.load(f):
                ran[leg_key(e)].append(e)

    step_failures = []
    for fn in sorted(glob.glob(os.path.join(results_dir, "**", "*.steps.json"), recursive=True)):
        with open(fn) as f:
            d = json.load(f)
        step_failures += [f"{d['job']}: {x}" for x in d["failed"]]

    bad = False
    out = ["## Regression legs", "",
           "| leg | expected | ran | OK | failed | missing | duplicated | case-seconds |",
           "|---|---:|---:|---:|---:|---:|---:|---:|"]
    failures, all_entries = [], []
    for key in sorted(set(expected) | set(ran)):
        entries = ran.get(key, [])
        ids = [e["id"] for e in entries]
        dup = len(ids) - len(set(ids))
        missing = expected.get(key, set()) - set(ids)
        extra = set(ids) - expected.get(key, set())
        nok = sum(e["ok"] for e in entries)
        nfail = len(entries) - nok
        secs = sum(e["seconds"] for e in entries)
        if nfail or missing or dup or extra:
            bad = True
        out.append(f"| {key} | {len(expected.get(key, ()))} | {len(entries)} | {nok} | {nfail} | "
                   f"{len(missing)} | {dup} | {secs:.0f} |")
        failures += [(key, e) for e in entries if not e["ok"]]
        failures += [(key, {"id": m, "message": "MISSING: no shard ran this case", "workDir": ""}) for m in sorted(missing)]
        failures += [(key, {"id": x, "message": "UNEXPECTED: not in the unsharded list", "workDir": ""}) for x in sorted(extra)]
        all_entries += [(key, e) for e in entries]
    total_ok = sum(1 for _, e in all_entries if e["ok"])
    out += ["", f"Total: {len(all_entries)} cases run, {total_ok} OK "
                f"(the `--> OK` lines of the sequential flow)."]
    # cases that failed in a configuration their file marks KNOWN_FAILURE(...): counted OK, listed here
    known = [(key, e) for key, e in all_entries if e["ok"] and (e.get("message") or "").startswith("KNOWN_FAILURE(")]
    if known:
        out += ["", f"## Known failures ({len(known)}, KNOWN_FAILURE markers: counted OK)", ""]
        for key, e in known:
            msg = e["message"].strip().splitlines()
            out.append(f"- **{e['id']}** ({key}): `{msg[0][:300]}`")

    oracle_out, oracle_bad = oracle_summary(results_dir, oracle_expected)
    out += oracle_out
    bad = bad or oracle_bad

    if trx_dir is not None:
        expected_methods = collections.Counter(pusc_methods())
        seen = collections.Counter()
        per_class = collections.defaultdict(collections.Counter)
        for cls, name, outcome, secs in trx_results(trx_dir):
            seen[(cls, name)] += 1
            per_class[cls][outcome] += 1
            per_class[cls]["seconds"] += secs
        missing = sorted(set(expected_methods) - set(seen))
        dups = sorted(k for k, v in seen.items() if v > 1)
        failed_tests = sum(c["Failed"] for c in per_class.values())
        if missing or dups or failed_tests:
            bad = True
        out += ["", "## PUSCInteropTest (dotnet test)", "",
                "| class | passed | failed | skipped | seconds |", "|---|---:|---:|---:|---:|"]
        tot = collections.Counter()
        for cls in sorted({c for c, _ in expected_methods} | set(per_class)):
            c = per_class.get(cls, collections.Counter())
            tot.update(c)
            out.append(f"| {cls} | {c['Passed']} | {c['Failed']} | {c['NotExecuted']} | {c['seconds']:.0f} |")
        out.append(f"| **total** | {tot['Passed']} | {tot['Failed']} | {tot['NotExecuted']} | {tot['seconds']:.0f} |")
        out.append("")
        out.append(f"Test methods in the sources: {sum(expected_methods.values())}, in the results: "
                   f"{sum(seen.values())}, missing: {len(missing)}, duplicated: {len(dups)}.")
        out += [f"- MISSING {c}.{m}" for c, m in missing[:50]] + [f"- DUPLICATED {c}.{m}" for c, m in dups[:50]]

    if step_failures:
        bad = True
        out += ["", "## Failed steps", ""] + [f"- `{x}`" for x in step_failures]
    if failures:
        out += ["", f"## Failed / missing cases ({len(failures)})", ""]
        for key, e in failures[:200]:
            msg = (e.get("message") or "").strip().splitlines()
            out.append(f"- **{e['id']}** ({key}){' wd=' + e['workDir'] if e.get('workDir') else ''}: "
                       f"`{(msg[0] if msg else '')[:300]}`")
    slow = sorted(all_entries, key=lambda ke: -ke[1]["seconds"])[:15]
    if slow:
        out += ["", "## Slowest cases", "", "| case | leg | seconds |", "|---|---|---:|"]
        out += [f"| {e['id']} | {key} | {e['seconds']} |" for key, e in slow]
    print("\n".join(out))
    return 1 if bad else 0


ORACLE_STATUSES = ("OK", "SKIP", "XFAIL", "FAIL", "XPASS")


def oracle_summary(results_dir, expected):
    """Section of the -icdPdus oracle: per configuration expected / ran / statuses / missing / duplicated, the expected
    failures with their reasons, the failures and XPASS with their reproduce command. (lines, bad)"""
    ran = collections.defaultdict(list)
    for fn in sorted(glob.glob(os.path.join(results_dir, "**", "icdpdus-*.tsv"), recursive=True)):
        with open(fn, encoding="utf-8") as f:
            for line in f:
                p = line.rstrip("\n").split("\t")
                if len(p) < 7:
                    continue
                ran[(p[0], p[1])].append({"config": p[0], "case": p[1], "pdu": p[2], "status": p[3],
                                          "seconds": float(p[4]), "message": p[5], "note": p[6]})
    if not expected and not ran:
        return [], False
    missing = sorted(set(expected) - set(ran))
    extra = sorted(set(ran) - set(expected))
    dups = sorted(k for k, v in ran.items() if len(v) > 1)
    entries = [e for v in ran.values() for e in v]
    # the PDU a shard picked must be the build job's (same image: a difference means the pick is not deterministic)
    other_pdu = sorted({(e["config"], e["case"]) for e in entries
                        if (e["config"], e["case"]) in expected and e["pdu"] != expected[(e["config"], e["case"])]})
    per = collections.defaultdict(collections.Counter)
    for e in entries:
        per[e["config"]][e["status"]] += 1
        per[e["config"]]["seconds"] += e["seconds"]
    for c, _ in expected:
        per[c]["expected"] += 1
    for c, _ in missing:
        per[c]["missing"] += 1
    for c, _ in dups:
        per[c]["duplicated"] += 1
    out = ["", "## -icdPdus corpus oracle (icdPdusOracle.py)", "",
           "| configuration | expected | ran | " + " | ".join(ORACLE_STATUSES) + " | missing | duplicated | seconds |",
           "|---|" + "---:|" * (len(ORACLE_STATUSES) + 5)]
    for c in sorted(per):
        n = per[c]
        out.append(f"| {c} | {n['expected']} | {sum(n[s] for s in ORACLE_STATUSES)} | " +
                   " | ".join(str(n[s]) for s in ORACLE_STATUSES) +
                   f" | {n['missing']} | {n['duplicated']} | {n['seconds']:.0f} |")
    bad_entries = [e for e in entries if e["status"] in ("FAIL", "XPASS")]
    xfail = [e for e in entries if e["status"] == "XFAIL"]
    bad = bool(bad_entries or missing or extra or dups or other_pdu)
    out += ["", f"Runs: {len(entries)}, expected {len(expected)}; missing {len(missing)}, unexpected {len(extra)}, "
                f"duplicated {len(dups)}, other PDU {len(other_pdu)} (the shards together must run exactly the build "
                f"job's `--list`)."]
    if xfail:
        out += ["", f"Expected failures (EXPECTED entries of icdPdusOracle.py, {len(xfail)}):", ""]
        out += [f"- {e['config']} {e['case']} (PDU {e['pdu']}): {e['note']}" for e in xfail]
    if bad_entries:
        out += ["", f"Failures ({len(bad_entries)}):", ""]
        for e in bad_entries[:100]:
            out.append(f"- **{e['status']}** {e['config']} {e['case']} (PDU {e['pdu']}): `{e['message'][:300]}` "
                       f"— {e['note']}")
    for what, keys in (("MISSING (no shard ran it)", missing), ("UNEXPECTED (not in the list)", extra),
                       ("DUPLICATED", dups), ("OTHER PDU than the build job's list", other_pdu)):
        out += [f"- {what}: {c} {cs}" for c, cs in keys[:50]]
    return out, bad


def trx_results(trx_dir):
    """(class, method, outcome, seconds) of every test result in the .trx files under trx_dir."""
    ns = {"t": "http://microsoft.com/schemas/VisualStudio/TeamTest/2010"}
    for fn in glob.glob(os.path.join(trx_dir, "**", "*.trx"), recursive=True):
        root = ET.parse(fn).getroot()
        names = {}
        for ut in root.iter(f"{{{ns['t']}}}UnitTest"):
            tm = ut.find("t:TestMethod", ns)
            names[ut.get("id")] = (tm.get("className").split(".")[-1], tm.get("name"))
        for r in root.iter(f"{{{ns['t']}}}UnitTestResult"):
            cls, name = names[r.get("testId")]
            h, m, sec = r.get("duration", "0:0:0").split(":")
            yield cls, name, r.get("outcome"), int(h) * 3600 + int(m) * 60 + float(sec)


def update_timings(results_dir):
    timings = collections.defaultdict(dict)
    for fn in sorted(glob.glob(os.path.join(results_dir, "**", "*.json"), recursive=True)):
        if fn.endswith(".steps.json"):
            continue
        with open(fn) as f:
            for e in json.load(f):
                timings[leg_key(e)][e["id"]] = e["seconds"]
    per_service = collections.Counter()
    for _, name, _, secs in trx_results(results_dir):
        per_service[service_of(name)] += secs
    if per_service:
        timings[PUSC_KEY] = {k: round(v, 1) for k, v in per_service.items()}
    out = {k: dict(sorted(v.items())) for k, v in sorted(timings.items())}
    with open(TIMINGS, "w") as f:
        json.dump(out, f, indent=0, sort_keys=True)
        f.write("\n")
    print(f"{TIMINGS}: {sum(len(v) for v in out.values())} entries")
    return 0


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    g = ap.add_mutually_exclusive_group(required=True)
    g.add_argument("--matrix", action="store_true")
    g.add_argument("--expected", metavar="OUT")
    g.add_argument("--run", metavar="JOB")
    g.add_argument("--summary", nargs=2, metavar=("RESULTS", "EXPECTED"))
    g.add_argument("--update-timings", metavar="RESULTS")
    ap.add_argument("--trx", metavar="DIR")
    a = ap.parse_args()
    jobs = build_jobs()
    if a.matrix:
        print(json.dumps(list(jobs)))
        return 0
    if a.update_timings:
        return update_timings(a.update_timings)
    if a.expected:
        return write_expected(a.expected, jobs)
    if a.run:
        if a.run not in jobs:
            sys.exit(f"unknown job {a.run}; jobs: {', '.join(jobs)}")
        return run_job(a.run, jobs)
    return summary(a.summary[0], a.summary[1], a.trx)


if __name__ == "__main__":
    sys.exit(main())
