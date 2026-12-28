#!/usr/bin/env python3
"""Plan of the parallel CI regression (.github/workflows/asn1scc-tests.yml).

The single source of the jobs, the regression legs and their shards:

  ciPlan.py --matrix               JSON list of job names (the matrix of the test jobs)
  ciPlan.py --expected OUT.tsv     the test cases every regression leg must run (regression --list)
  ciPlan.py --run JOB              run the steps of one job; every step runs, exit 1 if one failed (the
                                   PUSCInteropTest step of a scala-* job retries its failed tests once when
                                   they all have the Scala sbt flake signature: pusc_retry)
  ciPlan.py --summary RESULTS EXPECTED [--trx DIR]
                                   markdown report (stdout): per leg expected / ran / ok / failed /
                                   missing cases, the PUSCInteropTest methods, the failures, the slowest
                                   cases; exit 1 if a case / test failed or is missing
  ciPlan.py --self-test           fixtures of the summary checks of the -icdPdus oracle (also run in job c-1)
  ciPlan.py --update-timings RESULTS
                                   rewrite v4Tests/scripts/ci-timings.json from the results of a run
                                   (the regression --json files and the PUSCInteropTest .trx files)

Run from the repository root, inside the asn1scc image (except --summary and --matrix, plain python3).
A regression step writes ci-results/<job>-<n>.json (regression --json); the summary checks that the
shards of each leg together ran exactly the cases of the unsharded leg. The -icdPdus corpus oracle
(icdPdusOracle.py, ORACLE_SHARDS shards appended to existing jobs) writes ci-results/icdpdus-<k>.tsv (never a
.json: every .json there is read as regression results); --expected appends its plan to the expected file as
lines (icdpdus, shard, config, case, pdu, plan), and the summary checks that every shard reported exactly its
planned rows, with statuses of the closed set that agree with the plan. The summary also requires the steps file
of every job of the matrix.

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


def pusc_test_cmd(test_filter, prefix="scala"):
    return (f'dotnet test --no-build --filter "{test_filter}" '
            f'--logger "trx;LogFilePrefix={prefix}" --results-directory ../{RESULTS_DIR}/trx')


def scala(test_filter):
    test = sh(pusc_test_cmd(test_filter), cwd="PUSCInteropTest")
    test["retry"] = "pusc"      # run_job: one retry of the failed tests that match the Scala sbt flake (pusc_retry)
    return [sh("dotnet build Antlr/ && dotnet build parseStg2/ && dotnet build asn1scc.sln", cwd="."), test]


# --- PUSCInteropTest: one retry of the Scala sbt flake (cycle scf, 2026-12) ------------------------------------
# 13 scala-* jobs (6-15/12/2026, all on AWS-hosted runners) failed because the sbt launcher could not download
# sbt at the job's first `sbt` (the image had no sbt caches; fixed in the Dockerfile) and BuildCache.StartSBT took
# the short failed output for a success: every Scala build "passed" in ~5 s, every interop test failed with all
# Scala .dat files "missing". A failed test step is retried once, only its failed tests, and only when every
# failure has one of these two signatures (never a "bytes differ" or any other failure). The retry's .trx replaces
# the failed results: the first .trx is kept as <name>.trx.first-attempt (not read by the summary) and rewritten
# without the retried tests, so that every [TestMethod] is counted exactly once.
TRX_NS = "http://microsoft.com/schemas/VisualStudio/TeamTest/2010"


def scala_flake_reason(message):
    """Why a failed PUSCInteropTest message is the Scala sbt flake, or None (no retry)."""
    m = message or ""
    if "bytes differ" in m:
        return None
    # BuildCache.CompileScala since cycle scf: the sbt launcher itself failed (download / boot of sbt)
    if m.startswith("Assert.IsTrue failed. Scala compile failed") and "[launcher]" in m:
        return "sbt launcher failed"
    # before cycle scf (the launcher failure taken for a success): no Scala .dat file at all
    hit = re.match(r"Assert\.IsTrue failed\. Scala vs C \((ACN|UPER)\): (\d+) mismatch, 0 ok\. \[(.*)\]$", m, re.S)
    if hit and all(x.strip().endswith(": missing for Scala") for x in hit.group(3).split(", ")):
        return "every Scala .dat missing"
    return None


def trx_failed(trx_file):
    """[(full class name, method, message)] of the failed results of one .trx file."""
    ns = {"t": TRX_NS}
    root = ET.parse(trx_file).getroot()
    names = {ut.get("id"): (ut.find("t:TestMethod", ns).get("className"), ut.find("t:TestMethod", ns).get("name"))
             for ut in root.iter(f"{{{TRX_NS}}}UnitTest")}
    out = []
    for r in root.iter(f"{{{TRX_NS}}}UnitTestResult"):
        if r.get("outcome") == "Failed":
            msg = r.find("t:Output/t:ErrorInfo/t:Message", ns)
            out.append(names[r.get("testId")] + ((msg.text or "") if msg is not None else "",))
    return out


def retry_plan(trx_file):
    """(tests to retry [(class, method, reason, message)], rejected [(class, method, message)]): retry only when
    every failed test has the flake signature."""
    failed = trx_failed(trx_file)
    plan = [(c, m, scala_flake_reason(msg), msg) for c, m, msg in failed]
    rejected = [(c, m, msg) for c, m, why, msg in plan if why is None]
    return ([] if rejected else plan), rejected


def drop_results(trx_file, tests):
    """Keep trx_file as trx_file.first-attempt; rewrite trx_file without the results of tests {(class, method)}."""
    ET.register_namespace("", TRX_NS)
    tree = ET.parse(trx_file)
    root = tree.getroot()
    ids = {ut.get("id") for ut in root.iter(f"{{{TRX_NS}}}UnitTest")
           if (ut.find(f"{{{TRX_NS}}}TestMethod").get("className"),
               ut.find(f"{{{TRX_NS}}}TestMethod").get("name")) in tests}
    for results in root.iter(f"{{{TRX_NS}}}Results"):
        for r in list(results):
            if r.tag == f"{{{TRX_NS}}}UnitTestResult" and r.get("testId") in ids:
                results.remove(r)
    os.replace(trx_file, trx_file + ".first-attempt")
    tree.write(trx_file, encoding="utf-8", xml_declaration=True)


def pusc_retry(label, trx_dir, new_trx, cwd):
    """Retry the failed tests of a PUSCInteropTest step once if they are the Scala sbt flake. Returns (rc, record):
    rc None = not retried (the step's failure stands), record = the entry of the steps file."""
    if len(new_trx) != 1:
        print(f"=== [{label}] no retry: {len(new_trx)} new .trx files (want 1)", flush=True)
        return None, None
    plan, rejected = retry_plan(new_trx[0])
    if not plan:
        why = (f"{len(rejected)} failed test(s) without the Scala sbt flake signature, e.g. {rejected[0][0]}."
               f"{rejected[0][1]}: {rejected[0][2][:200]}") if rejected else "no failed test in the .trx"
        print(f"=== [{label}] no retry: {why}", flush=True)
        return None, None
    tests = sorted({(c, m) for c, m, _, _ in plan})
    reasons = sorted({why for _, _, why, _ in plan})
    print(f"=== [{label}] RETRY: {len(tests)} failed PUSCInteropTest test(s), all with the Scala sbt flake "
          f"signature ({'; '.join(reasons)}); first message: {plan[0][3][:300]}", flush=True)
    drop_results(new_trx[0], set(tests))
    before = set(glob.glob(os.path.join(trx_dir, "*.trx")))
    cmd = pusc_test_cmd("|".join(f"FullyQualifiedName={c}.{m}" for c, m in tests), prefix="scala-retry")
    print(f"=== [{label} retry] ({cwd}) {cmd}", flush=True)
    rc = subprocess.call(cmd, shell=True, cwd=cwd, executable="/bin/bash")
    after = sorted(set(glob.glob(os.path.join(trx_dir, "*.trx"))) - before)
    outcomes = collections.Counter(o for f in after for _, _, o, _ in trx_results_file(f))
    print(f"=== [{label} retry] exit code {rc}, results {dict(outcomes)}", flush=True)
    return rc, {"tests": [f"{c.split('.')[-1]}.{m}" for c, m in tests], "reasons": reasons,
                "first_message": plan[0][3][:300], "rc": rc, "outcomes": dict(outcomes)}


def sharded(legs_, k, n):
    return [reg(leg, shard=f"{k}/{n}") for leg in legs_]


# -icdPdus corpus oracle (Issues 379 / 374): one PDU per corpus file and per PUS-C group in the configurations of
# icdPdusOracle.DEFAULT_CONFIGS, sharded by input; ~56 runner-min in all (cycle i379d)
ORACLE = "scripts/icdPdusOracle.py"
ORACLE_ARGS = "--pusc 1"
ORACLE_SHARDS = 7
# appended to the shorter jobs (minutes without a shard, runs of 23-24/12/2026: scala-1 13, scala-2 / -3 ~18, c-2, c-4
# and ada-ws8-slim ~20, ada-rtl-msp430 20). Compare steps, not jobs: the same step takes up to 1.6 times longer on some
# runners. The org runs at most 20 jobs at a time: no new job.
ORACLE_JOBS = ["ada-ws8-slim", "c-2", "scala-1", "scala-2", "scala-3", "c-4", "ada-rtl-msp430"]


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
    jobs["ada-rtl-x86"] += [sh("./scripts/runIcdPdusTests.sh"),
                            # C automatic tests with -eee 1 over the ENUMERATED / CHOICE / parameter folders, legacy and
                            # --acn-v2 (cycle en2: no other leg uses -eee; Issues 462, 466 showed only there), ~6 min
                            sh("python3 ./scripts/runAtcEee.py")]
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
                      # byte-exact acn-v2 / uPER wire tests (C, Ada, ASan / UBSan): 36 min one after the other, so
                      # the script runs its parts 4 at a time
                      sh("./scripts/runWireTests.sh")]
    jobs["rust"] = [reg("-l Rust -ws 4 -s false"), reg("-l Rust -ws 8 -s false"), sh("cargo test", cwd="asn1rust")]
    # Ada automatic tests with -gnata (Pre / Post / Assert / Assume / Loop_Invariant checked at run time, Issue 115):
    # two shards per mode, appended to the four shortest jobs (the org runs at most 20 jobs at a time: no new job)
    for (job, leg, k) in [("ada-rtl-msp430", GNATA_LEGS[0], 1), ("ada-ws8-slim", GNATA_LEGS[0], 2),
                          ("ada-ws4", GNATA_LEGS[1], 1), ("rust", GNATA_LEGS[1], 2)]:
        jobs[job].append(reg(leg, shard=f"{k}/{GNATA_SHARDS}"))
    for k, f in enumerate(scala_shards(SCALA_SHARDS), 1):
        jobs[f"scala-{k}"] = scala(f)
    # fixtures of the oracle's verdict / plan and of the summary checks (~5 s)
    jobs["c-1"].append(sh(f"python3 ./{ORACLE} --self-test && python3 ./scripts/ciPlan.py --self-test"))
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
    failed, retries = [], []
    for n, step in enumerate(jobs[name], 1):
        if step["kind"] == "regression":
            cwd = "v4Tests"
            cmd = regression_cmd(step, os.path.join(root, RESULTS_DIR, f"{name}-{n}.json"))
        else:
            cwd, cmd = step["cwd"], step["cmd"]
        label = f"{name} {n}/{len(jobs[name])}"
        trx_dir = os.path.join(root, RESULTS_DIR, "trx")
        trx_before = set(glob.glob(os.path.join(trx_dir, "*.trx")))
        print(f"=== [{label}] ({cwd}) {cmd}", flush=True)
        rc = subprocess.call(cmd, shell=True, cwd=os.path.join(root, cwd), executable="/bin/bash")
        print(f"=== [{label}] exit code {rc}", flush=True)
        if rc != 0 and step.get("retry") == "pusc":
            new_trx = sorted(set(glob.glob(os.path.join(trx_dir, "*.trx"))) - trx_before)
            retry_rc, record = pusc_retry(label, trx_dir, new_trx, os.path.join(root, cwd))
            if record is not None:
                retries.append(dict(record, step=n))
                rc = retry_rc
        if rc != 0:
            failed.append(f"step {n}: {cmd} (exit {rc}{', after a retry' if retries and retries[-1]['step'] == n else ''})")
    with open(os.path.join(RESULTS_DIR, f"{name}.steps.json"), "w") as f:
        json.dump({"job": name, "failed": failed, "retries": retries}, f)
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
        # the plan of the -icdPdus oracle, per shard: icdpdus<TAB>k<TAB>config<TAB>case<TAB>pdu<TAB>plan
        for k in range(1, ORACLE_SHARDS + 1):
            listing = subprocess.run(f"python3 ./{ORACLE} {ORACLE_ARGS} --shard {k}/{ORACLE_SHARDS} --list",
                                     shell=True, cwd="v4Tests", executable="/bin/bash", check=True,
                                     capture_output=True, text=True).stdout
            for line in listing.splitlines():
                if line.strip():
                    f.write("icdpdus\t" + line + "\n")
    return 0


def leg_key(entry):
    # gnata (regression --ada-assertions) only when set: the keys of the other legs (and ci-timings.json) unchanged
    return f"l={entry['lang']} ws={entry['ws']} slim={str(entry['slim']).lower()} " \
           f"ig={str(entry['ig']).lower()} acnv2={str(entry['acnv2']).lower()}" + \
           (" gnata=true" if entry.get("gnata") else "")


def summary(results_dir, expected_file, trx_dir, job_names):
    expected = collections.defaultdict(set)
    oracle_expected = {}
    with open(expected_file) as f:
        for line in f:
            parts = line.rstrip("\n").split("\t")
            if parts[0] == "icdpdus":
                # icdpdus, shard, config, case, pdu, plan
                oracle_expected[(parts[1], parts[2], parts[3])] = (parts[4], parts[5])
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

    step_failures, steps_seen, retried = [], collections.Counter(), []
    for fn in sorted(glob.glob(os.path.join(results_dir, "**", "*.steps.json"), recursive=True)):
        with open(fn) as f:
            d = json.load(f)
        steps_seen[d["job"]] += 1
        step_failures += [f"{d['job']}: {x}" for x in d["failed"]]
        retried += [(d["job"], r) for r in d.get("retries", [])]
    # every job of the matrix must have written its steps file (a job that stopped before the end of its steps,
    # e.g. in a script check after its regression results, leaves none)
    step_failures += [f"{j}: no {j}.steps.json (the job did not finish its steps)" for j in job_names
                      if steps_seen[j] == 0]
    step_failures += [f"{j}: {n} steps files" for j, n in sorted(steps_seen.items()) if n > 1]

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
    if retried:
        out += ["", f"## Retried PUSCInteropTest tests ({sum(len(r['tests']) for _, r in retried)}, Scala sbt flake: "
                    f"counted by the retry's result)", ""]
        for job, r in retried:
            out.append(f"- **{job}** step {r['step']}: {len(r['tests'])} test(s) retried once ({'; '.join(r['reasons'])}), "
                       f"retry exit code {r['rc']}, results {r['outcomes']}: {', '.join(r['tests'])}")
            out.append(f"  - first attempt: `{r['first_message'][:300]}`")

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


def oracle_statuses():
    sys.path.insert(0, HERE)
    import icdPdusOracle
    return icdPdusOracle.STATUSES, icdPdusOracle.BAD


def oracle_summary(results_dir, expected):
    """Section of the -icdPdus oracle. expected: {(shard, config, case): (pdu, plan)} from expected.tsv. A row
    passes only when its shard file reported it exactly once, with a status of the closed set that agrees with its
    plan (SKIP iff planned skip, XFAIL for a planned generation error) and the planned PDU. (lines, bad)"""
    statuses, bad_statuses = oracle_statuses()
    ran = collections.defaultdict(list)
    files_of = collections.defaultdict(list)   # shard -> its result files: exactly one (no pooling across artifacts)
    for fn in sorted(glob.glob(os.path.join(results_dir, "**", "icdpdus-*.tsv"), recursive=True)):
        m = re.fullmatch(r"icdpdus-(\d+)\.tsv", os.path.basename(fn))
        if not m:
            continue
        files_of[m.group(1)].append(os.path.relpath(fn, results_dir))
        with open(fn, encoding="utf-8") as f:
            for line in f:
                p = line.rstrip("\n").split("\t")
                if len(p) != 7:
                    p = (p + [""] * 7)[:6] + ["malformed row"]
                    p[3] = "MALFORMED"
                try:
                    secs = float(p[4])
                except ValueError:
                    secs = 0.0
                ran[(m.group(1), p[0], p[1])].append({"shard": m.group(1), "config": p[0], "case": p[1],
                                                      "pdu": p[2], "status": p[3], "seconds": secs,
                                                      "message": p[5], "note": p[6]})
    if not expected and not ran:
        return [], False
    missing = sorted(set(expected) - set(ran))
    extra = sorted(set(ran) - set(expected))
    dups = sorted(k for k, v in ran.items() if len(v) > 1)
    entries = [e for v in ran.values() for e in v]
    problems = []   # (what, entry)
    for e in entries:
        key = (e["shard"], e["config"], e["case"])
        if e["status"] not in statuses:
            problems.append(("INVALID STATUS " + repr(e["status"]), e))
        if key not in expected:
            continue
        pdu, planned = expected[key]
        if e["pdu"] != pdu:
            problems.append((f"OTHER PDU than planned ({pdu})", e))
        if planned.startswith("skip:") and e["status"] != "SKIP":
            problems.append(("planned skip, reported " + e["status"], e))
        if e["status"] == "SKIP" and not planned.startswith("skip:"):
            problems.append(("UNPLANNED SKIP (plan: " + planned + ")", e))
        if planned.startswith("error:") and e["status"] not in ("XFAIL",) + bad_statuses:
            problems.append(("planned generation error, reported " + e["status"], e))
        if e["status"] == "XFAIL" and not planned.startswith(("xfail:", "error:")):
            problems.append(("XFAIL of a row not planned as an expected failure (plan: " + planned + ")", e))
    per = collections.defaultdict(collections.Counter)
    for e in entries:
        per[e["config"]][e["status"] if e["status"] in statuses else "invalid"] += 1
        per[e["config"]]["seconds"] += e["seconds"]
    for _, c, _ in expected:
        per[c]["expected"] += 1
    for _, c, _ in missing:
        per[c]["missing"] += 1
    for _, c, _ in dups:
        per[c]["duplicated"] += 1
    cols = list(statuses) + ["invalid"]
    out = ["", "## -icdPdus corpus oracle (icdPdusOracle.py)", "",
           "| configuration | expected | reported | " + " | ".join(cols) + " | missing | duplicated | seconds |",
           "|---|" + "---:|" * (len(cols) + 5)]
    for c in sorted(per):
        n = per[c]
        out.append(f"| {c} | {n['expected']} | {sum(n[s] for s in cols)} | " + " | ".join(str(n[s]) for s in cols) +
                   f" | {n['missing']} | {n['duplicated']} | {n['seconds']:.0f} |")
    bad_entries = [e for e in entries if e["status"] in bad_statuses]
    xfail = [e for e in entries if e["status"] == "XFAIL"]
    shards = sorted({k for k, _, _ in expected} | set(files_of), key=int)
    file_problems = [f"shard {k}: {len(files_of.get(k, []))} result files ({', '.join(files_of.get(k, [])) or 'none'}), "
                     f"expected exactly one" for k in shards if len(files_of.get(k, [])) != 1]
    bad = bool(bad_entries or missing or extra or dups or problems or file_problems)
    out += ["", f"Rows reported: {len(entries)}, planned {len(expected)}; missing {len(missing)}, unexpected "
                f"{len(extra)}, duplicated {len(dups)}, inconsistent with the plan {len(problems)} (every shard must "
                f"report exactly its planned rows of the build job's expected.tsv)."]
    if xfail:
        out += ["", f"Expected failures ({len(xfail)}):", ""]
        out += [f"- {e['config']} {e['case']} (PDU {e['pdu']}): {e['note']}" for e in xfail]
    if bad_entries:
        out += ["", f"Failures ({len(bad_entries)}):", ""]
        for e in bad_entries[:100]:
            out.append(f"- **{e['status']}** {e['config']} {e['case']} (PDU {e['pdu']}): `{e['message'][:300]}` "
                       f"— {e['note']}")
    out += [f"- {x}" for x in file_problems]
    for what, e in problems[:50]:
        out.append(f"- {what}: shard {e['shard']} {e['config']} {e['case']}")
    for what, keys in (("MISSING (its shard did not report it)", missing),
                       ("UNEXPECTED (not planned for that shard)", extra), ("DUPLICATED", dups)):
        out += [f"- {what}: shard {k} {c} {cs}" for k, c, cs in keys[:50]]
    return out, bad


def self_test():
    """Fixtures of the summary checks (cycle i379d, Codex review d): a clean report passes; an invalid status, an
    unplanned SKIP, rows pooled into one shard file, a missing shard file, a missing steps file each fail."""
    import shutil
    import tempfile
    d = tempfile.mkdtemp(prefix="ciplan-selftest.")
    fails = []
    try:
        plan_rows = [("1", "c-atc", "A/001", "P", "run"), ("1", "ada-atc", "A/001", "P", "run"),
                     ("1", "c-atc", "A/003", "Q", "skip:marker C_ONLY"),
                     ("2", "c-atc", "A/002", "R", "run"), ("2", "ada-atc", "A/002", "R", "run"),
                     ("2", "ada-atc", "A/004", "S", "xfail:S_IsConstraintValid")]
        exp = os.path.join(d, "expected.tsv")
        with open(exp, "w", encoding="utf-8") as f:
            f.writelines("icdpdus\t" + "\t".join(r) + "\n" for r in plan_rows)
        jobs = ["job1", "job2"]

        def row(r, status=None):
            st = status or ("SKIP" if r[4].startswith("skip:") else "XFAIL" if r[4].startswith("xfail:") else "OK")
            return "\t".join([r[1], r[2], r[3], st, "1.0", "", ""]) + "\n"

        def case(name, files, steps=("job1", "job2"), want=0):
            res = os.path.join(d, name)
            for rel, rows in files.items():
                os.makedirs(os.path.dirname(os.path.join(res, rel)), exist_ok=True)
                with open(os.path.join(res, rel), "w", encoding="utf-8") as f:
                    f.writelines(rows)
            for j in steps:
                os.makedirs(os.path.join(res, f"results-{j}"), exist_ok=True)
                with open(os.path.join(res, f"results-{j}", f"{j}.steps.json"), "w") as f:
                    json.dump({"job": j, "failed": []}, f)
            import io
            import contextlib
            with contextlib.redirect_stdout(io.StringIO()):
                got = summary(res, exp, None, jobs)
            if got != want:
                fails.append(f"{name}: exit {got}, want {want}")

        s1 = [row(r) for r in plan_rows if r[0] == "1"]
        s2 = [row(r) for r in plan_rows if r[0] == "2"]
        case("clean", {"results-job1/icdpdus-1.tsv": s1, "results-job2/icdpdus-2.tsv": s2})
        case("invalid status FALI", {"results-job1/icdpdus-1.tsv": [row(plan_rows[0], "FALI")] + s1[1:],
                                     "results-job2/icdpdus-2.tsv": s2}, want=1)
        case("unplanned SKIP", {"results-job1/icdpdus-1.tsv": [row(plan_rows[0], "SKIP")] + s1[1:],
                                "results-job2/icdpdus-2.tsv": s2}, want=1)
        case("planned skip that ran", {"results-job1/icdpdus-1.tsv": s1[:2] + [row(plan_rows[2], "OK")],
                                       "results-job2/icdpdus-2.tsv": s2}, want=1)
        case("rows pooled in one shard file", {"results-job1/icdpdus-1.tsv": s1 + s2}, want=1)
        case("missing shard file", {"results-job1/icdpdus-1.tsv": s1}, want=1)
        case("XFAIL on a plain run row", {"results-job1/icdpdus-1.tsv": [row(plan_rows[0], "XFAIL")] + s1[1:],
                                          "results-job2/icdpdus-2.tsv": s2}, want=1)
        case("shard split over two artifacts", {"results-job1/icdpdus-1.tsv": s1[:1], "results-job3/icdpdus-1.tsv": s1[1:],
                                                "results-job2/icdpdus-2.tsv": s2}, want=1)
        case("shard file reported twice", {"results-job1/icdpdus-1.tsv": s1, "results-job2/icdpdus-2.tsv": s2,
                                           "results-job3/icdpdus-1.tsv": s1}, want=1)
        case("missing steps file", {"results-job1/icdpdus-1.tsv": s1, "results-job2/icdpdus-2.tsv": s2},
             steps=("job1",), want=1)
        case("FAIL row", {"results-job1/icdpdus-1.tsv": [row(plan_rows[0], "FAIL")] + s1[1:],
                          "results-job2/icdpdus-2.tsv": s2}, want=1)
        case("XPASS row", {"results-job1/icdpdus-1.tsv": [row(plan_rows[0], "XPASS")] + s1[1:],
                           "results-job2/icdpdus-2.tsv": s2}, want=1)
        case("TIMEOUT row", {"results-job1/icdpdus-1.tsv": [row(plan_rows[0], "TIMEOUT")] + s1[1:],
                             "results-job2/icdpdus-2.tsv": s2}, want=1)
        fails += retry_self_test(d)
    finally:
        shutil.rmtree(d, ignore_errors=True)
    for f in fails:
        print("SELF-TEST FAIL " + f)
    print(f"ciPlan self-test: {'FAILED' if fails else 'OK'} ({len(fails)} failures)")
    return 1 if fails else 0


def write_trx(fn, results):
    """A minimal .trx: results = [(class, method, outcome, message)] (fixtures of retry_self_test)."""
    from xml.sax.saxutils import escape, quoteattr
    defs, res = [], []
    for k, (cls, m, outcome, msg) in enumerate(results):
        tid = f"00000000-0000-0000-0000-{abs(hash((cls, m))) % 10**12:012d}"
        defs.append(f'<UnitTest id="{tid}" name="{m}"><TestMethod className="PUS_C_Interop_Test.{cls}" name="{m}"/></UnitTest>')
        out = f"<Output><ErrorInfo><Message>{escape(msg)}</Message></ErrorInfo></Output>" if msg else ""
        res.append(f'<UnitTestResult executionId="e{k}" testId="{tid}" testName="{m}" outcome="{outcome}" '
                   f'duration="00:00:01.5">{out}</UnitTestResult>')
    with open(fn, "w", encoding="utf-8") as f:
        f.write(f'<?xml version="1.0" encoding="utf-8"?><TestRun id="r" xmlns="{TRX_NS}"><Results>{"".join(res)}'
                f'</Results><TestDefinitions>{"".join(defs)}</TestDefinitions></TestRun>')


def retry_self_test(d):
    """Fixtures of the PUSCInteropTest retry (cycle scf): the flake signature, the retry decision, the .trx merge
    (every test once, the retry's outcome), the summary section."""
    import contextlib
    import io
    fails = []
    miss = "Assert.IsTrue failed. Scala vs C (ACN): 3 mismatch, 0 ok. [test_case_ACN_000001.dat: missing for Scala, " \
           "test_case_ACN_000002.dat: missing for Scala, test_case_ACN_000003.dat: missing for Scala]"
    launcher = "Assert.IsTrue failed. Scala compile failed (sbt exit code 1): [error] [launcher] could not retrieve sbt 1.9.0"
    for msg, want in [(miss, "every Scala .dat missing"), (launcher, "sbt launcher failed"),
                      (miss.replace("000002.dat: missing for Scala", "000002.dat: bytes differ"), None),
                      (miss.replace("0 ok", "2 ok"), None),
                      (miss.replace("Scala", "Python"), None),
                      ("Assert.IsTrue failed. Scala compile failed (sbt exit code 1): [error] 8 errors found", None),
                      ("Assert.IsTrue failed. Scala ACN S2 failed", None), ("", None)]:
        if scala_flake_reason(msg) != want:
            fails.append(f"retry signature: {msg[:60]!r} -> {scala_flake_reason(msg)!r}, want {want!r}")
    t = os.path.join(d, "retry", "trx")
    os.makedirs(t)
    first = os.path.join(t, "scala_1.trx")
    write_trx(first, [("EncDecScala", "S2_ACN", "Passed", ""), ("InteropAcn", "S2", "Failed", miss),
                      ("InteropUper", "S2", "Failed", miss.replace("ACN", "UPER")), ("InteropXer", "S2", "NotExecuted", "")])
    plan, rejected = retry_plan(first)
    if len(plan) != 2 or rejected:
        fails.append(f"retry plan: {len(plan)} to retry, {len(rejected)} rejected, want 2 / 0")
    mixed = os.path.join(d, "retry", "mixed.trx.x")
    write_trx(mixed, [("InteropAcn", "S2", "Failed", miss), ("InteropAcn", "S5", "Failed", miss.replace("missing for Scala", "bytes differ"))])
    plan_m, rejected_m = retry_plan(mixed)
    if plan_m or len(rejected_m) != 1:
        fails.append(f"retry plan with one real failure: {len(plan_m)} to retry, {len(rejected_m)} rejected, want 0 / 1")
    drop_results(first, {(c, m) for c, m, _, _ in plan})
    write_trx(os.path.join(t, "scala-retry_1.trx"), [("InteropAcn", "S2", "Passed", ""), ("InteropUper", "S2", "Passed", "")])
    got = collections.Counter((c, m, o) for c, m, o, _ in trx_results(t))
    want = collections.Counter([("EncDecScala", "S2_ACN", "Passed"), ("InteropAcn", "S2", "Passed"),
                                ("InteropUper", "S2", "Passed"), ("InteropXer", "S2", "NotExecuted")])
    if got != want or not os.path.exists(first + ".first-attempt"):
        fails.append(f"retry merge: {sorted(got.items())}")
    res = os.path.join(d, "retry", "results")
    os.makedirs(os.path.join(res, "results-scala-1"))
    with open(os.path.join(res, "results-scala-1", "scala-1.steps.json"), "w") as f:
        json.dump({"job": "scala-1", "failed": [], "retries": [
            {"step": 2, "tests": ["InteropAcn.S2", "InteropUper.S2"], "reasons": ["every Scala .dat missing"],
             "first_message": miss, "rc": 0, "outcomes": {"Passed": 2}}]}, f)
    exp = os.path.join(d, "retry", "expected.tsv")
    open(exp, "w").close()
    buf = io.StringIO()
    with contextlib.redirect_stdout(buf):
        rc = summary(res, exp, None, ["scala-1"])
    if rc != 0 or "## Retried PUSCInteropTest tests (2" not in buf.getvalue():
        fails.append(f"retry summary: exit {rc}, section {'present' if 'Retried' in buf.getvalue() else 'missing'}")
    return fails


def trx_results(trx_dir):
    """(class, method, outcome, seconds) of every test result in the .trx files under trx_dir (a retried step's
    first .trx is kept as *.trx.first-attempt: not read)."""
    for fn in glob.glob(os.path.join(trx_dir, "**", "*.trx"), recursive=True):
        yield from trx_results_file(fn)


def trx_results_file(fn):
    ns = {"t": TRX_NS}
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
    g.add_argument("--self-test", action="store_true", help="fixtures of the summary checks")
    ap.add_argument("--trx", metavar="DIR")
    a = ap.parse_args()
    jobs = build_jobs()
    if a.matrix:
        print(json.dumps(list(jobs)))
        return 0
    if a.self_test:
        return self_test()
    if a.update_timings:
        return update_timings(a.update_timings)
    if a.expected:
        return write_expected(a.expected, jobs)
    if a.run:
        if a.run not in jobs:
            sys.exit(f"unknown job {a.run}; jobs: {', '.join(jobs)}")
        return run_job(a.run, jobs)
    return summary(a.summary[0], a.summary[1], a.trx, list(jobs))


if __name__ == "__main__":
    sys.exit(main())
