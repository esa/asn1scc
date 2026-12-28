#!/usr/bin/env python3

import os
import re
import sys
import shutil
import getopt
import subprocess
import threading
from concurrent.futures import ThreadPoolExecutor, as_completed
from dataclasses import dataclass
from typing import List, Optional


def spark_problems(target_dir: str, log_lines: List[str]) -> List[str]:
    """The SPARK check of a RUN_SPARK test case (coverage step 10c, q/issues.md Issue 45): gnatprove must prove
    every check (Unproved column of the Total row in gnatprove.out is ".") and print no message (high / medium /
    low / warning; warnings are errors, as in the -gnatwe compilation). Returns the problems."""
    import re
    message = re.compile(r"(^|: )\s*(high|medium|low|warning): ")
    problems = [l for l in log_lines if message.search(l) or "might fail, cannot prove" in l]
    summary = os.path.join(target_dir, "obj_x86", "gnatprove", "gnatprove.out")
    if not os.path.exists(summary):
        return problems + ["no " + summary]
    with open(summary) as f:
        total = next((l for l in f if l.startswith("Total")), None)
    if total is None:
        return problems + ["no Total row in " + summary]
    unproved = re.split(r"\s{2,}", total.strip())[-1]
    if unproved != ".":
        problems.append(f"unproved checks: {unproved} ({summary})")
    return problems


# Thread-safe printing
_print_lock = threading.Lock()

def safe_print(*args, **kwargs):
    with _print_lock:
        print(*args, **kwargs)


@dataclass
class TestConfig:
    """Encapsulates all configuration that was previously global mutable state."""
    language: str
    rootDir: str
    slim: str = ""
    acnV2: str = ""
    icdPdus: str = ""
    xerMode: bool = False
    path_to_asn1scc: str = ""
    jobs: int = 1
    workDir: Optional[str] = None  # user-specified override for base working dir
    adaAssertions: bool = False    # --ada-assertions: Ada tests built with -gnata, no line gate, no SPARK


@dataclass
class WorkItem:
    """A single test case to be executed by a worker thread."""
    asn1_label: str       # e.g. "01-INTEGER/009.asn1"
    acn_label: str        # the ACN test name (inline content or filename)
    behavior: int         # 0=must pass, 1=must fail at compile, 2=must fail at runtime
    expErrMsg: str
    targetDir: str        # per-file working directory
    asn1file_path: str    # absolute path to the original .asn1 file
    acn_content: str      # ACN content to write to sample1.acn (empty if acn_file is set)
    acn_file: str = ""    # absolute path to an external .acn file to copy (alternative to acn_content)


class TestRunResults:
    """Thread-safe accumulator for test results."""
    def __init__(self):
        self._lock = threading.Lock()
        self.errors: List[str] = []
        self.known_failures: List[str] = []
        self.nTests = 0

    def add_error(self, msg: str):
        with self._lock:
            self.errors.append(msg)

    def add_pass(self):
        with self._lock:
            self.nTests += 1

    def remove_error(self, msg: str) -> bool:
        """Drop one recorded error with this text (a known failure); False if there is none."""
        with self._lock:
            if msg in self.errors:
                self.errors.remove(msg)
                return True
            return False

    def add_known_failure(self, msg: str):
        with self._lock:
            self.known_failures.append(msg)

    def get_known_failures(self) -> List[str]:
        with self._lock:
            return list(self.known_failures)

    def get_errors(self) -> List[str]:
        with self._lock:
            return list(self.errors)

    def get_nTests(self) -> int:
        with self._lock:
            return self.nTests


# Global results — only written through thread-safe methods
results = TestRunResults()


def resolvedir(path):
    if sys.platform == 'cygwin':
        return "c:\\" + "\\".join(path.split("/")[3:])
    else:
        return path

def resolvesep():
    if sys.platform == 'cygwin':
        return "\\"
    else:
        return os.sep

def PrintFailed(mssg):
    safe_print("\033[31m%-65s\033[0m" % (mssg))

def PrintSucceededAsExpected(mssg):
    safe_print("\033[32m%-65s\033[0m" % (mssg))

def PrintWarning(mssg):
    safe_print("\033[93m%-65s\033[0m" % (mssg))


def mysystem(cfg: TestConfig, targetDir: str, cmd: str, bCanFail: bool, asn1_label: str = "", acn_label: str = ""):
    """Execute a shell command, logging to <targetDir>/log.txt.

    Thread-safe: each call writes to the per-test-case directory, not a shared log file.
    Does NOT use os.chdir — pass cwd=targetDir to subprocess.call instead.
    """
    log_path = os.path.join(targetDir, "log.txt")
    with open(log_path, 'a') as f:
        f.write(cmd + "\n")
    ret = subprocess.call(cmd, shell=True, cwd=targetDir)
    if ret != 0 and not bCanFail:
        PrintFailed(cmd)
        results.add_error(f'Failed {asn1_label} {acn_label} in {cfg.language}')
        raise Exception('TestFailed')
    return ret


def firstLineMarkers(asn1file: str) -> str:
    """First line of a test .asn1 file, where the test markers live."""
    with open(asn1file, 'r') as f:
        return f.readline()


def isTestSelected(cfg: TestConfig, asn1file: str) -> bool:
    """First-line markers restricting a test file (same rules in regression/Program.fs):
    ACNV2_ONLY runs the file only with --acn-v2, C_ONLY only for the C backend,
    C_ADA_ONLY only for C and Ada (not the experimental backends),
    ADA_BITSTRING_ALIGNMENT only for Ada (with -adaBitStringAlignment, see extraFlags)."""
    markers = firstLineMarkers(asn1file)
    if "ACNV2_ONLY" in markers and cfg.acnV2 == "":
        return False
    if "C_ONLY" in markers and cfg.language != "c":
        return False
    if "C_ADA_ONLY" in markers and cfg.language not in ("c", "Ada"):
        return False
    if "ADA_BITSTRING_ALIGNMENT" in markers and cfg.language != "Ada":
        return False
    return True


# What GNAT prints for a failed Pre / Post / Assert / Assume / Loop_Invariant (also in the harness's sweep reports):
# a KNOWN_FAILURE(...,gnata) marker accepts only a failure that shows it (same rule in regression/Program.fs).
ASSERTION_FAILURE_TEXT = "ADA.ASSERTIONS.ASSERTION_ERROR"


# --ada-assertions: the run of the test executable writes its output to this file in its directory, then prints it
# (addAdaAssertionSwitches): it exists only when the build succeeded and the executable ran, and holds nothing of the
# build (same rule in regression/Program.fs).
GNATA_RUN_LOG = "mainprogram-gnata.log"


def assertionFailed(targetDir: str) -> bool:
    """Whether the test executable ran and failed a run-time contract ("raised ADA.ASSERTIONS.ASSERTION_ERROR" in its
    own output: an exception out of a test, or a sweep report)."""
    try:
        text = open(os.path.join(targetDir, "obj_x86", "debug", GNATA_RUN_LOG), errors="replace").read()
    except OSError:
        return False   # not run: the build failed (whatever its messages say)
    return ("raised " + ASSERTION_FAILURE_TEXT) in text


def knownFailureMarker(cfg: TestConfig, asn1file: str) -> Optional[str]:
    """KNOWN_FAILURE(<lang>[,<mode>...]) on the first line (same rules in regression/Program.fs): the test cases of
    the file are known to fail in the configurations it names; every mode must match (legacy, acn-v2, slim, ig, ws4,
    ws8, gnata = --ada-assertions; this script always runs ws=8 with -ig). The cases still run: a failure is reported as a known failure, a pass
    fails the case, so that the marker is removed once the defect is fixed. Returns the matching marker text."""
    import re
    for m in re.finditer(r"KNOWN_FAILURE\(([^)]*)\)", firstLineMarkers(asn1file)):
        tokens = [t.strip() for t in m.group(1).split(",") if t.strip() != ""]
        if not tokens or tokens[0] != cfg.language:
            continue
        modes = {"legacy": cfg.acnV2 == "", "acn-v2": cfg.acnV2 != "", "slim": cfg.slim != "",
                 "ig": True, "ws4": False, "ws8": True, "gnata": cfg.adaAssertions}
        unknown = [t for t in tokens[1:] if t not in modes]
        if unknown:
            raise ValueError(f"{asn1file}: unknown mode {unknown} in KNOWN_FAILURE "
                             "(legacy, acn-v2, slim, ig, ws4, ws8, gnata)")
        if all(modes[t] for t in tokens[1:]):
            return m.group(0)
    return None


# ATC_SKIPS(<n>) or ATC_SKIPS(<lang>=<n>[,<lang>=<n>...]) on the first line (same rules in regression/Program.fs and
# the PUS-C script step09/try_pusc_group.py): the number of guarded checks of the automatic tests that the run skips
# (coverage cycle 15h: the executable prints "Guarded checks skipped (counted as passed): <n>" as its last line when
# it has guarded checks), 0 when the marker or the language is absent. A run that prints another number fails: a skip
# is counted as passed, so a change in the number shows a misjudged test value or a coordinated encoder + decoder
# fault that the round trip of a 14d test cannot see (George, Q5 = A+).
SKIP_LINE = "Guarded checks skipped (counted as passed):"


def expectedSkips(language: str, asn1file: str) -> int:
    import re
    m = re.search(r"ATC_SKIPS\(([^)]*)\)", firstLineMarkers(asn1file))
    if m is None:
        return 0
    body = m.group(1).strip()
    if re.fullmatch(r"\d+", body):
        return int(body)
    for tok in [t.strip() for t in body.split(",") if t.strip() != ""]:
        lang, _, n = tok.partition("=")
        if not n.strip().isdigit():
            raise ValueError(f"{asn1file}: bad ATC_SKIPS entry '{tok}' (<n> or <lang>=<n>, ...)")
        if lang.strip() == language:
            return int(n)
    return 0


def printedSkips(text: str) -> int:
    """The skip total the test executable printed (its last such line; 0 when it has no guarded checks)."""
    import re
    found = re.findall(re.escape(SKIP_LINE) + r"\s*(\d+)", text)
    return int(found[-1]) if found else 0


def checkSkips(cfg: TestConfig, targetDir: str, asn1: str, acn: str):
    try:
        text = open(os.path.join(targetDir, "covlog.txt"), errors="replace").read()
    except OSError:
        text = ""
    expected = expectedSkips(cfg.language, os.path.join(targetDir, "sample1.asn1"))
    got = printedSkips(text)
    if got != expected:
        PrintFailed(f"skipped guarded checks: {got}, the file states ATC_SKIPS {expected}")
        results.add_error(f'Failed {asn1} {acn} in {cfg.language}')
        raise Exception('TestFailed')


def extraFlags(cfg: TestConfig, asn1file: str) -> str:
    """Compiler options requested by first-line markers (same rules in regression/Program.fs):
    ADA_BITSTRING_ALIGNMENT adds -adaBitStringAlignment to the Ada runs."""
    if "ADA_BITSTRING_ALIGNMENT" in firstLineMarkers(asn1file) and cfg.language == "Ada":
        return "-adaBitStringAlignment "
    return ""


def helpersDir(asn1file: str) -> str:
    """<name>.helpers/ next to <name>.asn1: files copied into the work directory
    of each test case of that file (e.g. user-provided mapping functions)."""
    return os.path.splitext(asn1file)[0] + ".helpers"


def isWarningOnly(err_msg: str) -> bool:
    """Compiler stderr that contains nothing but warnings (regression/Program.fs
    does not look at stderr of passing test cases either)."""
    lines = [l for l in err_msg.splitlines() if l.strip() != ""]
    return all(": warning: " in l for l in lines)


def addAdaAssertionSwitches(cfg: TestConfig, targetDir: str, asn1: str, acn: str):
    """--ada-assertions (Issue 115, same as regression/Program.fs): -gnata after the compiler switches of the gprbuild
    calls of the generated Makefile, which include -gnatwe -gnatwa: with assertions enabled GNAT also warns about the
    assertion code itself, and such a warning fails the case (Issue 479)."""
    path = os.path.join(targetDir, "Makefile")
    try:
        out = []
        for line in open(path).read().split("\n"):
            # the run of the tests: its own output file, so that a known failure can be told from a build failure
            m = re.match(r"^\t(cd \S+ ; \./mainprogram)\s*$", line)
            if m:
                line = f"\t{m.group(1)} > {GNATA_RUN_LOG} 2>&1 ; rc=$$? ; cat {GNATA_RUN_LOG} ; exit $$rc"
            elif line.startswith("\tgprbuild") and " -cargs " in line:
                i = line.find(" -largs")
                line = line + " -gnata" if i < 0 else line[:i] + " -gnata" + line[i:]
            out.append(line)
        open(path, "w").write("\n".join(out))
    except OSError as e:
        PrintFailed(f"--ada-assertions: cannot add the switches to {path}: {e}")
        results.add_error(f'Failed {asn1} {acn} in {cfg.language}')
        raise Exception('TestFailed')


def CreateACNFile(targetDir: str, content: str):
    str_start = "TEST-CASE DEFINITIONS ::= BEGIN\n"
    str_end = "END\n"
    with open(os.path.join(targetDir, "sample1.acn"), 'w') as f:
        f.write("-- Auto generated file\n\n")
        f.write(str_start)
        f.write("\t" + content + "\n")
        f.write(str_end)


# behavior 0 :test case must pass
# behavior 1 :test case must fail in the asn1f.exe, with specific error message
# behavior 2 :test case must fail during execution of the generated executable
def RunTestCase(cfg: TestConfig, item: WorkItem):
    """Execute a single test case. Thread-safe: all state comes from cfg and item."""
    asn1 = item.asn1_label
    acn = item.acn_label
    behavior = item.behavior
    expErrMsg = item.expErrMsg
    targetDir = item.targetDir
    language = cfg.language

    safe_print(asn1, acn)

    asn1File = os.path.join(targetDir, "sample1.asn1")
    bRunCodeCoverage = "NOCOVERAGE" not in open(resolvedir(asn1File)).readline()
    acnFile = os.path.join(targetDir, "sample1.acn")
    astXml  = os.path.join(targetDir, "ast.xml")

    path_to_asn1scc = cfg.path_to_asn1scc
    if cfg.xerMode:
        encodingFlags = " -XER "
        inputFiles = "'" + resolvedir(asn1File) + "'"
    else:
        encodingFlags = " -uPER -ACN "
        inputFiles = "'" + resolvedir(asn1File) + "' '" + resolvedir(acnFile) + "'"

    tmp_err_file = os.path.join(targetDir, "tmp.err")

    res = mysystem(
        cfg, targetDir,
        path_to_asn1scc +
        " -" + language + " -x ast.xml" + encodingFlags + "-ig -typePrefix ASN1SCC_ " + cfg.acnV2 + cfg.slim + cfg.icdPdus + extraFlags(cfg, resolvedir(asn1File)) +
        "-renamePolicy 3 -fp AUTO " + "-equal -atc -o '" + resolvedir(targetDir) +
        "' " + inputFiles +
        " 2>'" + tmp_err_file + "'", True, asn1, acn)

    with open(tmp_err_file, 'r') as ferr:
        err_msg = ferr.read()

    if behavior == 0 or behavior == 2:
        if res != 0 or not isWarningOnly(err_msg):
            PrintFailed("Asn.1 compiler failed")
            safe_print("Asn.1 compiler error is: " + err_msg)
            results.add_error(f'Failed {asn1} {acn} in {language}')
            raise Exception('TestFailed')
    else:
        err_msg = err_msg.replace("\r\n", "").replace("\n", "").replace(resolvedir(targetDir) + resolvesep(), "")
        if res == 0 or err_msg != expErrMsg:
            PrintFailed(
                "Asn.1 compiler didn't fail or failed with "
                "different error message")
            safe_print("Expected/current messages: ")
            safe_print("'" + expErrMsg + "'")
            safe_print("'" + err_msg + "'")
            results.add_error(f'Failed {asn1} {acn} in {language}')
            raise Exception('TestFailed')
        else:
            results.add_pass()
            return

    no_automatic_test_cases = "NO_AUTOMATIC_TEST_CASES" in open(asn1File, 'r').readlines()[0]
    if no_automatic_test_cases:
        if language == "c":
            res = mysystem(cfg, targetDir, "CC=gcc make", False, asn1, acn)
            return
        elif language == 'Ada':
            if cfg.adaAssertions:
                addAdaAssertionSwitches(cfg, targetDir, asn1, acn)
            res = mysystem(cfg, targetDir, "CC=gcc make", False, asn1, acn)
            return
        elif language == 'Rust':
            res = mysystem(cfg, targetDir, "cargo build", False, asn1, acn)
            return
        elif language == 'python':
            return  # No compilation step for Python; asn1scc success is sufficient
        else:
            # Scala
            res = mysystem(cfg, targetDir, "sbt compile", False, asn1, acn)
            return

    if language == "c":
        try:
            # the output also goes to covlog.txt: the skip total (ATC_SKIPS)
            res = mysystem(cfg, targetDir, "CC=gcc make coverage >covlog.txt 2>&1; rc=$?; cat covlog.txt; exit $rc", False, asn1, acn)
            checkSkips(cfg, targetDir, asn1, acn)
            with open(os.path.join(targetDir, "sample1.c.gcov"), 'r') as f:
                lines = f.readlines()
            lines = filter(lambda x : "####" in x, lines)
            lines = filter(lambda x : "COVERAGE_IGNORE" not in x, lines)
            lines = filter(lambda l : ":".join(l.split(":")[2:]).strip() != '}', lines)
            lines = filter(lambda l : ":".join(l.split(":")[2:]).strip() != "default:", lines)
            lines = filter(lambda l : ":".join(l.split(":")[2:]).strip() != "break;", lines)
            lines = list(lines)
            if bRunCodeCoverage and len(lines) > 0:
                PrintWarning("coverage failed. (less than 100%)")
                results.add_error(f'Failed {asn1} {acn} in {language}')
                raise Exception('TestFailed')
        except FileNotFoundError as err:
            pass
    elif language == 'Rust':
        # Copy the Rust runtime (Cargo.toml + src/*.rs) into the test directory
        rustRuntimeSrc = os.path.join(cfg.rootDir, "..", "asn1rust")
        rustRuntimeDst = os.path.join(targetDir, "asn1rust")
        shutil.rmtree(rustRuntimeDst, ignore_errors=True)
        shutil.copytree(rustRuntimeSrc, rustRuntimeDst,
                        ignore=shutil.ignore_patterns('target', 'Cargo.lock'))
        # Create a Cargo.toml for the generated code that depends on the runtime
        cargoTomlContent = (
            "[package]\n"
            "name = \"asn1scc_test\"\n"
            "version = \"0.1.0\"\n"
            "edition = \"2021\"\n"
            "\n"
            "[dependencies]\n"
            "asn1rust = { path = \"asn1rust\" }\n"
            "\n"
            "[[bin]]\n"
            "name = \"mainprogram\"\n"
            "path = \"mainprogram.rs\"\n"
        )
        with open(os.path.join(targetDir, "Cargo.toml"), 'w') as f:
            f.write(cargoTomlContent)
        # Build the project
        res = mysystem(cfg, targetDir, "cargo build >covlog.txt 2>&1", True, asn1, acn)
        if res != 0 and behavior != 2:
            PrintFailed("compilation failure")
            PrintFailed("covlog.txt is ...")
            mysystem(cfg, targetDir, "cat covlog.txt", False, asn1, acn)
            results.add_error(f'Failed {asn1} {acn} in {language}')
            raise Exception('TestFailed')
        elif behavior == 2 and res != 0:
            PrintSucceededAsExpected(
                "Test cases failed at build-time as expected")
        else:
            # Run the generated test executable
            res = mysystem(cfg, targetDir, "cargo run >covlog.txt 2>&1", True, asn1, acn)
            if res != 0 and behavior != 2:
                PrintFailed("run time failure")
                PrintFailed("covlog.txt is ...")
                mysystem(cfg, targetDir, "cat covlog.txt", False, asn1, acn)
                results.add_error(f'Failed {asn1} {acn} in {language}')
                raise Exception('TestFailed')
            elif behavior == 2 and res != 0:
                PrintSucceededAsExpected(
                    "Test cases failed at run-time as expected")
            elif behavior == 2 and res == 0:
                PrintFailed(
                    "ERROR: Executable didn't fail as it was expected to do...")
                results.add_error(f'Failed {asn1} {acn} in {language}')
                raise Exception('TestFailed')
    elif language == 'Ada':
        if cfg.adaAssertions:
            addAdaAssertionSwitches(cfg, targetDir, asn1, acn)
        # NOCOVERAGE exempts the line gate; the coverage target also runs the tests.
        # GNAT_STYLE: the tests keep the style checks of GNAT (79 columns, casing, ...), which the Makefile switches off.
        res = mysystem(cfg, targetDir, "make coverage GNAT_STYLE=-gnatg >covlog.txt 2>&1", True, asn1, acn)
        if res != 0 and behavior != 2:
            PrintFailed("run time failure")
            PrintFailed("covlog.txt is ...")
            mysystem(cfg, targetDir, "cat covlog.txt", False, asn1, acn)
            results.add_error(f'Failed {asn1} {acn} in {language}')
            raise Exception('TestFailed')
        elif behavior == 2 and res == 2:
            PrintSucceededAsExpected(
                "Test cases failed at run-time as expected")
        elif behavior == 2 and res == 0:
            PrintFailed(
                "ERROR: Executable didn't fail as it was expected to do...")
            results.add_error(f'Failed {asn1} {acn} in {language}')
            raise Exception('TestFailed')
        elif behavior == 0 and res == 0:
            checkSkips(cfg, targetDir, asn1, acn)
            # the RUN_SPARK proof runs without -slim only, as in the regression tool
            runSpark = "RUN_SPARK" in open(os.path.join(targetDir, "sample1.asn1"), 'r').readlines()[0] and cfg.slim == "" \
                and not cfg.adaAssertions
            # --ada-assertions: no line gate (the raise branch of every Pre / Post line never runs)
            if bRunCodeCoverage and not cfg.adaAssertions:
                gcov_path = os.path.join(targetDir, "obj_x86", "debug", "test_case.adb.gcov")
                try:
                    with open(gcov_path, 'r') as f:
                        lines = f.readlines()
                    lines = filter(lambda x : "####" in x, lines)
                    lines = filter(lambda x : "COVERAGE_IGNORE" not in x, lines)
                    lines = filter(lambda l : ":".join(l.split(":")[2:]).strip() != 'end;', lines)
                    lines = filter(lambda l : ":".join(l.split(":")[2:]).strip() != 'declare', lines)
                    lines = filter(lambda l : ":".join(l.split(":")[2:]).strip() != "default:", lines)
                    lines = filter(lambda l : ":".join(l.split(":")[2:]).strip() != "break;", lines)
                    lines = list(lines)
                    if bRunCodeCoverage and len(lines) > 0:
                        PrintWarning("coverage failed. (less than 100%)")
                        results.add_error(f'Failed {asn1} {acn} in {language}')
                        raise Exception('TestFailed')
                except FileNotFoundError as err:
                    safe_print("No file found at : " + gcov_path)
            if runSpark and shutil.which("gnatprove") is None:
                # Docker / CI have gnatprove; a host without it (WSL) cannot run the SPARK check
                safe_print("gnatprove not found: SPARK check skipped")
            elif runSpark:
                res = mysystem(cfg, targetDir, "gnatprove -Pasn1_x86.gpr -j0 -u test_case.adb --level=4 >sparklog.txt 2>&1", True, asn1, acn)
                try:
                    with open(os.path.join(targetDir, "sparklog.txt"), 'r') as f:
                        lines = f.readlines()
                    lines = spark_problems(targetDir, lines)
                    if len(lines) > 0:
                        for l in lines[:10]:
                            safe_print(l.rstrip())
                        PrintWarning("Spark failed.")
                        mysystem(cfg, targetDir, "cat sparklog.txt", False, asn1, acn)
                        results.add_error(f'Failed {asn1} {acn} in {language}')
                        raise Exception('TestFailed')
                    else:
                        PrintSucceededAsExpected("Spark OK !!!")
                except FileNotFoundError as err:
                    pass
        else:
            safe_print(res, behavior)
            PrintWarning(
                "BUG in python script, Unexpected combination "
                "of res, behavior")
    elif language == 'python':
        pytest_bin = "uvx --python 3.11 pytest" if shutil.which("uvx") else "python3 -m pytest"
        pyCmd = pytest_bin
        ret = mysystem(cfg, targetDir, pyCmd, True, asn1, acn)
        if ret != 0 and ret != 5:  # exit code 5 = no tests collected, treat as success
            PrintFailed(pyCmd)
            results.add_error(f'Failed {asn1} {acn} in {language}')
            raise Exception('TestFailed')
    else:
        # Scala
        pass
    results.add_pass()


def collect_work_items_ACN(cfg: TestConfig, asn1file: str) -> List[WorkItem]:
    """Parse an ASN.1 file for TC* directives and produce WorkItems.

    Each WorkItem gets its own targetDir so it can run independently in parallel.
    In parallel mode (-j > 1), each ACN variant gets a unique subdirectory
    (e.g. tmp_Rust/01-INTEGER/009/tc0, tmp_Rust/01-INTEGER/009/tc1, ...).
    In sequential mode (-j 1), all variants share one directory (backward compatible).
    """
    items: List[WorkItem] = []

    fnameASN = asn1file.strip()
    if not os.path.exists(fnameASN):
        safe_print("File '" + fnameASN + "' does not exist! ")
        results.add_error(f'Failed {asn1file} in {cfg.language}')
        return items

    if not isTestSelected(cfg, fnameASN):
        return items

    asn1_label = os.sep.join(asn1file.split(os.sep)[-2:])

    # Per-file base working directory: tmp_<lang>/<curDir>/<baseFileName>
    baseFileName = os.path.splitext(os.path.basename(asn1file))[0]
    curDir = os.path.basename(os.path.dirname(asn1file))
    if cfg.workDir:
        fileTargetDir = os.path.join(os.path.abspath(cfg.workDir), curDir, baseFileName)
    else:
        fileTargetDir = os.path.join(cfg.rootDir, f"tmp_{cfg.language}", curDir, baseFileName)

    with open(fnameASN, 'r') as f:
        lines = f.readlines()

    tc_index = 0
    for line in lines:
        # In parallel mode, give each ACN variant its own subdirectory
        if cfg.jobs > 1:
            itemTargetDir = os.path.join(fileTargetDir, f"tc{tc_index}")
            tc_index += 1
        else:
            itemTargetDir = fileTargetDir

        if line.find("--TCLS") == 0:
            tmp_line = line.split("--TCLS")[1].strip()
            items.append(WorkItem(
                asn1_label=asn1_label, acn_label=tmp_line, behavior=0, expErrMsg="",
                targetDir=itemTargetDir, asn1file_path=fnameASN,
                acn_content=tmp_line, acn_file=""))
        elif line.find("--TCLFC") == 0:
            tmp_line = line.split("--TCLFC")[1].strip()
            tmp_err = tmp_line.split("$$$")[1].strip()
            tmp_line = tmp_line.split("$$$")[0].strip()
            items.append(WorkItem(
                asn1_label=asn1_label, acn_label=tmp_line, behavior=1, expErrMsg=tmp_err,
                targetDir=itemTargetDir, asn1file_path=fnameASN,
                acn_content=tmp_line, acn_file=""))
        elif line.find("--TCLFE") == 0:
            tmp_line = line.split("--TCLFE")[1].strip()
            tmp_err = tmp_line.split("$$$")[1].strip()
            tmp_line = tmp_line.split("$$$")[0].strip()
            items.append(WorkItem(
                asn1_label=asn1_label, acn_label=tmp_line, behavior=2, expErrMsg=tmp_err,
                targetDir=itemTargetDir, asn1file_path=fnameASN,
                acn_content=tmp_line, acn_file=""))
        elif line.find("--TCFS") == 0:
            testCaseDir = os.path.dirname(os.path.abspath(fnameASN))
            tmp_line = line.split("--TCFS")[1].strip()
            items.append(WorkItem(
                asn1_label=asn1_label, acn_label=tmp_line, behavior=0, expErrMsg="",
                targetDir=itemTargetDir, asn1file_path=fnameASN,
                acn_content="", acn_file=os.path.join(testCaseDir, tmp_line)))
        elif line.find("--TCFFC") == 0:
            testCaseDir = os.path.dirname(os.path.abspath(fnameASN))
            tmp_line = line.split("--TCFFC")[1].strip()
            tmp_err = tmp_line.split("$$$")[1].strip()
            tmp_line = tmp_line.split("$$$")[0].strip()
            items.append(WorkItem(
                asn1_label=asn1_label, acn_label=tmp_line, behavior=1, expErrMsg=tmp_err,
                targetDir=itemTargetDir, asn1file_path=fnameASN,
                acn_content="", acn_file=os.path.join(testCaseDir, tmp_line)))
        elif line.find("--TCFFE") == 0:
            testCaseDir = os.path.dirname(os.path.abspath(fnameASN))
            tmp_line = line.split("--TCFFE")[1].strip()
            tmp_err = tmp_line.split("$$$")[1].strip()
            tmp_line = tmp_line.split("$$$")[0].strip()
            items.append(WorkItem(
                asn1_label=asn1_label, acn_label=tmp_line, behavior=2, expErrMsg=tmp_err,
                targetDir=itemTargetDir, asn1file_path=fnameASN,
                acn_content="", acn_file=os.path.join(testCaseDir, tmp_line)))
        elif line.find("--TCBREAK") == 0:
            break
        else:
            continue

    return items


def collect_work_items_XER(cfg: TestConfig, asn1file: str) -> List[WorkItem]:
    """Collect a single XER work item for an ASN.1 file."""
    items: List[WorkItem] = []

    fnameASN = asn1file.strip()
    if not os.path.exists(fnameASN):
        safe_print("File '" + fnameASN + "' does not exist! ")
        results.add_error(f'Failed {asn1file} in {cfg.language}')
        return items

    asn1_label = os.sep.join(asn1file.split(os.sep)[-2:])

    baseFileName = os.path.splitext(os.path.basename(asn1file))[0]
    curDir = os.path.basename(os.path.dirname(asn1file))
    if cfg.workDir:
        fileTargetDir = os.path.join(os.path.abspath(cfg.workDir), curDir, baseFileName)
    else:
        fileTargetDir = os.path.join(cfg.rootDir, f"tmp_{cfg.language}", curDir, baseFileName)

    items.append(WorkItem(
        asn1_label=asn1_label, acn_label="(no acn)", behavior=0, expErrMsg="",
        targetDir=fileTargetDir, asn1file_path=fnameASN,
        acn_content="", acn_file=""))

    return items


def prepare_and_run_item(cfg: TestConfig, item: WorkItem):
    """Prepare the working directory for a single item, then run it.

    This function is the unit of work for the thread pool. It:
    1. Recreates the targetDir
    2. Copies sample1.asn1 into it
    3. Writes or copies the ACN file
    4. Calls RunTestCase
    """
    targetDir = item.targetDir

    # Recreate the working directory
    shutil.rmtree(targetDir, ignore_errors=True)
    os.makedirs(targetDir, exist_ok=True)
    shutil.copyfile(item.asn1file_path, os.path.join(targetDir, "sample1.asn1"))
    helpers = helpersDir(item.asn1file_path)
    if os.path.isdir(helpers):
        shutil.copytree(helpers, targetDir, dirs_exist_ok=True)

    # Write or copy the ACN file
    if not cfg.xerMode:
        if item.acn_file:
            shutil.copyfile(item.acn_file, os.path.join(targetDir, "sample1.acn"))
        else:
            CreateACNFile(targetDir, item.acn_content)

    failed = False
    label = f'Failed {item.asn1_label} {item.acn_label} in {cfg.language}'
    try:
        RunTestCase(cfg, item)
    except Exception as e:
        failed = True
        if str(e) != 'TestFailed':
            # not recorded yet (an error of the runner itself): a failure, never a known one
            PrintFailed(f"unexpected error: {e!r}")
            results.add_error(f'{label}: unexpected error {e!r}')
    marker = knownFailureMarker(cfg, item.asn1file_path)
    if marker is not None:
        if failed and "gnata" in marker and not assertionFailed(targetDir):
            # a gnata marker stands for a run-time contract failure: generation / build failures stay failures
            PrintFailed(f"{marker} expects a run-time assertion failure ({ASSERTION_FAILURE_TEXT} while the tests "
                        "run), but the case failed otherwise")
        elif failed and results.remove_error(label):
            PrintWarning(f"known failure: {marker}")
            results.add_known_failure(f'{label}: {marker}')
        elif not failed:
            results.add_error(f'{label}: {marker}, but the test case passed: remove the marker')


def submain(cfg: TestConfig, testCaseSet: str, cntTest: bool):
    """Collect all work items and execute them (sequentially or in parallel)."""
    testCaseStart = testCaseSet
    if testCaseSet == "" or cntTest:
        if cfg.xerMode:
            tcSet = os.path.join(cfg.rootDir, "test-cases", "xer")
        else:
            tcSet = os.path.join(cfg.rootDir, "test-cases", "acn")
    else:
        tcSet = testCaseSet

    encoding = "XER" if cfg.xerMode else "ACN"

    all_items: List[WorkItem] = []

    if os.path.isfile(tcSet):
        if encoding == "XER":
            all_items = collect_work_items_XER(cfg, os.path.abspath(tcSet))
        else:
            all_items = collect_work_items_ACN(cfg, os.path.abspath(tcSet))
    else:
        for curDir in sorted(os.listdir(tcSet)):
            if not os.path.isdir(os.path.join(tcSet, curDir)):
                continue
            asn1files = [
                x
                for x in sorted(os.listdir(os.path.join(tcSet, curDir)))
                if x.endswith(".asn1")]
            for asn1file in asn1files:
                relAsn1Path = "test-cases" + os.sep + encoding.lower() + os.sep + curDir + os.sep + asn1file
                if cntTest and testCaseStart != "" and relAsn1Path < testCaseStart:
                    safe_print("skiping test case :" + relAsn1Path)
                else:
                    absPath = os.path.abspath(os.path.join(tcSet, curDir, asn1file))
                    if encoding == "XER":
                        all_items.extend(collect_work_items_XER(cfg, absPath))
                    else:
                        all_items.extend(collect_work_items_ACN(cfg, absPath))

    # Execute work items
    if cfg.jobs <= 1:
        # Sequential execution (backward-compatible)
        for item in all_items:
            prepare_and_run_item(cfg, item)
    else:
        # Parallel execution via thread pool
        safe_print(f"Running {len(all_items)} test cases with {cfg.jobs} threads...")
        with ThreadPoolExecutor(max_workers=cfg.jobs) as executor:
            futures = {executor.submit(prepare_and_run_item, cfg, item): item for item in all_items}
            for future in as_completed(futures):
                # Exceptions are caught inside prepare_and_run_item; this just waits
                future.result()


def usage():
    safe_print("Usage: ", sys.argv[0], " <options>")
    safe_print("where <options> are:")
    safe_print("Mandatory:")
    safe_print("     -l, --lang  <language_name>")
    safe_print("           where <language_name> is c, Ada, Scala, python, or Rust")
    safe_print("Optional:")
    safe_print("     -t, --testCaseSet  <asn1File> or <testcaseDir>")
    safe_print("     -s, --slim")
    safe_print("     --acn-v2          use ACN v2 deferred patching mode")
    safe_print("     --xer             run XER tests (uses -XER instead of -uPER -ACN)")
    safe_print("     -o, --output-dir <dir>")
    safe_print("           override the output/working directory (default: tmp_<lang>)")
    safe_print("     --icd-pdus <types>")
    safe_print("           comma-separated list of PDU type names (passed as -icdPdus to asn1scc)")
    safe_print("     -j N, --jobs N    number of parallel threads (default: 1 = sequential)")
    safe_print("     --ada-assertions  Ada only: build the tests with -gnata (contracts checked at run time),")
    safe_print("                       no line gate, no SPARK proof; KNOWN_FAILURE mode gnata")
    safe_print("     ASN1SCC=<path>    environment variable overriding the compiler path")
    sys.exit(1)


def main():
    global results

    rootDir = os.path.abspath(
        os.path.dirname(os.path.abspath(sys.argv[0])) + os.sep + "..")
    results = TestRunResults()

    if len(sys.argv) == 1:
        usage()

    try:
        args = sys.argv[1:]
        optlist, args = getopt.gnu_getopt(
            args, "al:t:cso:j:", ['all', 'lang=', 'testCaseSet=', 'cntTest', 'slim',
                                   'acn-v2', 'xer', 'output-dir=', 'icd-pdus=', 'jobs=', 'ada-assertions'])
    except:
        usage()
    if args != []:
        safe_print("Invalid arguments: ", args)
        usage()

    lang = ""
    testCaseSet = ""
    bAll = False
    cntTest = False
    slim = ""
    acnV2 = ""
    icdPdus = ""
    xerMode = False
    workDir = None
    jobs = 1
    adaAssertions = False
    for opt, arg in optlist:
        if opt in ("-a", "--all"):
            bAll = True
        elif opt in ("-l", "--lang"):
            lang = arg
        elif opt in ("-t", "--testCaseSet", "--testCase"):
            testCaseSet = arg
        elif opt in ("-c", "--cntTest"):
            cntTest = True
        elif opt in ("-s", "--slim"):
            slim = " -slim "
        elif opt in ("--acn-v2",):
            acnV2 = " --acn-v2 "
        elif opt in ("--xer",):
            xerMode = True
        elif opt in ("--ada-assertions",):
            adaAssertions = True
        elif opt in ("-o", "--output-dir"):
            workDir = arg
        elif opt in ("--icd-pdus",):
            icdPdus = ' -icdPdus "' + arg + '" '
        elif opt in ("-j", "--jobs"):
            try:
                jobs = int(arg)
                if jobs < 1:
                    jobs = 1
            except ValueError:
                safe_print("Invalid -j value: " + arg)
                usage()

    path_to_asn1scc = os.environ.get(
        "ASN1SCC",
        os.path.abspath(rootDir + "/../asn1scc/bin/Debug/net10.0/asn1scc"))

    if adaAssertions and (bAll or lang != "Ada"):
        safe_print("--ada-assertions needs -l Ada")
        usage()
    if bAll:
        for l in ["c", "Ada", "Scala", "Rust", "python"]:
            cfg = TestConfig(
                language=l, rootDir=rootDir, slim=slim, acnV2=acnV2,
                icdPdus=icdPdus, xerMode=xerMode,
                path_to_asn1scc=path_to_asn1scc, jobs=jobs, workDir=workDir)
            encoding = "XER" if xerMode else "ACN"
            submain(cfg, "", cntTest)
    else:
        if lang not in ["c", "Ada", 'Scala', 'python', 'Rust']:
            safe_print("Invalid language argument")
            usage()

        if testCaseSet != "" and not os.path.exists(testCaseSet):
            safe_print("File '" + testCaseSet + "' not found.")
            usage()
        if lang.lower() == "c":
            os.putenv("PATH", "/usr/bin:" + os.getenv("PATH"))
        if lang == "Rust":
            if shutil.which("cargo") is None:
                safe_print("Error: 'cargo' not found in PATH. Install Rust toolchain (rustup).")
                sys.exit(1)

        cfg = TestConfig(
            language=lang, rootDir=rootDir, slim=slim, acnV2=acnV2,
            icdPdus=icdPdus, xerMode=xerMode,
            path_to_asn1scc=path_to_asn1scc, jobs=jobs, workDir=workDir, adaAssertions=adaAssertions)

        submain(cfg, testCaseSet, cntTest)

    safe_print("Test run ended succesfully. Number of test cases run :", results.get_nTests())
    known = results.get_known_failures()
    if known:
        safe_print(f"Known failures ({len(known)}, KNOWN_FAILURE markers):")
        safe_print('\n'.join(known))
    errs = results.get_errors()
    if errs:
        safe_print('\n'.join(errs))
        sys.exit(1)


if __name__ == "__main__":
    main()
