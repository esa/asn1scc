#!/bin/sh
# -icdPdus generates the functions of the listed PDUs and of what they call.
# Each test-cases/icd-pdus/<n>.asn1 names its PDUs in its first line
# ("-- -icdPdus A,B: ..."); the generated code must compile and link with
# them only:
#  - C (no encoding): with <n>_test.c when it exists, else with an empty main;
#  - C -uPER, C -ig -uPER, C -ACN: with an empty main (every generated object
#    is linked, so a call of a function that was not generated fails);
#  - Ada -uPER, Ada -ACN: every unit compiles (a call of an init function that
#    was not generated is an "is undefined" error).
# The -atc tests cannot see this class: their dummy init calls record the
# init functions as called (cycle i231b, Codex P1).
# A line "-- icdPdus-known-failure <config>: <reason>" marks a strict expected
# failure of that configuration: it must fail (a pass stops the run: remove
# the marker).
# The C -ig output uses GNU range designators ([0 ... n-1] = 0), so it is
# compiled as gnu11 without -pedantic-errors.
# ASN1SCC overrides the compiler (executable or .dll), as for runTests.py.

set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cases=$root/test-cases/icd-pdus
compiler=${ASN1SCC:-$root/../asn1scc/bin/Debug/net10.0/asn1scc}
work=$(mktemp -d "${TMPDIR:-/tmp}/asn1scc-icdpdus.XXXXXX")
trap 'rm -rf "$work"' EXIT HUP INT TERM

run_compiler() {
    case $compiler in
        *.dll) dotnet "$compiler" "$@" ;;
        *) "$compiler" "$@" ;;
    esac
}

printf 'int main(void)\n{\n    return 0;\n}\n' > "$work/empty_main.c"

check_c() {
    cc $3 -Wall -Wextra -Werror -I "$1" "$1"/*.c "$2" -o "$1/test" &&
        "$1/test"
}

check_ada() {
    (cd "$1" && gnatmake -c -q -gnat2012 ./*.adb)
}

for asn1 in "$cases"/*.asn1; do
    n=$(basename "$asn1" .asn1)
    pdus=$(sed -n '1s/^-- -icdPdus \([^:]*\):.*/\1/p' "$asn1")
    test=$cases/${n}_test.c
    [ -f "$test" ] || test=$work/empty_main.c
    out=$work/$n
    mkdir "$out"
    run_compiler -c -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null
    check_c "$out" "$test" "-std=c11 -pedantic-errors"
    echo "icdPdus $n OK"
    known=$(sed -n 's/^-- icdPdus-known-failure \([a-z-]*\):.*/\1/p' "$asn1")
    for cfg in c-uper c-ig-uper c-acn ada-uper ada-acn; do
        out=$work/$n-$cfg
        mkdir "$out"
        case $cfg in
            c-uper)    run_compiler -c -uPER -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null ;;
            c-ig-uper) run_compiler -c -ig -uPER -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null ;;
            c-acn)     run_compiler -c -ACN -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null ;;
            ada-uper)  run_compiler -Ada -uPER -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null ;;
            ada-acn)   run_compiler -Ada -ACN -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null ;;
        esac
        rc=0
        case $cfg in
            c-ig-*) check_c "$out" "$work/empty_main.c" "-std=gnu11" >"$out/build.log" 2>&1 || rc=$? ;;
            c-*)    check_c "$out" "$work/empty_main.c" "-std=c11 -pedantic-errors" >"$out/build.log" 2>&1 || rc=$? ;;
            ada-*)  check_ada "$out" >"$out/build.log" 2>&1 || rc=$? ;;
        esac
        case " $known " in
            *" $cfg "*)
                if [ $rc = 0 ]; then
                    echo "icdPdus $n $cfg passes: remove its icdPdus-known-failure marker"
                    exit 1
                fi
                echo "icdPdus $n $cfg known failure OK" ;;
            *)
                if [ $rc != 0 ]; then
                    cat "$out/build.log"
                    echo "icdPdus $n $cfg FAILED"
                    exit 1
                fi
                echo "icdPdus $n $cfg OK" ;;
        esac
    done
done

echo "icdPdus checks passed"
