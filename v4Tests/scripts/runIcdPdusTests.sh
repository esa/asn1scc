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
#  - C / Ada -atc without an encoding and without -equal: the automatic tests
#    build and run; only the PDUs' _Equal closure is generated, so a missing
#    Equal call edge does not build (cycle i379, Issue 252);
#  - -equal (C, C -ACN, C --acn-v2, C -ig -ACN, Ada -uPER, Ada -ACN,
#    Ada --acn-v2): every type assignment's _Equal is generated (Maxime's
#    request, cycle i379) and must build; also -equal -atc on 008, and C and
#    Ada -atc from one invocation on 013;
#  - C / Ada --acn-v2 (cycle i379): the codecs of CONTAINING contents are
#    reached through their sites (010), the call edges recorded after an
#    --acn-v2 CONTAINING site are kept, and the init functions that printed
#    value assignments call are generated (014);
#  - C / Ada -XER (cycle i379): XER functions follow -icdPdus like the other
#    encodings: a type assignment's XER functions call its validator and the
#    XER functions of the type assignments its references name (015); also
#    C / Ada -atc -XER on 015, whose XER test functions call the type's _Equal;
#    the C leg calls each PDU's XER encoder and decoder, the Ada leg requires
#    their declarations; 016: a reference to a type holding an OBJECT
#    IDENTIFIER reuses that type's uPER / XER body (with its calls).
# The -atc tests with an encoding cannot see this class: their dummy init calls
# record the init functions as called, their encode / decode tests every
# retained type's _Equal (cycle i231b, Codex P1; cycle i379).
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

# -XER legs (cycle i379, Codex review c P3): an output without the PDUs' XER functions also builds, so C links a main
# that encodes each PDU's init value with <PDU>_XER_Encode and calls <PDU>_XER_Decode, and Ada requires their
# declarations. The decode result is not checked: XER decoding of a fixed-size subtype of a variable-size SEQUENCE OF
# fails with and without -icdPdus (012).
check_c_xer() {
    main=$work/$2-xer_main.c
    {
        echo "#include \"$2.h\""
        echo "int main(void)"
        echo "{"
        echo "    int err = 0;"
        for p in $(echo "$3" | tr ',' ' '); do
            t=$(echo "$p" | tr '-' '_')
            echo "    {"
            echo "        static $t v;"
            echo "        static byte buf[${t}_REQUIRED_BYTES_FOR_XER_ENCODING + 1];"
            echo "        ByteStream s;"
            echo "        ${t}_Initialize(&v);"
            echo "        ByteStream_Init(&s, buf, ${t}_REQUIRED_BYTES_FOR_XER_ENCODING);"
            echo "        if (!${t}_XER_Encode(&v, &s, &err, TRUE)) return 1;"
            echo "        ByteStream_AttachBuffer(&s, buf, ${t}_REQUIRED_BYTES_FOR_XER_ENCODING);"
            echo "        (void)${t}_XER_Decode(&v, &s, &err);"
            echo "    }"
        done
        echo "    return 0;"
        echo "}"
    } > "$main"
    check_c "$1" "$main" "-std=c11 -pedantic-errors"
}

check_ada_xer() {
    check_ada "$1" || return 1
    for p in $(echo "$2" | tr ',' ' '); do
        t=$(echo "$p" | tr '-' '_')
        for f in Encode Decode; do
            if ! grep -qE "procedure ${t}_XER_${f}[ (]" "$1"/*.ads; then
                echo "${t}_XER_${f} is not declared"
                return 1
            fi
        done
    done
}

# A run of the automatic tests must report at least one test (an empty PDU list or
# an empty closure generates a test program that runs nothing and passes).
ran_tests() {
    cat "$1"
    if ! grep -qE '^All test cases \([1-9][0-9]*\) run successfully\.' "$1"; then
        echo "no automatic test ran"
        return 1
    fi
}

check_atc() {
    (cd "$1" && make -s && if [ -x ./mainprogram ]; then ./mainprogram; else ./obj_x86/debug/mainprogram; fi) \
        >"$1/run.log" 2>&1 || { cat "$1/run.log"; return 1; }
    ran_tests "$1/run.log"
}

for asn1 in "$cases"/*.asn1; do
    n=$(basename "$asn1" .asn1)
    pdus=$(sed -n '1s/^-- -icdPdus \([^:]*\):.*/\1/p' "$asn1")
    if [ -z "$pdus" ]; then
        echo "icdPdus $n: no PDU list (the first line must read \"-- -icdPdus A,B: <purpose>\")"
        exit 1
    fi
    test=$cases/${n}_test.c
    [ -f "$test" ] || test=$work/empty_main.c
    out=$work/$n
    mkdir "$out"
    run_compiler -c -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null
    check_c "$out" "$test" "-std=c11 -pedantic-errors"
    echo "icdPdus $n OK"
    known=$(sed -n 's/^-- icdPdus-known-failure \([a-z0-9-]*\):.*/\1/p' "$asn1" | tr '\n' ' ')
    for cfg in c-uper c-ig-uper c-acn c-acnv2 c-atc c-equal c-equal-acn c-equal-acnv2 c-ig-equal-acn c-xer \
               ada-uper ada-acn ada-acnv2 ada-atc ada-equal-uper ada-equal-acn ada-equal-acnv2 ada-xer; do
        out=$work/$n-$cfg
        mkdir "$out"
        case $cfg in
            c-uper)    run_compiler -c -uPER -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null ;;
            c-ig-uper) run_compiler -c -ig -uPER -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null ;;
            c-acn)     run_compiler -c -ACN -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null ;;
            ada-uper)  run_compiler -Ada -uPER -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null ;;
            ada-acn)   run_compiler -Ada -ACN -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null ;;
            c-acnv2)   run_compiler -c -ACN --acn-v2 -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null ;;
            ada-acnv2) run_compiler -Ada -ACN --acn-v2 -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null ;;
            c-atc)     run_compiler -c -atc -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null ;;
            c-equal)   run_compiler -c -equal -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null ;;
            c-equal-acn)    run_compiler -c -equal -ACN -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null ;;
            c-equal-acnv2)  run_compiler -c -equal -ACN --acn-v2 -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null ;;
            c-ig-equal-acn) run_compiler -c -ig -equal -ACN -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null ;;
            c-xer)     run_compiler -c -XER -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null ;;
            ada-atc)   run_compiler -Ada -atc -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null ;;
            ada-equal-uper)  run_compiler -Ada -equal -uPER -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null ;;
            ada-equal-acn)   run_compiler -Ada -equal -ACN -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null ;;
            ada-equal-acnv2) run_compiler -Ada -equal -ACN --acn-v2 -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null ;;
            ada-xer)   run_compiler -Ada -XER -icdPdus "$pdus" -o "$out" "$asn1" >/dev/null ;;
        esac
        rc=0
        case $cfg in
            *-atc)  check_atc "$out" >"$out/build.log" 2>&1 || rc=$? ;;
            c-xer)  check_c_xer "$out" "$n" "$pdus" >"$out/build.log" 2>&1 || rc=$? ;;
            ada-xer) check_ada_xer "$out" "$pdus" >"$out/build.log" 2>&1 || rc=$? ;;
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

# cycle i379 (Maxime's request): an explicit -equal generates every type assignment's _Equal, also one the PDUs
# never reach (008: Other); -atc alone generates only the PDUs' closure. -equal -atc: every _Equal is generated, the
# automatic tests are those of -atc (the PDUs' closure), and they build and run.
out=$work/008-c-equal-atc
mkdir "$out"
run_compiler -c -equal -atc -icdPdus Top -o "$out" "$cases/008.asn1" >/dev/null
if ! check_atc "$out" >"$out/build.log" 2>&1; then
    cat "$out/build.log"
    echo "icdPdus 008 c-equal-atc FAILED"
    exit 1
fi
echo "icdPdus 008 c-equal-atc OK"
for cfg in c-equal ada-equal-uper c-equal-atc c-atc ada-atc; do
    case $cfg in
        c-*)   f=$work/008-$cfg/008.h ;;
        ada-*) f=$work/008-$cfg/m.ads ;;
    esac
    case $cfg in
        *-equal*) want=yes ;;
        *)        want=no ;;
    esac
    if grep -q 'Other_Equal' "$f"; then got=yes; else got=no; fi
    if [ $got != $want ]; then
        echo "icdPdus 008 $cfg: Other_Equal generated: $got, expected $want"
        exit 1
    fi
    echo "icdPdus 008 $cfg Other_Equal generated: $got OK"
done

# cycle i379 (Fable review A1): C and Ada generated by one invocation are built from the same AST; the owner of the
# typedef an Equal call names must be looked up with each language's own names (013: Gen in two modules). The output
# folder holds both: the Makefile builds the Ada automatic tests, the C ones are compiled by hand.
out=$work/013-c-ada-atc
mkdir "$out"
run_compiler -c -Ada -atc -renamePolicy 3 -icdPdus Hold -o "$out" "$cases/013.asn1" >/dev/null
if ! { check_atc "$out" &&
       cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -I "$out" "$out"/*.c -o "$out/ctest" &&
       "$out/ctest" >"$out/crun.log" 2>&1 && ran_tests "$out/crun.log"; } >"$out/build.log" 2>&1; then
    cat "$out/build.log"
    echo "icdPdus 013 c-ada-atc FAILED"
    exit 1
fi
echo "icdPdus 013 c-ada-atc OK"

# cycle i379 (stage c): with -atc -XER the XER test functions call the type's _Equal and validator (015: MyInt_Equal,
# which Top's inline equality never calls); they build and run. Other is unrelated to Top: its XER functions are
# generated without -icdPdus, not with it.
for cfg in c-atc-xer ada-atc-xer c-xer-all ada-xer-all; do
    out=$work/015-$cfg
    mkdir "$out"
    case $cfg in
        c-atc-xer)   run_compiler -c -atc -XER -icdPdus Top -o "$out" "$cases/015.asn1" >/dev/null ;;
        ada-atc-xer) run_compiler -Ada -atc -XER -icdPdus Top -o "$out" "$cases/015.asn1" >/dev/null ;;
        c-xer-all)   run_compiler -c -XER -o "$out" "$cases/015.asn1" >/dev/null ;;
        ada-xer-all) run_compiler -Ada -XER -o "$out" "$cases/015.asn1" >/dev/null ;;
    esac
    rc=0
    case $cfg in
        *-atc-*) check_atc "$out" >"$out/build.log" 2>&1 || rc=$? ;;
        c-*)     check_c "$out" "$work/empty_main.c" "-std=c11 -pedantic-errors" >"$out/build.log" 2>&1 || rc=$? ;;
        ada-*)   check_ada "$out" >"$out/build.log" 2>&1 || rc=$? ;;
    esac
    if [ $rc != 0 ]; then
        cat "$out/build.log"
        echo "icdPdus 015 $cfg FAILED"
        exit 1
    fi
    echo "icdPdus 015 $cfg OK"
done
for cfg in c-xer ada-xer c-atc-xer ada-atc-xer c-xer-all ada-xer-all; do
    case $cfg in
        c-*)   f=$work/015-$cfg/015.h ;;
        ada-*) f=$work/015-$cfg/m_one.ads ;;
    esac
    case $cfg in
        *-all) want=yes ;;
        *)     want=no ;;
    esac
    if ! grep -q 'Top_XER_Encode' "$f"; then
        echo "icdPdus 015 $cfg: Top_XER_Encode not generated"
        exit 1
    fi
    if grep -q 'Other_XER_Encode' "$f"; then got=yes; else got=no; fi
    if [ $got != $want ]; then
        echo "icdPdus 015 $cfg: Other_XER_Encode generated: $got, expected $want"
        exit 1
    fi
    echo "icdPdus 015 $cfg Other_XER_Encode generated: $got OK"
done

echo "icdPdus checks passed"
