#!/bin/sh
# -icdPdus generates the functions of the listed PDUs and of what they call.
# Each test-cases/icd-pdus/<n>.asn1 names its PDUs in its first line
# ("-- -icdPdus A,B: ..."); the generated code must compile and link with
# them only:
#  - C (no encoding): with <n>_test.c when it exists, else with an empty main;
#  - every leg with an encoding (C / Ada -uPER, -ACN, --acn-v2, -XER, also
#    with -ig / -equal; cycle i379d): an output without the PDUs' own codecs
#    also builds, so the C legs link and run a main that initialises each PDU,
#    encodes the value with the PDU's encoder (must succeed) and decodes it
#    with its decoder (must succeed; XER: the result is not checked, Issue 385
#    on 012), and the Ada legs compile every body, then build, link and run a
#    main that calls <PDU>[_ACN|_XER]_Encode / _Decode of each package that
#    declares them outside comments, with the same success checks.
#    Every generated C object is linked, so a call of a function that was not
#    generated fails; every Ada unit compiles (a call of an init function
#    that was not generated is an "is undefined" error).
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
#    016: a reference in another module to a type holding an OBJECT
#    IDENTIFIER calls that type's uPER / XER functions (since Issue 384;
#    before it reused that type's body, with its calls).
# The -atc tests with an encoding cannot see this class: their dummy init calls
# record the init functions as called, their encode / decode tests every
# retained type's _Equal (cycle i231b, Codex P1; cycle i379).
# A line "-- icdPdus-known-failure <config> /<ERE>/ <reason>" marks a strict
# expected failure of that configuration: it must fail (a pass stops the run:
# remove the marker), its log must match the extended regular expression, and
# it must not fail otherwise: a compiler / linker error, a fatal error or a
# crash fails the leg.
# A line "-- icdPdus-no-codec-check <PDU> <uper|acn|xer>: <reason>" takes that
# PDU out of the codec checks of the legs of that encoding (the leg still
# generates and builds the output with it; the other PDUs are still checked).
# Use it for a PDU without codecs of its own (an ACN-parameterised type: its
# callers inline it, there is no <PDU>_ACN_Encode) or whose init value its own
# encoder / decoder rejects; prefer another PDU when the case allows it. An
# encoding leg left with no PDU to check fails.
# The CI also runs v4Tests/scripts/icdPdusOracle.py: one PDU per corpus file
# (test-cases/acn) and per PUS-C service group, with the corpus ACN.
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

# Encoding legs (cycle i379, Codex reviews c P3 and c r2 P3): an output without the PDUs' own codecs also builds,
# so every C encoding leg links and runs a main that initialises each PDU, encodes the value with the PDU's encoder
# and decodes it with its decoder, and every Ada encoding leg requires their declarations (compiling the package
# body then requires their bodies). The XER decode result is not checked: XER decoding of a fixed-size subtype of a
# variable-size SEQUENCE OF fails with and without -icdPdus (012, Issue 385).
# leg_encoding <leg>: the encoding whose codecs the leg requires (none: no encoding flag)
leg_encoding() {
    case $1 in
        *-uper)          echo uper ;;
        *-acn|*-acnv2)   echo acn ;;
        *-xer)           echo xer ;;
        *)               echo none ;;
    esac
}

# check_c_codec <dir> <case> <PDUs> <uper|acn|xer> <C flags>
check_c_codec() {
    case $4 in
        uper) stream=BitStream;  enc=_Encode;     dec=_Decode;     size=REQUIRED_BYTES_FOR_ENCODING ;;
        acn)  stream=BitStream;  enc=_ACN_Encode; dec=_ACN_Decode; size=REQUIRED_BYTES_FOR_ACN_ENCODING ;;
        xer)  stream=ByteStream; enc=_XER_Encode; dec=_XER_Decode; size=REQUIRED_BYTES_FOR_XER_ENCODING ;;
    esac
    main=$work/$2-$4_main.c
    {
        echo "#include \"$2.h\""
        echo "int main(void)"
        echo "{"
        echo "    int err = 0;"
        for p in $(echo "$3" | tr ',' ' '); do
            t=$(echo "$p" | tr '-' '_')
            echo "    {"
            echo "        static $t v;"
            echo "        static byte buf[${t}_$size + 1];"
            echo "        $stream s;"
            echo "        ${t}_Initialize(&v);"
            echo "        ${stream}_Init(&s, buf, ${t}_$size);"
            echo "        if (!${t}$enc(&v, &s, &err, TRUE)) return 1;"
            echo "        ${stream}_AttachBuffer(&s, buf, ${t}_$size);"
            if [ "$4" = xer ]; then
                echo "        (void)${t}$dec(&v, &s, &err);"
            else
                echo "        if (!${t}$dec(&v, &s, &err)) return 2;"
            fi
            echo "    }"
        done
        echo "    return 0;"
        echo "}"
    } > "$main"
    check_c "$1" "$main" "$5"
}

# check_ada_codec <dir> <PDUs> <uper|acn|xer>
# check_ada_codec <dir> <PDUs> <uper|acn|xer>: every body compiles, then a main that calls each PDU's encoder and
# decoder (in every package that declares them outside comments) is built, bound, linked and run: the encode and
# (uPER / ACN) the decode of the init value must succeed. XER: the decode result is not checked (Issue 385).
check_ada_codec() {
    case $3 in
        uper) sfx= ;    stream=_uPER_Stream ;;
        acn)  sfx=_ACN; stream=_ACN_Stream ;;
        xer)  sfx=_XER; stream=_XER_Stream ;;
    esac
    check_ada "$1" || return 1
    main=$1/icd_main.adb
    withs=
    body=
    for p in $(echo "$2" | tr ',' ' '); do
        t=$(echo "$p" | tr '-' '_')
        found=
        for ads in "$1"/*.ads; do
            case $(basename "$ads") in adaasn1rtl*|board_config*) continue ;; esac
            code=$(sed 's/--.*//' "$ads")
            echo "$code" | grep -qiE "procedure ${t}${sfx}_Encode[ (]" || continue
            echo "$code" | grep -qiE "procedure ${t}${sfx}_Decode[ (]" || continue
            pkg=$(echo "$code" | sed -n 's/^ *package \([A-Za-z0-9_.]*\) .*/\1/p' | head -n 1)
            [ -n "$pkg" ] || continue
            found=yes
            withs="$withs
with $pkg;"
            if [ "$3" = xer ]; then
                dec="      S.CurrentByte := 1;
      $pkg.${t}${sfx}_Decode (V, S, R);"
            else
                dec="      $pkg.${t}${sfx}_Decode (V, S, R);
      if not R.Success then GNAT.OS_Lib.OS_Exit (2); end if;"
            fi
            body="$body
   declare
      V : $pkg.$t := $pkg.${t}_Init;
      S : $pkg.${t}$stream;
      R : adaasn1rtl.ASN1_RESULT;
   begin
      $pkg.${t}${sfx}_Encode (V, S, R);
      if not R.Success then GNAT.OS_Lib.OS_Exit (1); end if;
$dec
   end;"
        done
        if [ -z "$found" ]; then
            echo "${t}${sfx}_Encode / ${t}${sfx}_Decode are not declared (outside comments) in any package"
            return 1
        fi
    done
    {
        echo "$withs" | sort -u
        echo "with adaasn1rtl;"
        echo "with GNAT.OS_Lib;"
        echo "procedure Icd_Main is"
        echo "begin"
        echo "   null;$body"
        echo "end Icd_Main;"
    } > "$main"
    (cd "$1" && gnatmake -q -gnat2012 icd_main.adb && ./icd_main)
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
    known=$(sed -n 's/^-- icdPdus-known-failure \([a-z0-9-]*\)[ :].*/\1/p' "$asn1" | tr '\n' ' ')
    # "<PDU>:<encoding>" opted out of the codec checks (icdPdus-no-codec-check)
    nocodec=$(sed -n 's/^-- icdPdus-no-codec-check \([A-Za-z0-9-]*\) \([a-z]*\):.*/\1:\2/p' "$asn1" | tr '\n' ' ')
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
        enc=$(leg_encoding $cfg)
        # the PDUs whose codecs this leg checks; an encoding leg that would check none fails
        codecpdus=
        for p in $(echo "$pdus" | tr ',' ' '); do
            case " $nocodec " in
                *" $p:$enc "*) ;;
                *) codecpdus=${codecpdus:+$codecpdus,}$p ;;
            esac
        done
        if [ $enc != none ] && [ -z "$codecpdus" ]; then
            echo "no PDU left to check (icdPdus-no-codec-check)" >"$out/build.log"
            rc=1
        fi
        [ $rc = 0 ] && case $cfg in
            *-atc)  check_atc "$out" >"$out/build.log" 2>&1 || rc=$? ;;
            c-ig-*) if [ $enc = none ]; then check_c "$out" "$work/empty_main.c" "-std=gnu11"
                    else check_c_codec "$out" "$n" "$codecpdus" $enc "-std=gnu11"; fi >"$out/build.log" 2>&1 || rc=$? ;;
            c-*)    if [ $enc = none ]; then check_c "$out" "$work/empty_main.c" "-std=c11 -pedantic-errors"
                    else check_c_codec "$out" "$n" "$codecpdus" $enc "-std=c11 -pedantic-errors"; fi >"$out/build.log" 2>&1 || rc=$? ;;
            ada-*)  if [ $enc = none ]; then check_ada "$out"
                    else check_ada_codec "$out" "$codecpdus" $enc; fi >"$out/build.log" 2>&1 || rc=$? ;;
        esac
        case " $known " in
            *" $cfg "*)
                if [ $rc = 0 ]; then
                    echo "icdPdus $n $cfg passes: remove its icdPdus-known-failure marker"
                    exit 1
                fi
                pat=$(sed -n "s|^-- icdPdus-known-failure $cfg /\([^/]*\)/.*|\1|p" "$asn1" | head -n 1)
                if [ -z "$pat" ]; then
                    echo "icdPdus $n $cfg: its icdPdus-known-failure marker names no /pattern/"
                    exit 1
                fi
                if ! grep -qE -- "$pat" "$out/build.log" ||
                   grep -qiE ': error: |undefined reference|fatal error|internal compiler error|bug detected|Killed|threw an exception|Unhandled exception' "$out/build.log"; then
                    cat "$out/build.log"
                    echo "icdPdus $n $cfg fails differently from its icdPdus-known-failure marker (/$pat/)"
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
