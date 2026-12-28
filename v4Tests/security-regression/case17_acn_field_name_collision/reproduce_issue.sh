#!/usr/bin/env bash
# Name collision of ACN fields: two ACN fields of one type assignment whose paths differ only where '-' and '.' fall
# ('a.b-h.n' / 'a-b.h.n') get one name in the generated code. The compiler must reject such a grammar with a located
# error that names both fields (exit code 3), in every mode (legacy, -slim, --acn-v2, --acn-v2 -slim), C and Ada, and
# accept the twin grammar whose fields are named apart ('a.b-h.n' / 'a-b.h.k'): its -atc tests and the harnesses pass.
# When a compiler accepts a colliding grammar, the script builds the harness of that output to show the effect:
# C with AddressSanitizer (test.c), Ada with run-time checks and with checks suppressed (-gnatp, test_oct.adb).
set -uo pipefail
cd "$(dirname "$0")"
case_dir="$PWD"
compiler="${ASN1SCC:-asn1scc}"
rm -rf build
mkdir -p build
status=0

fail() { echo "FAIL: $*"; status=1; }
pass() { echo "PASS: $*"; }

mode_flags() {
    case "$1" in
        legacy)  ;;
        slim)    echo "-slim" ;;
        v2)      echo "--acn-v2" ;;
        v2-slim) echo "--acn-v2 -slim" ;;
    esac
}

# C harness (test.c) under AddressSanitizer: exit 0 when the decoded value is right
run_c_harness() {
    local g="$1" out="$2" G
    G=$(echo "$g" | tr a-z A-Z)
    if ! gcc -g -O0 -fsanitize=address -fno-omit-frame-pointer -I "$out" -DG_$G -DHEADER="\"$g.h\"" \
            "$out"/*.c test.c -o "$out/harness" -lm > "$out/harness-build.log" 2>&1; then
        echo "   harness build failed: $(grep -m1 error "$out/harness-build.log")"
        return 1
    fi
    ASAN_OPTIONS=detect_leaks=0 timeout 60s "$out/harness" > "$out/harness.log" 2>&1
    local rc=$?
    echo "   C harness exit $rc: $(grep -m1 -E 'ERROR: AddressSanitizer|decode ok' "$out/harness.log")"
    return $rc
}

# Ada harness test_<g>.adb, with checks and with -gnatp: exit 0 when the decoded value and the guard are right
run_ada_harness() {
    local g="$1" out="$2" rc=0
    for checks in on off; do
        local obj="$out/obj-$checks" flags=(-gnat2012 -g)
        [[ "$checks" == off ]] && flags+=(-gnatp)
        mkdir -p "$obj"
        if ! (cd "$obj" && gnatmake -q "${flags[@]}" -I"$case_dir" -I"$out" "test_$g.adb" -o "$out/test-$checks") > "$out/ada-build-$checks.log" 2>&1; then
            echo "   Ada harness build failed (checks $checks): $(grep -m1 -i error "$out/ada-build-$checks.log")"
            rc=1; continue
        fi
        timeout 60s "$out/test-$checks" > "$out/ada-$checks.log" 2>&1
        local r=$?
        echo "   Ada harness (checks $checks) exit $r: $(grep -m1 -E 'decode|raised' "$out/ada-$checks.log")"
        [[ $r -eq 0 ]] || rc=1
    done
    return $rc
}

# expect_reject <grammar> <expected error line>
expect_reject() {
    local g="$1" expected="$2"
    for lang in c Ada; do
        for mode in legacy slim v2 v2-slim; do
            local out="$case_dir/build/$g-$lang-$mode"
            mkdir -p "$out"
            # shellcheck disable=SC2046
            "$compiler" -$lang -ACN $(mode_flags $mode) -equal -o "$out" "$g.asn" "$g.acn" > "$out.stderr" 2>&1
            local rc=$?
            if [[ $rc -eq 3 ]] && grep -qxF "$expected" "$out.stderr"; then
                pass "$g $lang $mode rejected"
            elif [[ $rc -eq 0 ]]; then
                fail "$g $lang $mode accepted (exit 0)"
                case "$lang" in
                    c)   run_c_harness "$g" "$out" ;;
                    Ada) [[ -f "test_$g.adb" ]] && run_ada_harness "$g" "$out" ;;
                esac
            else
                fail "$g $lang $mode exit $rc, expected 3 and: $expected; got: $(head -c 400 "$out.stderr")"
            fi
        done
    done
}

# expect_accept <grammar>: generation, -atc tests and the harnesses pass
expect_accept() {
    local g="$1"
    for lang in c Ada; do
        for mode in legacy slim v2 v2-slim; do
            local out="$case_dir/build/$g-$lang-$mode" atc="$case_dir/build/$g-$lang-$mode-atc"
            mkdir -p "$out" "$atc"
            # shellcheck disable=SC2046
            if ! "$compiler" -$lang -ACN $(mode_flags $mode) -equal -o "$out" "$g.asn" "$g.acn" > "$out.stderr" 2>&1 ||
               ! "$compiler" -$lang -ACN $(mode_flags $mode) -atc -o "$atc" "$g.asn" "$g.acn" > "$atc.stderr" 2>&1; then
                fail "$g $lang $mode rejected: $(head -c 400 "$out.stderr" "$atc.stderr")"
                continue
            fi
            local ok=1
            if (cd "$atc" && make > build.log 2>&1); then
                case "$lang" in
                    c)   (cd "$atc" && timeout 120s ./mainprogram > run.log 2>&1) || ok=0 ;;
                    Ada) (cd "$atc/obj_x86/debug" && timeout 120s ./mainprogram > ../../run.log 2>&1) || ok=0 ;;
                esac
            else
                echo "   -atc build failed: $(grep -m1 -i error "$atc/build.log")"; ok=0
            fi
            case "$lang" in
                c)   run_c_harness "$g" "$out" || ok=0 ;;
                Ada) run_ada_harness "$g" "$out" || ok=0 ;;
            esac
            [[ $ok -eq 1 ]] && pass "$g $lang $mode accepted, -atc tests and harness pass" || fail "$g $lang $mode"
        done
    done
}

# expect_generate <grammar> <lang>...: every backend accepts the grammar (default mode; --acn-v2 where the backend
# offers it) — names that only Python's own short-name scheme would share are not a collision
expect_generate() {
    local g="$1"; shift
    for lang in "$@"; do
        for mode in legacy v2; do
            [[ "$mode" == v2 && "$lang" != c && "$lang" != Ada ]] && continue   # --acn-v2: C and Ada only
            local out="$case_dir/build/$g-$lang-$mode-gen"
            mkdir -p "$out"
            # shellcheck disable=SC2046
            if "$compiler" -$lang -ACN $(mode_flags $mode) -atc -o "$out" "$g.asn" "$g.acn" > "$out.stderr" 2>&1; then
                pass "$g $lang $mode accepted"
            else
                fail "$g $lang $mode rejected: $(head -c 400 "$out.stderr")"
            fi
        done
    done
}

# expect_atc <grammar>: accepted, and the C / Ada -atc tests pass in every mode
expect_atc() {
    local g="$1"
    for lang in c Ada; do
        for mode in legacy slim v2 v2-slim; do
            local atc="$case_dir/build/$g-$lang-$mode-atc"
            mkdir -p "$atc"
            # shellcheck disable=SC2046
            if ! "$compiler" -$lang -ACN $(mode_flags $mode) -atc -equal -o "$atc" "$g.asn" "$g.acn" > "$atc.stderr" 2>&1; then
                fail "$g $lang $mode rejected: $(head -c 400 "$atc.stderr")"; continue
            fi
            local ok=1
            if (cd "$atc" && make > build.log 2>&1); then
                case "$lang" in
                    c)   (cd "$atc" && timeout 120s ./mainprogram > run.log 2>&1) || ok=0 ;;
                    Ada) (cd "$atc/obj_x86/debug" && timeout 120s ./mainprogram > ../../run.log 2>&1) || ok=0 ;;
                esac
            else
                echo "   -atc build failed: $(grep -m1 -i error "$atc/build.log")"; ok=0
            fi
            [[ $ok -eq 1 ]] && pass "$g $lang $mode accepted, -atc tests pass" || fail "$g $lang $mode -atc tests"
        done
    done
}

msg="get the same name 'Top_a_b_h_n' in the generated code. Rename one of them."
expect_reject oct "oct.acn:4:24: error: Name collision of ACN fields: ACN field 'Top.a.b-h.n' and ACN field 'Top.a-b.h.n' $msg"
expect_reject bits "bits.acn:4:24: error: Name collision of ACN fields: ACN field 'Top.a.b-h.n' and ACN field 'Top.a-b.h.n' $msg"
expect_reject typed "typed.acn:4:24: error: Name collision of ACN fields: ACN field 'Top.a.b-h.n' and ACN field 'Top.a-b.h.n' $msg"
expect_reject arg "arg.acn:6:24: error: Name collision of ACN fields: ACN field 'Top.a.b-h.n' and ACN field 'Top.a-b.h.n' $msg"
expect_reject opt "opt.acn:6:24: error: Name collision of ACN fields: ACN field 'Top.a.b-h.n' and ACN field 'Top.a-b.h.n' $msg"
expect_accept twin
expect_generate short c Ada python Rust Scala
expect_atc short
expect_atc tmlen

[[ $status -eq 0 ]] && echo "ALL PASS" || echo "FAILURES"
exit $status
