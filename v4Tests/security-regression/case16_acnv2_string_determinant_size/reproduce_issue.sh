#!/usr/bin/env bash
# --acn-v2 IA5String determinant held in an AcnInsertedFieldRef (255 characters + NUL). The compiler must reject
# a deferred IA5String field or an IA5String ACN parameter of more than 255 characters with a located error, and
# accept 255 characters (C and Ada round trips of the -atc tests, --acn-v2 and legacy). Legacy ACN accepts every
# grammar here (it keeps the field in a local of its own type).
set -uo pipefail
cd "$(dirname "$0")"
case_dir="$PWD"
compiler="${ASN1SCC:-asn1scc}"
rm -rf build
mkdir -p build
status=0

fail() { echo "FAIL: $*"; status=1; }
pass() { echo "PASS: $*"; }

# build and run the generated -atc tests of one output folder
run_atc() {
    local lang="$1" out="$2"
    (cd "$out" && make > build.log 2>&1) || { echo "   build failed: $(grep -m1 -i error "$out/build.log")"; return 1; }
    case "$lang" in
        c)   (cd "$out" && timeout 60s ./mainprogram > run.log 2>&1) ;;
        Ada) (cd "$out/obj_x86/debug" && timeout 60s ./mainprogram > ../../run.log 2>&1) ;;
    esac
    local rc=$?
    [[ $rc -eq 0 ]] || echo "   run exit $rc: $(grep -m1 -i 'smash\|fail\|error\|raised' "$out/run.log")"
    return $rc
}

# expect_reject <grammar> <expected error line>
expect_reject() {
    local g="$1" expected="$2"
    for lang in c Ada; do
        local out="$case_dir/build/$g-$lang-v2"
        "$compiler" -$lang -ACN --acn-v2 -atc -o "$out" "$g.asn" "$g.acn" > "build/$g-$lang-v2.stderr" 2>&1
        local rc=$?
        if [[ $rc -eq 3 ]] && grep -qxF "$expected" "build/$g-$lang-v2.stderr"; then
            pass "$g $lang --acn-v2 rejected: $expected"
        elif [[ $rc -eq 0 ]]; then
            fail "$g $lang --acn-v2 accepted (exit 0)"
            if [[ "$g" == t300 || "$g" == x300 ]] && [[ "$lang" == c ]]; then
                run_atc c "$out" || echo "   (accepted grammar: the generated decoder writes past AcnInsertedFieldRef.str_value)"
            fi
        else
            fail "$g $lang --acn-v2 exit $rc, expected 3 and: $expected; got: $(head -c 300 "build/$g-$lang-v2.stderr")"
        fi
    done
}

# expect_roundtrip <grammar> <mode: v2 | legacy>
expect_roundtrip() {
    local g="$1" mode="$2" extra=()
    [[ "$mode" == v2 ]] && extra=(--acn-v2)
    for lang in c Ada; do
        local out="$case_dir/build/$g-$lang-$mode"
        if ! "$compiler" -$lang -ACN "${extra[@]}" -atc -o "$out" "$g.asn" "$g.acn" > "build/$g-$lang-$mode.stderr" 2>&1; then
            fail "$g $lang $mode rejected: $(head -c 300 "build/$g-$lang-$mode.stderr")"
        elif run_atc "$lang" "$out"; then
            pass "$g $lang $mode accepted, -atc tests pass"
        else
            fail "$g $lang $mode -atc tests"
        fi
    done
}

msg="which a deferred determinant does not support (use a SIZE of at most 255 characters)."
expect_reject t300 "t300.acn:3:14: error: --acn-v2: the IA5String determinant 't' has up to 300 characters, $msg"
expect_reject t256 "t256.acn:3:14: error: --acn-v2: the IA5String determinant 't' has up to 256 characters, $msg"
expect_reject x300 "x300.acn:2:14: error: --acn-v2: the IA5String determinant 's' has up to 300 characters, $msg"
expect_reject p300 "p300.acn:2:10: error: --acn-v2: the IA5String parameter 's' has up to 300 characters, $msg"
expect_roundtrip t255 v2
expect_roundtrip t255 legacy
expect_roundtrip t300 legacy

[[ $status -eq 0 ]] && echo "ALL PASS" || echo "FAILURES"
exit $status
