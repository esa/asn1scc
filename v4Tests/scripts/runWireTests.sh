#!/bin/sh
# acn-v2 checks that the -atc round trip cannot make (C only; the cases that
# are not specific to acn-v2 also run without --acn-v2):
#  - byte-exact wire checks: a wrong but self-consistent encoding (e.g. an
#    unmapped length) survives encode+decode, so <n>_wire_test.c asserts the
#    encoded bytes; for 016 to 018 also the round trip and the rejected
#    values (elements that disagree on a shared determinant);
#  - the warning printed for types that export a determinant to their parent.
# Test inputs: v4Tests/test-cases/acn/25-ACNV2-BOUNDARIES.
# ASN1SCC overrides the compiler (executable or .dll), as for runTests.py.
#
#   runWireTests.sh [-j N] [PART ...]   run the parts (default: all), N at a time (default 4)
#   runWireTests.sh --list              the names of the parts
#
# Every part_<name> function below is a part: it runs in a process and a work directory of its own, so it must not use
# a file, function or variable of another part (what several parts need stands before the first one). A new check goes
# into the part of its test number or into a new part_<name> function; nothing else to register.

set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cases=$root/test-cases/acn/25-ACNV2-BOUNDARIES
compiler=${ASN1SCC:-$root/../asn1scc/bin/Debug/net10.0/asn1scc}
work=$(mktemp -d "${TMPDIR:-/tmp}/asn1scc-wire.XXXXXX")
trap 'rm -rf "$work"' EXIT HUP INT TERM
tab=$(printf '\t')

run_compiler() {
    case $compiler in
        *.dll) dotnet "$compiler" "$@" ;;
        *) "$compiler" "$@" ;;
    esac
}

# the same with a time limit (exit code 124), for grammars on which the compiler did not terminate
run_compiler_60s() {
    case $compiler in
        *.dll) timeout 60 dotnet "$compiler" "$@" ;;
        *) timeout 60 "$compiler" "$@" ;;
    esac
}

# compiles the generated Rust crate in OUTDIR with MAIN as its main program and runs it with the other arguments
# run_rust_test OUTDIR MAIN ARG...
run_rust_test() {
    d=$1
    command -v cargo >/dev/null || { echo "this part needs cargo (Rust)" >&2; exit 1; }
    cp "$2" "$d/mainprogram.rs"
    shift 2
    (cd "$d" && RUSTFLAGS=-Awarnings cargo run -q --offline -- "$@")
}

# the values of a grammar in C (ASan / UBSan) and Ada (-gnata) against the bytes of acn-wire/066_model.py
# run_066_driver OUTDIR GRAMMAR ADA_PACKAGE MODE PREFIX ASN1 ACN
run_066_driver() {
    d=$1; g=$2; pkg=$3; m=$4; pre=$5; t=$root/test-cases/acn-wire
    mkdir "$d" "$d/ada"
    opts="-ACN $m -equal -fp AUTO"
    [ -n "$pre" ] && opts="$opts -typePrefix $pre"
    python3 -I "$t/066_model.py" expect "$g" >"$d/model.txt"
    # shellcheck disable=SC2086
    run_compiler_60s -c $opts -o "$d" "$6" "$7" >"$d/stderr.txt" 2>&1 || { cat "$d/stderr.txt"; exit 1; }
    python3 -I "$t/066_model.py" c "$pre" "$g" >"$d/rows.inc"
    cc -std=c11 -Wall -Wextra -Werror -Wshadow -Wno-unused-function -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -DGRAMMAR_H="\"$(basename "$6" .asn1).h\"" -I "$d" "$d"/*.c "$t/066_wire_test.c" -lm -o "$d/wire_test"
    "$d/wire_test" >"$d/wire.out"
    diff "$d/model.txt" "$d/wire.out" || { echo "acn-wire $g $m $pre C FAILED"; exit 1; }
    # shellcheck disable=SC2086
    run_compiler_60s -Ada $opts -o "$d/ada" "$6" "$7" >"$d/ada/stderr.txt" 2>&1 || { cat "$d/ada/stderr.txt"; exit 1; }
    { sed "s/\bGRAMMAR\b/$pkg/g" "$t/066_wire_test.adb"; python3 -I "$t/066_model.py" ada "$pre" "$g"; } >"$d/ada/wire_test.adb"
    (cd "$d/ada" && gnatmake -q -c -gnat2012 -gnatwae acn_wire_*.adb && gnatmake -q -gnat2012 -gnata wire_test.adb && ./wire_test >wire.out)
    diff "$d/model.txt" "$d/ada/wire.out" || { echo "acn-wire $g $m $pre Ada FAILED"; exit 1; }
    echo "acn-wire $g $m $pre (C, Ada) OK"
}

run_wire_test() {
    n=$1
    mode=$2
    out=$work/$n$mode
    mkdir "$out"
    if [ "$mode" = -legacy ]; then
        run_compiler -c -ACN -fp AUTO -equal -o "$out" "$cases/$n.asn1" "$cases/$n.acn"
    elif [ "$mode" = -ws4 ]; then
        run_compiler -c -ACN -fp AUTO -equal -wordSize 4 -fpWordSize 4 -o "$out" "$cases/$n.asn1" "$cases/$n.acn"
    else
        run_compiler -c -ACN --acn-v2 -fp AUTO -equal -o "$out" "$cases/$n.asn1" "$cases/$n.acn"
    fi
    helpers=
    helperInc=
    if [ -d "$cases/$n.helpers" ]; then
        helpers=$(ls "$cases/$n.helpers"/*.c)
        # headers of the helpers (e.g. the module of the mapping functions, test_mappers.h)
        helperInc="-I $cases/$n.helpers"
    fi
    sanitize=
    [ "$n" = 022 ] && sanitize=-fsanitize=address
    [ "$n" = 023 ] && sanitize="-fsanitize=undefined -fno-sanitize-recover=undefined"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror $sanitize -I "$out" $helperInc \
        "$out"/*.c $helpers "$cases/${n}_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "wire $n$mode OK"
}

part_boundaries() {
for n in 004 010 011 016 017 018 019 020 021 022 023 024 025 028 030 033 035 036 037 038 039; do
    run_wire_test $n ""
done

# The fixes checked by these cases are not specific to --acn-v2.
for n in 019 020 022 023 024 025 030 033 035 036 037 038; do
    run_wire_test $n -legacy
done

# 64-bit integer fields with -wordSize 4: sign extension in the upper bytes.
run_wire_test 036 -ws4
}

part_xer() {
# XER: a decoded value outside the constraints of its type is rejected.
out=$work/xer001
mkdir "$out"
run_compiler -c -XER -fp AUTO -equal -o "$out" "$root/test-cases/xer/02-constraints/001.asn1"
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -I "$out" \
    "$out"/*.c "$root/test-cases/xer/02-constraints/001_decode_test.c" -o "$out/decode_test"
"$out/decode_test"
echo "xer 001 OK"

# XER, Ada: a length outside the SIZE of an OCTET / BIT STRING is an error code, not Constraint_Error.
out=$work/xer002
mkdir "$out"
run_compiler -Ada -XER -o "$out" "$root/test-cases/xer/02-constraints/002.asn1"
cp "$root/test-cases/xer/02-constraints/002_decode_test.adb" "$out/decode_test.adb"
(cd "$out" && gnatmake -q -gnat2012 -gnata decode_test.adb && ./decode_test)
echo "xer 002 (Ada) OK"

# XER: <T>_REQUIRED_BYTES_FOR_XER_ENCODING of an ENUMERATED holds its longest item (GitHub #272).
out=$work/xer003
mkdir "$out"
run_compiler -c -XER -o "$out" "$root/test-cases/xer/02-constraints/003.asn1"
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -I "$out" \
    "$out"/*.c "$root/test-cases/xer/02-constraints/003_size_test.c" -o "$out/size_test"
"$out/size_test"
echo "xer 003 OK"

# XER: the same wrong and right messages in C (ASan / UBSan) and in Ada (plain, -gnata, -gnatp with ASan): a wrong
# number, a number outside its type, a list or string of another size, a missing end give FALSE and an error code.
cases=$root/test-cases/xer/02-constraints
out=$work/xer004
mkdir "$out"
run_compiler -c -XER -uPER -equal -o "$out" "$cases/004.asn1"
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
    -I "$out" "$out"/*.c "$cases/004_decode_test.c" -o "$out/decode_test"
"$out/decode_test" "$cases/004_rows.txt"
out=$work/xer004ada
mkdir "$out"
run_compiler -Ada -XER -uPER -equal -o "$out" "$cases/004.asn1"
cp "$cases/004_decode_test.adb" "$out/decode_test.adb"
(cd "$out" && gnatmake -q -f -gnat2012 decode_test.adb && ./decode_test "$cases/004_rows.txt")
(cd "$out" && gnatmake -q -f -gnat2012 -gnata decode_test.adb && ./decode_test "$cases/004_rows.txt")
(cd "$out" && gnatmake -q -f -gnat2012 -gnatp -fsanitize=address decode_test.adb -largs -fsanitize=address &&
    ./decode_test "$cases/004_rows.txt")
echo "xer 004 (C, Ada) OK"
}

part_xer_005() {
# XER: long OCTET / BIT STRINGs (GitHub issue 273), the automatic tests in C and Ada and messages of every length around the old limits.
cases=$root/test-cases/xer/02-constraints
for lang in c Ada; do
    out=$work/xer005$lang
    mkdir "$out"
    run_compiler "-$lang" -XER -atc -o "$out" "$cases/005.asn1"
    (cd "$out" && make coverage >make.log 2>&1) || { tail -20 "$out/make.log"; echo "xer 005 $lang FAILED"; exit 1; }
done
out=$work/xer005
mkdir "$out"
run_compiler -c -XER -o "$out" "$cases/005.asn1"
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
    -I "$out" "$out"/*.c "$cases/005_decode_test.c" -o "$out/decode_test"
"$out/decode_test"
echo "xer 005 (C, Ada) OK"
}

part_uper_001_003() {
# uPER OCTET / BIT STRING (CONTAINING X): the X.691 general length and the contents padded to whole octets (Issue 94),
# bytes cross-checked with pycrate; C (with ASan / UBSan) and Ada (-gnata: the RTL contracts are checked too).
out=$work/uper001
mkdir "$out"
run_compiler -c -uPER -equal -o "$out" "$root/test-cases/uper-wire/001.asn1"
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
    -I "$out" "$out"/*.c "$root/test-cases/uper-wire/001_wire_test.c" -o "$out/wire_test"
"$out/wire_test"
echo "uper-wire 001 OK"
out=$work/uper001ada
mkdir "$out"
run_compiler -Ada -uPER -equal -o "$out" "$root/test-cases/uper-wire/001.asn1"
cp "$root/test-cases/uper-wire/001_wire_test.adb" "$out/wire_test.adb"
(cd "$out" && gnatmake -q -gnat2012 -gnata wire_test.adb && ./wire_test)
echo "uper-wire 001 (Ada) OK"

# A component whose type is an OCTET STRING (CONTAINING X) type assignment: a region too short for its contents must
# make the whole decoder fail (Issue 133: the Ada decoders asserted that the call of the type assignment's decoder
# cannot fail and accepted the stream). uPER and ACN, legacy and --acn-v2; Ada also without -gnata, where only the
# result shows the defect (with -gnata the old code stops at its pragma Assert).
for mode in "" "--acn-v2"; do
    out=$work/uper002$mode
    mkdir "$out"
    run_compiler -c -uPER -ACN -equal $mode -o "$out" "$root/test-cases/uper-wire/002.asn1"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/uper-wire/002_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "uper-wire 002 $mode OK"
    for gnata in "" "-gnata"; do
        out=$work/uper002ada$mode$gnata
        mkdir "$out"
        run_compiler -Ada -uPER -ACN -equal $mode -o "$out" "$root/test-cases/uper-wire/002.asn1"
        cp "$root/test-cases/uper-wire/002_wire_test.adb" "$out/wire_test.adb"
        (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
        echo "uper-wire 002 (Ada) $mode $gnata OK"
    done
done

# An inline OCTET / BIT STRING (CONTAINING Box) whose contents are a CONTAINING type assignment: the contents are Box's
# encoding, and the region never exceeds the temporary buffer (Issue 134: the call and the buffer were named after the
# typedef Box shares with its contents, the decoders wrote past the buffer). uPER and ACN, legacy and --acn-v2; C with
# ASan / UBSan, Ada with and without -gnata.
for mode in "" "--acn-v2"; do
    out=$work/uper003$mode
    mkdir "$out"
    run_compiler -c -uPER -ACN -equal $mode -o "$out" "$root/test-cases/uper-wire/003.asn1"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/uper-wire/003_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "uper-wire 003 $mode OK"
    for gnata in "" "-gnata"; do
        out=$work/uper003ada$mode$gnata
        mkdir "$out"
        run_compiler -Ada -uPER -ACN -equal $mode -o "$out" "$root/test-cases/uper-wire/003.asn1"
        cp "$root/test-cases/uper-wire/003_wire_test.adb" "$out/wire_test.adb"
        (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
        echo "uper-wire 003 (Ada) $mode $gnata OK"
    done
done
}

part_uper_004_006() {
# Fragmented lengths (X.691 11.9.3.8) of variable-size types whose maximum is 64K or more: every rejected stream pins
# the error code and the bit position after the decoder, every valid one decodes to the expected value and encodes to
# the same bytes (Issue 152: the Ada decoders read blocks past the maximum size, took headers from C0 on as lengths,
# skipped a final part over the maximum and lost item failures). uPER and the ACN IA5String path, legacy and
# --acn-v2; C with ASan / UBSan; Ada without and with -gnata, and with -gnatp (no run-time checks: rows G1 / P1
# compare the guard regions around a value and the next component, which a write past the value inside the same
# allocation changes without any sanitizer report; ASan on top, with a finite stack). Issue 154: the rows NC* reject
# the layouts no X.691 encoder writes (a fragment header after a C1 .. C3 fragment, a two-octet length below 128);
# the -gnata build runs once more with every stream in a buffer of exactly REQUIRED_BYTES (--exact-size), where a
# decoder reading past REQUIRED_BITS fails an RTL precondition instead of returning FALSE.
for mode in "" "--acn-v2"; do
    out=$work/uper004$mode
    mkdir "$out"
    run_compiler -c -uPER -ACN -equal $mode -o "$out" "$root/test-cases/uper-wire/004.asn1"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/uper-wire/004_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "uper-wire 004 $mode OK"
    for gnat in "" "-gnata" "-gnatp"; do
        out=$work/uper004ada$mode$gnat
        mkdir "$out"
        run_compiler -Ada -uPER -ACN -equal $mode -o "$out" "$root/test-cases/uper-wire/004.asn1"
        cp "$root/test-cases/uper-wire/004_wire_test.adb" "$out/wire_test.adb"
        if [ "$gnat" = -gnatp ]; then
            (cd "$out" && gnatmake -q -gnat2012 -gnatp -g wire_test.adb -cargs -fsanitize=address \
                -largs -fsanitize=address && if [ "$(ulimit -s)" = unlimited ]; then ulimit -s 524288; fi && ./wire_test)
        else
            (cd "$out" && gnatmake -q -gnat2012 $gnat wire_test.adb && ./wire_test)
        fi
        if [ "$gnat" = -gnata ]; then
            (cd "$out" && ./wire_test --exact-size)
        fi
        echo "uper-wire 004 (Ada) $mode $gnat OK"
    done
done

# uPER OCTET / BIT STRING (CONTAINING X) of 16K units or more (Issue 154): the general length rejects a fragment
# header after a C1 .. C3 fragment and a two-octet length below 128, and accepts a final length after a C1 .. C3;
# rejections pin the error code and the bit position (Ada restores the position to the start of the CONTAINING when
# a fragmented length is rejected), valid streams are byte-exact; B80K: a fragment header after a C4.
# uPER, legacy and --acn-v2; C with ASan / UBSan, Ada without and with -gnata.
for mode in "" "--acn-v2"; do
    out=$work/uper005$mode
    mkdir "$out"
    run_compiler -c -uPER -ACN -equal $mode -o "$out" "$root/test-cases/uper-wire/005.asn1"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/uper-wire/005_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "uper-wire 005 $mode OK"
    for gnata in "" "-gnata"; do
        out=$work/uper005ada$mode$gnata
        mkdir "$out"
        run_compiler -Ada -uPER -ACN -equal $mode -o "$out" "$root/test-cases/uper-wire/005.asn1"
        cp "$root/test-cases/uper-wire/005_wire_test.adb" "$out/wire_test.adb"
        (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
        echo "uper-wire 005 (Ada) $mode $gnata OK"
    done
done

# uPER OBJECT IDENTIFIER / RELATIVE-OID (Issues 155 / 156): the contents length is a general length (one octet below
# 128, two octets from 128: Ada read 80 xx as a one-octet length of 128), and the decoders reject what no encoder
# writes (a two-octet length below 128, a fragment header, length 0, a length that ends inside a subidentifier, an arc
# beyond 64 bits, a subidentifier whose leading octet is 0x80) with the type's error code and C's bit position; valid
# streams up to 190 / 200 contents octets are byte-exact. uPER and ACN decoders, legacy and --acn-v2; C with ASan / UBSan, Ada without and with -gnata.
for mode in "" "--acn-v2"; do
    out=$work/uper006$mode
    mkdir "$out"
    run_compiler -c -uPER -ACN -equal $mode -o "$out" "$root/test-cases/uper-wire/006.asn1"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/uper-wire/006_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "uper-wire 006 $mode OK"
    for gnata in "" "-gnata"; do
        out=$work/uper006ada$mode$gnata
        mkdir "$out"
        run_compiler -Ada -uPER -ACN -equal $mode -o "$out" "$root/test-cases/uper-wire/006.asn1"
        cp "$root/test-cases/uper-wire/006_wire_test.adb" "$out/wire_test.adb"
        (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
        echo "uper-wire 006 (Ada) $mode $gnata OK"
    done
done
# C: the largest second arc under the first arc 2, -wordSize 4 and 8; $past is the first one that the validator refuses
for ws in 4 8; do
    past=18446744073709551536
    [ "$ws" = 4 ] && past=4294967216
    out=$work/uper006limit$ws
    mkdir "$out"
    echo "Lim DEFINITIONS AUTOMATIC TAGS ::= BEGIN O ::= OBJECT IDENTIFIER L ::= OBJECT IDENTIFIER ({2 $past} | {1 2 3}) END" >"$out/limit.asn1"
    run_compiler -c -uPER -equal -wordSize $ws -fpWordSize $ws -o "$out" "$out/limit.asn1"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/uper-wire/006_limit_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "uper-wire 006 limit, -wordSize $ws OK"
done
}

part_uper_007_008() {
# Fixed-size fragmented lengths (Issue 151): when the last fragment of SIZE(N), N >= 64K, holds a multiple of 16K items,
# a final length octet 0 follows (X.691 10.9.3.8.3 NOTE); valid streams are byte-exact (= asn1tools), any other final
# octet is rejected with the type's error code after the octet (Ada also after a block of elements with their own
# decoder, which set the error code to 0). uPER and the ACN IA5String path, legacy and --acn-v2; C with ASan / UBSan,
# Ada without and with -gnata (also --exact-size: buffers of exactly REQUIRED_BYTES), and with -gnatp + ASan. The
# generated Ada package is also compiled with the switches of the generated project (-gnatwae, no -gnata): the encoders
# of SIZE(81920) / SIZE(114688) / SIZE(147456) ended with a "possibly useless assignment" (-gnatwm), an error under
# -gnatwe. The X rows fail an element before the last one of its block (cycle 15g-b2: the OCTET / BIT STRING item loops
# have no check, those of IA5String characters and SEQUENCE OF elements must keep theirs).
for mode in "" "--acn-v2"; do
    out=$work/uper007$mode
    mkdir "$out"
    run_compiler -c -uPER -ACN -equal $mode -o "$out" "$root/test-cases/uper-wire/007.asn1"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/uper-wire/007_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "uper-wire 007 $mode OK"
    for gnata in "" "-gnata" "-gnatp"; do
        out=$work/uper007ada$mode$gnata
        mkdir "$out"
        run_compiler -Ada -uPER -ACN -equal $mode -o "$out" "$root/test-cases/uper-wire/007.asn1"
        if [ "$gnata" = "" ]; then
            (cd "$out" && gcc -c -gnatwae -gnat2012 -g -gnatf -gnaty -gnatwa -gnatg -fstack-check uper_wire_fixed.adb \
                && rm uper_wire_fixed.o uper_wire_fixed.ali)
            echo "uper-wire 007 (Ada) $mode package builds with -gnatwae"
        fi
        cp "$root/test-cases/uper-wire/007_wire_test.adb" "$out/wire_test.adb"
        if [ "$gnata" = -gnatp ]; then
            (cd "$out" && gnatmake -q -gnat2012 -gnatp -g wire_test.adb -cargs -fsanitize=address \
                -largs -fsanitize=address && if [ "$(ulimit -s)" = unlimited ]; then ulimit -s 524288; fi && ./wire_test)
        else
            (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
        fi
        if [ "$gnata" = -gnata ]; then
            (cd "$out" && ./wire_test --exact-size)
        fi
        echo "uper-wire 007 (Ada) $mode $gnata OK"
    done
done

# Ranges and sizes given with MIN / MAX against a range of the parent (Issue 173): MIN / MAX take the parent's bound.
# Before, n..MAX on lo..hi (n <= lo) gave a semi-constrained INTEGER (the reference chain U1 ::= U0 (0..255) with
# U0 ::= INTEGER (0..MAX): 72 bits) or "infinite size", and MIN..m on lo..hi gave m..hi (the C encoders of the values
# below m wrote past the buffer, the Ada subtypes excluded them). Valid values byte-exact (= pycrate), REQUIRED_BITS
# pinned, rejected rows with the type's error code and bit position (C = Ada), the ACN scaled-integer REAL of such a
# range; legacy and --acn-v2; C with -DNDEBUG and ASan / UBSan into buffers of exactly REQUIRED_BYTES, Ada plain and
# with -gnata.
for mode in "" "--acn-v2"; do
    out=$work/uper008$mode
    mkdir "$out"
    run_compiler -c -uPER -ACN -equal $mode -o "$out" "$root/test-cases/uper-wire/008.asn1" \
        "$root/test-cases/uper-wire/008.acn"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -DNDEBUG -fsanitize=address,undefined \
        -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/uper-wire/008_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "uper-wire 008 $mode OK"
    for gnata in "" "-gnata"; do
        out=$work/uper008ada$mode$gnata
        mkdir "$out"
        run_compiler -Ada -uPER -ACN -equal $mode -o "$out" "$root/test-cases/uper-wire/008.asn1" \
            "$root/test-cases/uper-wire/008.acn"
        cp "$root/test-cases/uper-wire/008_wire_test.adb" "$out/wire_test.adb"
        (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
        echo "uper-wire 008 (Ada) $mode $gnata OK"
    done
done
}

part_uper_009() {
# Serially applied constraints with an extension marker (Issue 184; X.680 46.8 / G.4.2.3, X.691 9.3.18): the PER root
# is the intersection of the roots of all serial constraints, the type is extensible only if the last constraint is.
# Before, an extensible base narrowed where used (B10E ::= INTEGER (0..10, ...); N5 ::= B10E (MIN..5)) kept the
# extension bit; an extensible last constraint after another one (INTEGER (0..10) (MIN..5, ...)) encoded an
# unconstrained number past the buffer (C) and did not compile (Ada); SIZE(1..6, ...) (SIZE(MIN..2)) was "infinite size".
# Valid values byte-exact (the X.691 model; strings = pycrate), uPER and the default ACN encoding, REQUIRED_BITS pinned,
# rejected rows with the code and bit position (C = Ada), the encoder failure of an unsigned addition above the signed
# maximum; legacy and --acn-v2; C with -DNDEBUG and ASan / UBSan into buffers of exactly REQUIRED_BYTES, also at
# -wordSize 4 (without the WS8-ONLY lines); Ada plain, -gnata, -gnatp with ASan, and the msp430 package (-wordSize 4)
# under -gnatwa -gnatwe.
for mode in "" "--acn-v2"; do
    for ws in 8 4; do
        out=$work/uper009$mode-ws$ws
        mkdir -p "$out/in"
        grep -v WS8-ONLY "$root/test-cases/uper-wire/009.asn1" > "$out/in/009.asn1"
        if [ $ws = 8 ]; then
            cp "$root/test-cases/uper-wire/009.asn1" "$out/in/009.asn1"
        fi
        run_compiler -c -uPER -ACN -equal $mode -wordSize $ws -fpWordSize $ws -o "$out" "$out/in/009.asn1" \
            "$root/test-cases/uper-wire/009.acn"
        cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -DNDEBUG -fsanitize=address,undefined \
            -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/uper-wire/009_wire_test.c" \
            -o "$out/wire_test"
        "$out/wire_test"
        echo "uper-wire 009 $mode ws$ws OK"
    done
    for gnata in "" "-gnata" "-gnatp"; do
        out=$work/uper009ada$mode$gnata
        mkdir "$out"
        run_compiler -Ada -uPER -ACN -equal $mode -o "$out" "$root/test-cases/uper-wire/009.asn1" \
            "$root/test-cases/uper-wire/009.acn"
        cp "$root/test-cases/uper-wire/009_wire_test.adb" "$out/wire_test.adb"
        if [ "$gnata" = -gnatp ]; then
            (cd "$out" && gnatmake -q -gnat2012 -gnatp -g wire_test.adb -cargs -fsanitize=address \
                -largs -fsanitize=address && if [ "$(ulimit -s)" = unlimited ]; then ulimit -s 524288; fi && ./wire_test)
        else
            (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
        fi
        if [ "$gnata" = "" ]; then
            mkdir "$out/w"
            (cd "$out/w" && gcc -c -gnat2012 -gnatwa -gnatwe -I.. ../uper_wire_ext.adb)
        fi
        echo "uper-wire 009 (Ada) $mode $gnata OK"
    done
    # the automatic tests (-atc) of the 009 types in C and Ada (without WBIG, whose valid 2^64 - 1 cannot be encoded):
    # the constraint-violation values of a referenced INTEGER must fit the site's Ada subtype, also through an alias
    # (A12 ::= AL (MIN..5), AL ::= B10E: before, -1 raised Constraint_Error in the Ada test program)
    for lang in c Ada; do
        out=$work/uper009atc-$lang$mode
        mkdir -p "$out/in"
        grep -vE 'WS8-ONLY|NO-ATC' "$root/test-cases/uper-wire/009.asn1" > "$out/in/009.asn1"
        run_compiler -$lang -uPER -ACN -equal -atc $mode -o "$out" "$out/in/009.asn1" "$root/test-cases/uper-wire/009.acn"
        if [ $lang = c ]; then
            (cd "$out" && make -s > make.log 2>&1 && ./mainprogram > run.log 2>&1) || { tail -n 20 "$out/make.log" "$out/run.log"; exit 1; }
        else
            (cd "$out" && make -s > make.log 2>&1 && ./obj_x86/debug/mainprogram > run.log 2>&1) || { tail -n 20 "$out/make.log" "$out/run.log"; exit 1; }
        fi
        echo "uper-wire 009 -atc ($lang) $mode OK"
    done
    out=$work/uper009ada$mode-msp430
    mkdir -p "$out/in"
    grep -v WS8-ONLY "$root/test-cases/uper-wire/009.asn1" > "$out/in/009.asn1"
    run_compiler -Ada -uPER -ACN -equal $mode -t msp430 -wordSize 4 -fpWordSize 4 -o "$out" "$out/in/009.asn1" \
        "$root/test-cases/uper-wire/009.acn"
    (cd "$out" && gcc -c -gnat2012 -gnatwa -gnatwe -Iasn1rtl -Isrc -Iboards/msp430 src/uper_wire_ext.adb)
    echo "uper-wire 009 (Ada msp430) $mode OK"
done
}

part_uper_010_012() {
# Init values of SEQUENCEs whose constraints combine WITH COMPONENTS by union / intersection (Issue 247, cycle i246b):
# every type's init is accepted by its validator, C without and with -ig (T_Initialize copies T_constant) with ASan /
# UBSan, Ada with -gnata. No -atc: the automatic test values ignore unions of WITH COMPONENTS.
for ig in "" "-ig"; do
    out=$work/uper010$ig
    mkdir "$out"
    run_compiler -c $ig -uPER -ACN -equal -o "$out" "$root/test-cases/uper-wire/010.asn1"
    def=
    [ "$ig" = -ig ] && def=-DUNION_INIT_IG
    cc -std=c11 -pedantic-errors $def -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/uper-wire/010_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "uper-wire 010 $ig OK"
done
out=$work/uper010ada
mkdir "$out"
run_compiler -Ada -uPER -ACN -equal -o "$out" "$root/test-cases/uper-wire/010.asn1"
cp "$root/test-cases/uper-wire/010_wire_test.adb" "$out/wire_test.adb"
(cd "$out" && gnatmake -q -gnat2012 -gnata wire_test.adb && ./wire_test)
echo "uper-wire 010 (Ada) OK"

# Init values of primitive types whose master candidates are all rejected (Issue 256, cycle i256): every type's init
# is accepted by its validator and pinned; C without / with -ig and with -fpWordSize 4 (float storage, Issue 244), with
# ASan / UBSan; Ada with -gnata on the x86 and msp430 boards (msp430 built natively: Asn1Real is Float there).
for fp in "" "-fpWordSize 4" "-wordSize 4 -fpWordSize 4"; do
    for ig in "" "-ig"; do
        out=$work/uper011$ig$(echo "$fp" | tr -d ' ')
        mkdir "$out"
        run_compiler -c $ig $fp -uPER -ACN -equal -o "$out" "$root/test-cases/uper-wire/011.asn1"
        # -Wno-type-limits: the validator of JCut compares an unsigned value with a negative literal (q/issues.md
        # Issue 263, master too), which -wordSize 4 reports as "comparison is always true"
        cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -Wno-type-limits -fsanitize=address,undefined -fno-sanitize-recover=undefined \
            -I "$out" "$out"/*.c "$root/test-cases/uper-wire/011_wire_test.c" -o "$out/wire_test" -lm
        "$out/wire_test"
        echo "uper-wire 011 $ig $fp OK"
    done
done
for board in x86 msp430; do
    out=$work/uper011ada$board
    mkdir "$out"
    if [ $board = x86 ]; then
        run_compiler -Ada -uPER -ACN -equal -o "$out" "$root/test-cases/uper-wire/011.asn1"
        incs=
    else
        run_compiler -Ada -uPER -ACN -equal -t msp430 -wordSize 4 -fpWordSize 4 -o "$out" "$root/test-cases/uper-wire/011.asn1"
        incs="-Isrc -Iasn1rtl -Iboards/msp430"
    fi
    cp "$root/test-cases/uper-wire/011_wire_test.adb" "$out/wire_test.adb"
    (cd "$out" && gnatmake -q -gnat2012 -gnata $incs wire_test.adb && ./wire_test)
    echo "uper-wire 011 (Ada $board) OK"
done
# -t allboards: one value per type valid on every board (x86 Long_Float and stm32 Float checks); board pins off
out=$work/uper011adaall
mkdir "$out"
run_compiler -Ada -uPER -ACN -equal -t allboards -o "$out/gen" "$root/test-cases/uper-wire/011.asn1"
for board in x86 stm32; do
    cp -r "$out/gen" "$out/$board"
    cp "$root/test-cases/uper-wire/011_wire_test.adb" "$out/$board/wire_test.adb"
    (cd "$out/$board" && gnatmake -q -gnat2012 -gnata -Isrc -Iasn1rtl -Iboards/$board wire_test.adb && ./wire_test --allboards)
    echo "uper-wire 011 (Ada -t allboards, $board) OK"
done

# Types with no value are front-end errors (Issue 272, cycle i268a: 00-ExpectToFail/010-027). The types of 015.asn1
# have values (a pushed constraint that empties an OPTIONAL component, another CHOICE alternative or the element of a
# SEQUENCE OF that admits 0 elements; values only the next doubles or two characters reach) or the check cannot decide
# (adjacent doubles, infinities / NaN passing the comparisons, Float rounding, Issue 263): they must still generate, C
# and Ada, legacy and --acn-v2 (generation only).
for lang in -c -Ada; do
    for mode in "" --acn-v2; do
        out=$work/uper015$lang$mode
        mkdir "$out"
        run_compiler $lang -uPER -ACN $mode -o "$out" "$root/test-cases/uper-wire/015.asn1"
        echo "uper-wire 015 $lang $mode: generates OK"
    done
done

# -slim (round 3 of i256): the typedef follows the ACN IEEE 754 encoding (012.acn), init values are judged as it stores
# them; a string candidate without a C trigraph. C -slim without / with -ig and with -wordSize 4; Ada -slim x86 with
# -gnata, msp430 generation only. 012_ada.asn1 (PLUS-INFINITY constraints; neither C nor Ada compiles them, master too): the Ada
# generation must not fail on a Float board and keeps master's values.
for cfg in "" "-ig" "-wordSize 4"; do
    out=$work/uper012$(echo "$cfg" | tr -d ' ')
    mkdir "$out"
    run_compiler -c -slim $cfg -uPER -ACN -equal -o "$out" "$root/test-cases/uper-wire/012.asn1" \
        "$root/test-cases/uper-wire/012.acn"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/uper-wire/012_wire_test.c" -o "$out/wire_test" -lm
    "$out/wire_test"
    echo "uper-wire 012 -slim $cfg OK"
done
out=$work/uper012ada
mkdir "$out"
run_compiler -Ada -slim -uPER -ACN -equal -o "$out" "$root/test-cases/uper-wire/012.asn1" "$root/test-cases/uper-wire/012.acn"
cp "$root/test-cases/uper-wire/012_wire_test.adb" "$out/wire_test.adb"
(cd "$out" && gnatmake -q -gnat2012 -gnata wire_test.adb && ./wire_test)
echo "uper-wire 012 (Ada -slim x86) OK"
# msp430 / stm32: generation only (an IEEE754-64 REAL under -slim does not compile on msp430, master too); with -slim a
# REAL keeps master's value (scope cut after round 3 of i256: the Float boards print Box.rv as the board's Asn1Real)
for board in msp430 stm32; do
    out=$work/uper012ada$board
    mkdir "$out"
    wflags=; [ $board = msp430 ] && wflags="-wordSize 4"
    run_compiler -Ada -slim -t $board $wflags -uPER -ACN -equal -o "$out" "$root/test-cases/uper-wire/012.asn1" \
        "$root/test-cases/uper-wire/012.acn"
    spec=$(find "$out" -name slim_init.ads)
    grep -A1 "function RS64_Init " "$spec" | grep -q "(0.0000000000000000000E+000);"
    grep -A1 "function RS32Top_Init " "$spec" | grep -q "(0.0000000000000000000E+000);"
    grep -A1 "function RS32_Init " "$spec" | grep -q "(6.9999999999999995559E-001);"
    grep -A1 "function Box_Init " "$spec" | grep -q "((rv => 0.0000000000000000000E+000));"
echo "uper-wire 012 (Ada -slim $board generation) OK"
done
out=$work/uper012inf
mkdir "$out"
run_compiler -Ada -t msp430 -wordSize 4 -fpWordSize 4 -uPER -equal -o "$out" "$root/test-cases/uper-wire/012_ada.asn1"
spec=$(find "$out" -name slim_inf.ads)
grep -A1 "function RInf_Init " "$spec" | grep -q "(0.0000000000000000000E+000);"
grep -A1 "function RInf2_Init " "$spec" | grep -q "(1.0000000000000000000E+000);"
echo "uper-wire 012 PLUS-INFINITY (Ada msp430 generation) OK"
}

part_uper_013_016() {
# The -atc test of every type assignment's init value (cycle 15l, test_case_init_*: T_Initialize / T_Init, then
# T_IsConstraintValid must accept the value with error code 0). 013.asn1 holds 14 type assignments in two modules; each
# run must pass exactly 14 init tests (C and Ada alike): C without -ig (T_Initialize statements) and with -ig
# (T_Initialize copies T_constant), Ada plain and with -gnata (as --ada-assertions); -ACN only (Par takes an
# ACN parameter: no encoding of it is tested, so the Ada test also calls its children's init functions), legacy and
# --acn-v2, and once without any encoding flag. Then one mutant per init text of Vs (a value set, so its validator can
# fail): the C T_Initialize statement, the C -ig T_constant and the Ada T_Init expression set to 5; each mutant must be a
# real change (cmp), still build, make the run fail, and print the failure line naming validator, init function and
# error code.
# Cycle 15y: the same runs pin the tests *equal_same_* (T_Equal TRUE both ways for one automatic test value written
# twice, type assignments without a tested encoding only) by the set of their types: Par with -ACN, the 14 type
# assignments without an encoding flag; each test passes exactly once, none fails (013 has no BIT STRING, so no
# partial-last-byte mutant);
# two Equal mutants (without an encoding flag) that only those tests kill: C Par_d_Equal comparing all 10 bytes instead
# of nCount (killed by the fill: C writes 0xA5 / 0x5A into the two objects before each value) and Ada Par_d_Equal
# requiring different lengths.
init013_types=14
init013_run() {
    # init013_run OUT LANG: build the generated -atc project and run it (log: OUT/run.log); a build failure stops the
    # script, the return value is the run's
    if ! (cd "$1" && make -s GNAT_STYLE=-gnatg > make.log 2>&1); then
        echo "uper-wire 013: build failed in $1"
        tail -n 20 "$1/make.log"
        exit 1
    fi
    if [ "$2" = c ]; then
        (cd "$1" && ./mainprogram > run.log 2>&1)
    else
        (cd "$1" && ./obj_x86/debug/mainprogram > run.log 2>&1)
    fi
}
init013_check() {
    # init013_check OUT LANG: the run passes and passed one init test per type assignment, none failed
    if ! init013_run "$1" "$2"; then
        echo "uper-wire 013: run failed in $1"
        grep -A2 "failed" "$1/run.log" | head -n 20
        exit 1
    fi
    n=$(grep -c "test_case_init_[0-9]*' succeeded" "$1/run.log" || true)
    if [ "$n" != "$init013_types" ]; then
        echo "uper-wire 013: $n passing init tests in $1, expected $init013_types"
        exit 1
    fi
    if grep -q "test_case_init_[0-9]*' failed" "$1/run.log"; then
        echo "uper-wire 013: a failing init test in $1"
        exit 1
    fi
}
equal013_check() {
    # equal013_check OUT TYPE...: the generated *equal_same_* tests are exactly one per TYPE (the type named by the
    # first value's comment of each test, C "/* T: automatic test value 1 written twice */", Ada "--  T: ..."), and
    # each defined test passed once in the run (init013_check), none failed
    eqdir=$1
    shift
    want=$(printf '%s\n' "$@" | sort)
    got=$(cat "$eqdir"/test_case_*.c "$eqdir"/test_case_*.adb 2>/dev/null \
        | sed -n -e 's/^ *\/\* \([A-Za-z0-9-]*\): automatic test value 1 written twice \*\/$/\1/p' \
            -e 's/^ *--  \([A-Za-z0-9-]*\): automatic test value 1 written twice$/\1/p' | sort)
    if [ "$got" != "$want" ]; then
        echo "uper-wire 013: equal_same tests in $eqdir are for the types:" $got "expected:" $want
        exit 1
    fi
    fns=$(cat "$eqdir"/test_case_*.c "$eqdir"/test_case_*.adb 2>/dev/null \
        | sed -n 's/^\(void\|procedure\) \([a-z_]*equal_same_[0-9]*\)[ (].*/\2/p')
    if [ "$(echo "$fns" | grep -c .)" != "$#" ]; then
        echo "uper-wire 013: $(echo "$fns" | grep -c .) equal_same test functions in $eqdir, expected $#"
        exit 1
    fi
    for fn in $fns; do
        if [ "$(grep -c "$fn' succeeded" "$eqdir/run.log")" != 1 ]; then
            echo "uper-wire 013: $fn did not pass exactly once in $eqdir"
            exit 1
        fi
    done
    if grep -q "equal_same_[0-9]*' failed" "$eqdir/run.log"; then
        echo "uper-wire 013: a failing equal_same test in $eqdir"
        exit 1
    fi
}
init013_gnata() {
    # -gnata after the switches of the default gprbuild call of the generated Makefile (--ada-assertions)
    cp "$1/Makefile" "$1/Makefile.orig"
    sed "s/^\(${tab}gprbuild .* -gnatwa\)\$/\1 -gnata/" "$1/Makefile.orig" > "$1/Makefile"
    if cmp -s "$1/Makefile.orig" "$1/Makefile"; then
        echo "uper-wire 013: -gnata not added to $1/Makefile"
        exit 1
    fi
}
init013_mutant() {
    # init013_mutant OUT LANG FILE SED-EXPRESSION EXPECTED-LINE
    cp "$1/$3" "$1/$3.orig"
    sed "$4" "$1/$3.orig" > "$1/$3"
    if cmp -s "$1/$3.orig" "$1/$3"; then
        echo "uper-wire 013: the mutant did not change $1/$3"
        exit 1
    fi
    if [ "$2" = c ]; then (cd "$1" && make -s clean > /dev/null 2>&1); fi
    if init013_run "$1" "$2"; then
        echo "uper-wire 013: the mutant of $3 in $1 survived"
        exit 1
    fi
    if ! grep -qF "$5" "$1/run.log"; then
        echo "uper-wire 013: the mutant run of $1 does not print: $5"
        grep -A2 "failed" "$1/run.log" | head -n 20
        exit 1
    fi
    cp "$1/$3.orig" "$1/$3"
}
for mode in "" "--acn-v2"; do
    for cfg in c c-ig Ada Ada-gnata; do
        out=$work/uper013$mode-$cfg
        mkdir "$out"
        lang=${cfg%%-*}
        ig=; [ $cfg = c-ig ] && ig=-ig
        run_compiler -$lang $ig -ACN -equal -atc $mode -o "$out" "$root/test-cases/uper-wire/013.asn1" \
            "$root/test-cases/uper-wire/013.acn"
        [ $cfg = Ada-gnata ] && init013_gnata "$out"
        init013_check "$out" $lang
        equal013_check "$out" Par
        echo "uper-wire 013 init tests ($cfg) $mode OK"
    done
done
for lang in c Ada; do
    out=$work/uper013-noenc-$lang
    mkdir "$out"
    run_compiler -$lang -equal -atc -o "$out" "$root/test-cases/uper-wire/013.asn1"
    init013_check "$out" $lang
    equal013_check "$out" Pos Vs Name Ch Flags ChAbs Oct List Rec RecP Par RecA Seq3 Outer
    echo "uper-wire 013 init tests ($lang, no encoding flag) OK"
done
# the error code of Vs (ERR_VS) as generated, C and Ada
errc=$(sed -n 's/^#define ERR_VS[[:space:]]*\([0-9][0-9]*\).*/\1/p' "$work/uper013-c/013.h")
erra=$(sed -n 's/^ERR_VS:constant Integer := \([0-9][0-9]*\);.*/\1/p' "$work/uper013-Ada/init_wire_a.ads")
if [ -z "$errc" ] || [ -z "$erra" ]; then
    echo "uper-wire 013: ERR_VS not found"
    exit 1
fi
init013_mutant "$work/uper013-c" c 013.c "/^void Vs_Initialize(Vs\\* pVal)\$/,/^}/ s/^\\(${tab}(\\*(pVal)) = \\)3UL;\$/\\15UL;/" \
    "failed: Vs_IsConstraintValid rejected the value of Vs_Initialize (returned FALSE, error code $errc)."
init013_mutant "$work/uper013-c-ig" c 013.h 's/^#define Vs_constant 3UL$/#define Vs_constant 5UL/' \
    "failed: Vs_IsConstraintValid rejected the value of Vs_Initialize (returned FALSE, error code $errc)."
init013_mutant "$work/uper013-Ada" Ada init_wire_a.ads '/^function Vs_Init  return Vs is$/{n;s/^(3);$/(5);/;}' \
    "failed: INIT_WIRE_A.Vs_IsConstraintValid rejected the value of INIT_WIRE_A.Vs_Init (returned FALSE, error code $erra)."
# C only: an init that leaves a member unwritten which the validator ignores (Flags.on, a BOOLEAN): the test fills a
# second object with 0x5A, initialises both and requires Equal (an Ada T_Init returns a complete aggregate; with -ig
# T_Initialize copies a complete static constant, where an omitted designated member is 0, so the mutant exists only for
# the T_Initialize statements)
init013_mutant "$work/uper013-c" c 013.c "/^void Flags_Initialize(Flags\\* pVal)\$/,/^}/ { /^${tab}pVal->on = FALSE;\$/d; }" \
    "failed: the value of Flags_Initialize depends on the memory it starts from (Flags_Equal returned FALSE for objects filled with 0xA5 and 0x5A)."
echo "uper-wire 013 init-test mutants (C, C -ig, Ada; C unwritten BOOLEAN) killed OK"
# Cycle 15y: Equal mutants of Par_d (Par's OCTET STRING) that only the equal_same tests kill, in the runs without an
# encoding flag (no round trip calls an Equal there; with -ACN the round trips of Outer, which holds a Par, kill them
# too): C compares the bytes beyond nCount (killed by the fill: the two objects get 0xA5 / 0x5A before each value; the
# C init test survives, Par_d_Initialize writes all 10 bytes), Ada returns False for equal lengths (the 14a Equal
# variants expect False and survive both)
init013_mutant "$work/uper013-noenc-c" c 013.c "/^flag Par_d_Equal(/,/^}/ s/^\\(${tab}return (pVal1->nCount == pVal2->nCount) \\&\\& (memcmp(pVal1->arr, pVal2->arr, \\)pVal1->nCount) ==0);\$/\\110) ==0);/" \
    "failed: Par_Equal returned FALSE for the same value written twice"
init013_mutant "$work/uper013-noenc-Ada" Ada init_wire.adb "/^function Par_d_Equal /,/^end Par_d_Equal;\$/ s/^\\(${tab}return val1\\.Length \\)= val2\\.Length and then /\\1\\/= val2.Length and then /" \
    "failed: Par_Equal returned False for the same value written twice."
echo "uper-wire 013 equal_same mutants (C bytes beyond nCount, Ada equal lengths) killed OK"

# Issue 369: generation without any encoding flag. The validator of a value-set OCTET / BIT STRING calls the C
# encoding RTL (OctetString_equal / BitString_equal) and the alphabet check of a FROM constraint the Ada one
# (adaasn1rtl.encoding.stringContainsChar); without a flag no body included / with-ed that unit and it was not written,
# so the output did not compile. 016.asn1 (types that call it), 016_use.asn1 (calls at reference sites of imported types
# and at an inline string) and 016_plain.asn1 (only refers to the imported types) are generated together: C without /
# with -ig, Ada plain, with -gnata and with -sm (streaming mode: without a flag the unit must not need the user's
# user_code package), with -equal -atc (build, run, pinned test count), and plain (no -equal, no -atc: the generated
# files compile). Every leg checks that the calls are still generated (else the test would pass without seeing the
# shapes), that the include / with is in the calling bodies only and that the unit's files are written; the C legs also
# that VsProject.vcxproj lists asn1crt_encoding.c / .h and that its source list links; the no-flag outputs of 013 (no
# such call) must hold neither the include / with nor the files, nor list them in VsProject.vcxproj.
u016=$root/test-cases/uper-wire
noenc016_fail() {
    echo "uper-wire 016: $*"
    exit 1
}
noenc016_shape() {
    # noenc016_shape OUT LANG
    if [ "$2" = c ]; then
        for f in 016.c 016_use.c; do
            if ! grep -q 'OctetString_equal(' "$1/$f" || ! grep -q 'BitString_equal(' "$1/$f"; then
                noenc016_fail "$1/$f no longer calls OctetString_equal / BitString_equal: the test does not see its shapes"
            fi
            grep -qx '#include "asn1crt_encoding.h"' "$1/$f" || noenc016_fail "$1/$f does not include asn1crt_encoding.h"
        done
        if grep -q 'asn1crt_encoding' "$1/016_plain.c"; then
            noenc016_fail "$1/016_plain.c includes asn1crt_encoding.h without calling it"
        fi
        for f in asn1crt_encoding.c asn1crt_encoding.h; do
            [ -f "$1/$f" ] || noenc016_fail "$1/$f not written"
        done
    else
        for f in noenc_rtl.adb noenc_use.adb; do
            if ! grep -q 'adaasn1rtl\.encoding\.stringContainsChar' "$1/$f"; then
                noenc016_fail "$1/$f no longer calls adaasn1rtl.encoding.stringContainsChar: the test does not see its shapes"
            fi
            grep -qx 'with adaasn1rtl\.encoding;' "$1/$f" || noenc016_fail "$1/$f does not with adaasn1rtl.encoding"
        done
        if grep -q 'adaasn1rtl\.encoding' "$1/noenc_plain.adb"; then
            noenc016_fail "$1/noenc_plain.adb with-s adaasn1rtl.encoding without calling it"
        fi
        for f in adaasn1rtl-encoding.ads adaasn1rtl-encoding.adb; do
            [ -f "$1/$f" ] || noenc016_fail "$1/$f not written"
        done
    fi
}
for cfg in c c-ig Ada Ada-gnata Ada-sm; do
    out=$work/noenc016-$cfg
    mkdir "$out"
    lang=${cfg%%-*}
    ig=; [ $cfg = c-ig ] && ig=-ig
    sm=; [ $cfg = Ada-sm ] && sm=-sm
    run_compiler -$lang $ig $sm -equal -atc -o "$out" "$u016/016.asn1" "$u016/016_use.asn1" "$u016/016_plain.asn1"
    [ $cfg = Ada-gnata ] && init013_gnata "$out"
    noenc016_shape "$out" $lang
    if [ $cfg = Ada-sm ] && grep -q '^ *with user_code;' "$out/adaasn1rtl-encoding.adb"; then
        noenc016_fail "$out/adaasn1rtl-encoding.adb needs user_code without an encoding flag"
    fi
    if [ $lang = c ]; then
        for f in asn1crt_encoding.c asn1crt_encoding.h; do
            grep -q "Include=\"$f\"" "$out/VsProject.vcxproj" || noenc016_fail "$out/VsProject.vcxproj does not list $f"
        done
        vssrc=$(sed -n 's/.*<ClCompile Include="\([^"]*\)" \/>.*/\1/p' "$out/VsProject.vcxproj")
        # shellcheck disable=SC2086
        (cd "$out" && cc -std=c11 -o vsproject_link $vssrc -lm > vslink.log 2>&1) \
            || { cat "$out/vslink.log"; noenc016_fail "the source list of $out/VsProject.vcxproj does not link"; }
    fi
    if ! (cd "$out" && make -s > make.log 2>&1); then
        tail -n 20 "$out/make.log"
        noenc016_fail "build failed in $out"
    fi
    if [ $lang = c ]; then
        # cycle g100-3a: + 3 C tests (tc__constraint_char_* of Chars and Use.s, tc__equal_bits_* of BitV)
        prog=./mainprogram; tests=65
    else
        prog=./obj_x86/debug/mainprogram; tests=52
    fi
    if ! (cd "$out" && $prog > run.log 2>&1); then
        grep -A2 "failed" "$out/run.log" | head -n 20
        noenc016_fail "run failed in $out"
    fi
    grep -q "^ *All test cases ($tests) run successfully" "$out/run.log" \
        || noenc016_fail "$out: not all $tests test cases ran successfully"
    echo "uper-wire 016 no encoding flag ($cfg, -equal -atc) OK"
done
for lang in c Ada; do
    out=$work/noenc016-plain-$lang
    mkdir "$out"
    run_compiler -$lang -o "$out" "$u016/016.asn1" "$u016/016_use.asn1" "$u016/016_plain.asn1"
    noenc016_shape "$out" $lang
    if [ $lang = c ]; then
        (cd "$out" && cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -c ./*.c) || noenc016_fail "$out does not compile"
    else
        (cd "$out" && gnatmake -q -c -gnat2012 -gnatwae noenc_rtl.adb noenc_use.adb noenc_plain.adb) \
            || noenc016_fail "$out does not compile"
    fi
    echo "uper-wire 016 no encoding flag ($lang, plain) compiles OK"
done
n013c=$work/uper013-noenc-c
n013a=$work/uper013-noenc-Ada
for f in "$n013c/013.c" "$n013c/VsProject.vcxproj" "$n013a/init_wire.adb" "$n013a/init_wire_a.adb"; do
    [ -f "$f" ] || noenc016_fail "$f not found (013 no-flag output)"
done
if grep -q 'asn1crt_encoding' "$n013c/013.c" "$n013c/VsProject.vcxproj" \
    || grep -q 'with adaasn1rtl\.encoding;' "$n013a/init_wire.adb" "$n013a/init_wire_a.adb"; then
    noenc016_fail "a 013 no-flag body or VsProject.vcxproj names the encoding RTL without calling it"
fi
for f in "$n013c/asn1crt_encoding.c" "$n013c/asn1crt_encoding.h" "$n013a/adaasn1rtl-encoding.ads" \
    "$n013a/adaasn1rtl-encoding.adb"; do
    [ ! -e "$f" ] || noenc016_fail "$f written although no generated code calls it"
done
echo "uper-wire 016 no encoding flag: no encoding RTL in the 013 output (C, Ada) OK"
}

part_uper_017_021() {
# uPER ENUMERATED (Issues 461 / 462, 017.asn1): every item is written as its enumeration index (X.691 13.1, the position
# after sorting the items by value, over every item of the type; bytes = asn1tools 0.169). Before, the switch codecs
# wrote the declaration position, and with -eee the values array of a constrained new type held only its valid items
# while its count and the index bound counted every item (the index counted the valid items only). Every index of the
# constrained types decoded, the excluded items rejected by encoder and decoder with the code of the type that excludes
# them and the position. C without and with -eee 1 (the same rows: -eee writes the same numbers) under ASan / UBSan,
# Ada without and with -gnata, Python with the flags of the CI Python legs (no -ig).
for eee in plain eee; do
    eeeFlag=
    [ "$eee" = eee ] && eeeFlag="-eee 1"
    out=$work/uper017$eee
    mkdir "$out"
    # shellcheck disable=SC2086
    run_compiler -c -uPER -equal $eeeFlag -o "$out" "$root/test-cases/uper-wire/017.asn1"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/uper-wire/017_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "uper-wire 017 $eee OK"
done
for gnata in "" "-gnata"; do
    out=$work/uper017ada$gnata
    mkdir "$out"
    run_compiler -Ada -uPER -equal -o "$out" "$root/test-cases/uper-wire/017.asn1"
    cp "$root/test-cases/uper-wire/017_wire_test.adb" "$out/wire_test.adb"
    # shellcheck disable=SC2086
    (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test >wire.out) \
        || { grep FAILED "$out/wire.out" | head -20; exit 1; }
    echo "uper-wire 017 (Ada) $gnata OK"
done
out=$work/uper017python
mkdir "$out"
run_compiler -python -uPER -ACN -typePrefix ASN1SCC_ -renamePolicy 3 -fp AUTO -equal -o "$out" \
    "$root/test-cases/uper-wire/017.asn1"
python3 -I "$root/test-cases/uper-wire/017_wire_test.py" "$out"
echo "uper-wire 017 (Python) OK"

# uPER, two modules with the same value name / named number / type name (Issue 487, cycle fe1, 018.asn1 + 018b.asn1): with
# the default -renamePolicy of C (1; the test runners pass 3) the compiler did not terminate, with 0 / 3 the C did not link.
# Also an extensible range given by a parameter (the compiler overflowed its stack; not in the corpus: its -x fails for
# it). Python with -renamePolicy 1 / 2: the items of its enumerations are never renamed, so an item with the name of a
# value is an error (it did not terminate either). Every run of the compiler has a time limit.
for policy in default 0 2 3; do
    policyFlag=
    [ "$policy" = default ] || policyFlag="-renamePolicy $policy"
    out=$work/uper018$policy
    mkdir "$out"
    # shellcheck disable=SC2086
    run_compiler_60s -c -uPER $policyFlag -o "$out" "$root/test-cases/uper-wire/018.asn1" \
        "$root/test-cases/uper-wire/018b.asn1" || { echo "uper-wire 018 -renamePolicy $policy FAILED: compiler"; exit 1; }
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/uper-wire/018_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "uper-wire 018 -renamePolicy $policy OK"
done
for gnata in "" "-gnata"; do
    out=$work/uper018ada$gnata
    mkdir "$out"
    # shellcheck disable=SC2086
    run_compiler_60s -Ada -uPER -renamePolicy 1 -o "$out" "$root/test-cases/uper-wire/018.asn1" \
        "$root/test-cases/uper-wire/018b.asn1" || { echo "uper-wire 018 (Ada) FAILED: compiler"; exit 1; }
    cp "$root/test-cases/uper-wire/018_wire_test.adb" "$out/wire_test.adb"
    # shellcheck disable=SC2086
    (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
    echo "uper-wire 018 (Ada) $gnata OK"
done
for policy in 1 2; do
    out=$work/uper018python$policy
    mkdir "$out"
    # shellcheck disable=SC2086
    run_compiler_60s -python -uPER -renamePolicy $policy -o "$out" "$root/test-cases/uper-wire/018.asn1" \
        "$root/test-cases/uper-wire/018b.asn1" >"$out/log" 2>&1 && rc=0 || rc=$?
    if [ $rc != 3 ] || ! grep -q "018b.asn1:8:24: error: The name 'lim' of this ENUMERATED item is not unique and -renamePolicy $policy cannot change it in the generated Python code" "$out/log"; then
        echo "uper-wire 018 (Python) -renamePolicy $policy FAILED: rc $rc"; head -5 "$out/log"; exit 1
    fi
    echo "uper-wire 018 (Python) -renamePolicy $policy OK"
done

# The XML export: only the names of the languages without modules get the prefix (a C run; the Ada package keeps `lim`).
out=$work/uper018xml
mkdir "$out"
cat >"$out/names.asn1" <<'EOF'
MA DEFINITIONS AUTOMATIC TAGS ::= BEGIN
    lim INTEGER ::= 3
    A ::= INTEGER (0..lim)
END
MB DEFINITIONS AUTOMATIC TAGS ::= BEGIN
    lim INTEGER ::= 7
    B ::= INTEGER (0..lim)
END
EOF
run_compiler_60s -c -uPER -x "$out/ast.xml" -o "$out" "$out/names.asn1"
for m in MA MB; do
    grep -q "<ValueAssignment Name=\"lim\" CName=\"${m}_lim\" ScalaName=\"${m}_lim\" AdaName=\"lim\"" "$out/ast.xml" \
        || { echo "uper-wire 018 FAILED: names in the XML export"; grep "<ValueAssignment" "$out/ast.xml"; exit 1; }
done
echo "uper-wire 018 (XML names) OK"
# A prefixed name that a CHOICE selector or a function of a type has gets the prefix again (the C did not compile); the names do not depend on the order
# of the modules when two prefixed names are equal (module NA, value b-x; module NA-b, value x).
out=$work/uper018sel
mkdir "$out" "$out/1" "$out/2"
cat >"$out/sel.asn1" <<'EOF'
MA DEFINITIONS AUTOMATIC TAGS ::= BEGIN
    x-PRESENT INTEGER ::= 1
    lim-Encode INTEGER ::= 1
    MA-lim ::= INTEGER (0..10)
    MA ::= CHOICE { x NULL, y BOOLEAN }
END
MB DEFINITIONS AUTOMATIC TAGS ::= BEGIN
    x-PRESENT INTEGER ::= 2
    lim-Encode INTEGER ::= 2
END
EOF
printf 'NA DEFINITIONS AUTOMATIC TAGS ::= BEGIN\n    b-x INTEGER ::= 1\nEND\n' >"$out/n1.asn1"
printf 'NA-b DEFINITIONS AUTOMATIC TAGS ::= BEGIN\n    x INTEGER ::= 2\nEND\n' >"$out/n2.asn1"
printf 'NZ DEFINITIONS AUTOMATIC TAGS ::= BEGIN\n    b-x INTEGER ::= 3\n    x INTEGER ::= 4\nEND\n' >"$out/n3.asn1"
run_compiler -c -uPER -renamePolicy 3 -o "$out" "$out/sel.asn1"
(cd "$out" && cc -std=c11 -Wall -Wextra -Werror -c sel.c) || { echo "uper-wire 018 FAILED: selector"; exit 1; }
run_compiler -c -uPER -o "$out/1" "$out/n1.asn1" "$out/n2.asn1" "$out/n3.asn1"
run_compiler -c -uPER -o "$out/2" "$out/n3.asn1" "$out/n2.asn1" "$out/n1.asn1"
for d in 1 2; do grep -h '^const' "$out/$d"/n?.c | sort >"$out/names$d"; done
[ "$(wc -l <"$out/names1")" -eq 4 ] && cmp "$out/names1" "$out/names2" \
    || { echo "uper-wire 018 FAILED: names depend on the module order"; cat "$out/names1" "$out/names2"; exit 1; }
echo "uper-wire 018 (selector, module order) OK"

# uPER, names in parameterised types (Issue 495, 019.asn1 + 019b.asn1): an argument belongs to the place where it is written, a
# name inside a parameterised type means its parameter first (X.683). Exactly these warnings where the encoding changed
# after 4.9.250.0, none for the types of module NEW-A, which were rejected before.
out=$work/uper019
mkdir "$out"
run_compiler_60s -c -uPER -o "$out" "$root/test-cases/uper-wire/019.asn1" "$root/test-cases/uper-wire/019b.asn1" 2>"$out/stderr.txt" \
    || { echo "uper-wire 019 FAILED: compiler"; cat "$out/stderr.txt"; exit 1; }
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
    -I "$out" "$out"/*.c "$root/test-cases/uper-wire/019_wire_test.c" -o "$out/wire_test"
"$out/wire_test"
sed "s#^.*/##" "$out/stderr.txt" | LC_ALL=C sort >"$out/warnings.txt"
cat >"$out/expected.txt" <<'EOF'
019.asn1:8:18: warning: The constraint of this type uses the name 'lim' of the place where it is written (X.683), not the parameter 'lim' (line 5) that asn1scc up to 4.9.250.0 took: the encoding can differ from messages of earlier versions. Rename the parameter to avoid this warning
019b.asn1:10:17: warning: 'n' means the parameter inside 'Wrap' (X.683), also where asn1scc up to 4.9.250.0 took the value 'n' of module 'ARGS-B': the encoding can differ from messages of earlier versions. Rename the parameter to avoid this warning
019b.asn1:10:37: warning: The constraint of this type uses the name 'n' of the place where it is written (X.683), not the parameter 'n' (line 10) that asn1scc up to 4.9.250.0 took: the encoding can differ from messages of earlier versions. Rename the parameter to avoid this warning
019b.asn1:11:17: warning: 'n' means the parameter inside 'Bits' (X.683), also where asn1scc up to 4.9.250.0 took the value 'n' of module 'ARGS-B': the encoding can differ from messages of earlier versions. Rename the parameter to avoid this warning
019b.asn1:12:16: warning: 'n' means the parameter inside 'Oid' (X.683), also where asn1scc up to 4.9.250.0 took the value 'n' of module 'ARGS-B': the encoding can differ from messages of earlier versions. Rename the parameter to avoid this warning
019b.asn1:14:8: warning: 'T' means the parameter inside 'Inl' (X.683), also where asn1scc up to 4.9.250.0 took the type 'T' of module 'ARGS-B': the encoding can differ from messages of earlier versions. Rename the parameter to avoid this warning
019b.asn1:15:33: warning: The constraint of the argument 'V' applies; asn1scc up to 4.9.250.0 ignored it because 'V' is a parameter: the encoding can differ from messages of earlier versions
019b.asn1:7:18: warning: 'n' means the parameter inside 'Outer' (X.683), also where asn1scc up to 4.9.250.0 took the value 'n' of module 'ARGS-B': the encoding can differ from messages of earlier versions. Rename the parameter to avoid this warning
019b.asn1:8:16: warning: 'n' means the parameter inside 'Itm' (X.683), also where asn1scc up to 4.9.250.0 took the value 'n' of module 'ARGS-B': the encoding can differ from messages of earlier versions. Rename the parameter to avoid this warning
EOF
diff "$out/expected.txt" "$out/warnings.txt" || { echo "uper-wire 019 FAILED: warnings"; exit 1; }
echo "uper-wire 019 OK"
for gnata in "" "-gnata"; do
    out=$work/uper019ada$gnata
    mkdir "$out"
    run_compiler_60s -Ada -uPER -renamePolicy 1 -o "$out" "$root/test-cases/uper-wire/019.asn1" \
        "$root/test-cases/uper-wire/019b.asn1" 2>/dev/null || { echo "uper-wire 019 (Ada) FAILED: compiler"; exit 1; }
    cp "$root/test-cases/uper-wire/019_wire_test.adb" "$out/wire_test.adb"
    # shellcheck disable=SC2086
    (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
    echo "uper-wire 019 (Ada) $gnata OK"
done
# an argument that does not fit where the value of the module stands (TRUE for the arc j): the check for the warning is silent
out=$work/uper019oid
mkdir "$out"
cat >"$out/oid.asn1" <<'EOF'
OID-A DEFINITIONS AUTOMATIC TAGS ::= BEGIN
    Oidc{BOOLEAN:j, V} ::= SEQUENCE { v V, b BOOLEAN (j) }
END
OID-B DEFINITIONS AUTOMATIC TAGS ::= BEGIN
IMPORTS Oidc FROM OID-A;
    j INTEGER ::= 5
    Go ::= Oidc{TRUE, OBJECT IDENTIFIER ({1 2 arc(j)})}
END
EOF
run_compiler_60s -c -uPER -o "$out" "$out/oid.asn1" 2>"$out/stderr.txt" && [ ! -s "$out/stderr.txt" ] \
    || { echo "uper-wire 019 FAILED: OBJECT IDENTIFIER in an argument"; cat "$out/stderr.txt"; exit 1; }
echo "uper-wire 019 (OBJECT IDENTIFIER) OK"

# uPER, a value name where an imported ENUMERATED type is expected (Issue 496, 020.asn1 + 020b.asn1): the value of the module that
# writes it, with one warning where the module of the type has a value (or a named number, Issue 551) of that name too.
out=$work/uper020
mkdir "$out"
run_compiler_60s -c -uPER -o "$out" "$root/test-cases/uper-wire/020.asn1" "$root/test-cases/uper-wire/020b.asn1" 2>"$out/stderr.txt" \
    || { echo "uper-wire 020 FAILED: compiler"; cat "$out/stderr.txt"; exit 1; }
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
    -I "$out" "$out"/*.c "$root/test-cases/uper-wire/020_wire_test.c" -o "$out/wire_test"
"$out/wire_test"
sed "s#^.*/##" "$out/stderr.txt" >"$out/warnings.txt"
cat >"$out/expected.txt" <<'EOF'
020.asn1:10:38: warning: 'm' is the value of module 'VALS-A' here; asn1scc up to 4.9.250.0 took the value 'm' of module 'VALS-B', which defines the ENUMERATED type: the encoding can differ from messages of earlier versions
020.asn1:16:38: warning: 'n' is the value of module 'VALS-A' here; asn1scc up to 4.9.250.0 took the value 'n' of module 'VALS-B', which defines the ENUMERATED type: the encoding can differ from messages of earlier versions
EOF
diff "$out/expected.txt" "$out/warnings.txt" || { echo "uper-wire 020 FAILED: warnings"; exit 1; }
echo "uper-wire 020 OK"
out=$work/uper020ada
mkdir "$out"
run_compiler_60s -Ada -uPER -renamePolicy 1 -o "$out" "$root/test-cases/uper-wire/020.asn1" \
    "$root/test-cases/uper-wire/020b.asn1" 2>/dev/null || { echo "uper-wire 020 (Ada) FAILED: compiler"; exit 1; }
cp "$root/test-cases/uper-wire/020_wire_test.adb" "$out/wire_test.adb"
(cd "$out" && gnatmake -q -gnat2012 -gnata wire_test.adb && ./wire_test)
echo "uper-wire 020 (Ada) OK"

# uPER, CONTAINING of a type parameter (Issue 509, 021.asn1): the OCTET STRING / BIT STRING stays in the instance, as in the
# hand-written type; one warning at each instance.
out=$work/uper021
mkdir "$out"
run_compiler_60s -c -uPER -equal -o "$out" "$root/test-cases/uper-wire/021.asn1" 2>"$out/stderr.txt" \
    || { echo "uper-wire 021 FAILED: compiler"; cat "$out/stderr.txt"; exit 1; }
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
    -I "$out" "$out"/*.c "$root/test-cases/uper-wire/021_wire_test.c" -o "$out/wire_test"
"$out/wire_test"
sed "s#^.*/##" "$out/stderr.txt" >"$out/warnings.txt"
cat >"$out/expected.txt" <<'EOF'
021.asn1:11:14: warning: This type is the contents of the OCTET STRING or BIT STRING in line 5 (CONTAINING), which asn1scc up to 4.9.252.0 left out, also in uPER: the encoding differs from messages of earlier versions
021.asn1:12:14: warning: This type is the contents of the OCTET STRING or BIT STRING in line 6 (CONTAINING), which asn1scc up to 4.9.252.0 left out, also in uPER: the encoding differs from messages of earlier versions
021.asn1:13:14: warning: This type is the contents of the OCTET STRING or BIT STRING in line 7 (CONTAINING), which asn1scc up to 4.9.252.0 left out, also in uPER: the encoding differs from messages of earlier versions
021.asn1:14:14: warning: This type is the contents of the OCTET STRING or BIT STRING in line 5 (CONTAINING), which asn1scc up to 4.9.252.0 left out, also in uPER: the encoding differs from messages of earlier versions
021.asn1:15:27: warning: This type is the contents of the OCTET STRING or BIT STRING in line 5 (CONTAINING), which asn1scc up to 4.9.252.0 left out, also in uPER: the encoding differs from messages of earlier versions
EOF
diff "$out/expected.txt" "$out/warnings.txt" || { echo "uper-wire 021 FAILED: warnings"; exit 1; }
out=$work/uper021ada
mkdir "$out"
run_compiler_60s -Ada -uPER -renamePolicy 1 -o "$out" "$root/test-cases/uper-wire/021.asn1" 2>/dev/null \
    || { echo "uper-wire 021 (Ada) FAILED: compiler"; exit 1; }
cp "$root/test-cases/uper-wire/021_wire_test.adb" "$out/wire_test.adb"
(cd "$out" && gnatmake -q -gnat2012 -gnata wire_test.adb && ./wire_test)
echo "uper-wire 021 OK"
}

part_uper_014() {
# The init values of the residue shapes of cycle i268b (014.asn1: a SEQUENCE OF count excluded by EXCEPT / a union,
# a CHOICE alternative / an OPTIONAL component / a SEQUENCE OF element with no value, an ENUMERATED with every item
# excluded, strings needing three character classes or two at SIZE(300), BIT STRING and complex DEFAULTs): each of the
# 44 type assignments passes its test_case_init_* test in C without / with -ig, Ada plain / -gnata, legacy / --acn-v2.
# Other automatic tests of these shapes fail (their automatic test values ignore EXCEPT and pushed constraints, as on
# master), so the run's exit code is not checked: the init tests must all pass and the run must reach its summary.
# Then one mutant per rule on the generated init text (count, alternative, absence, string, BIT STRING count, complex
# DEFAULT) must fail its type's init test. 014_wire_test.c / .adb: the decoders of an absent BIT STRING DEFAULT set the
# DEFAULT (C uPER / ACN / XER, Ada uPER / ACN with -gnata), and a decoder mutant (the count in bytes, master's) fails.
init014_types=44
init014_run() {
    # init014_run OUT LANG: build the generated -atc project and run it (log: OUT/run.log)
    if ! (cd "$1" && make -s GNAT_STYLE=-gnatg > make.log 2>&1); then
        echo "uper-wire 014: build failed in $1"
        tail -n 20 "$1/make.log"
        exit 1
    fi
    if [ "$2" = c ]; then
        (cd "$1" && ./mainprogram > run.log 2>&1) || true
    else
        (cd "$1" && ./obj_x86/debug/mainprogram > run.log 2>&1) || true
    fi
    if ! grep -qE "^Guarded checks skipped|out of [0-9]+ failed|All test cases" "$1/run.log"; then
        echo "uper-wire 014: the run in $1 did not reach its summary"
        tail -n 20 "$1/run.log"
        exit 1
    fi
}
init014_check() {
    init014_run "$1" "$2"
    n=$(grep -c "test_case_init_[0-9]*' succeeded" "$1/run.log" || true)
    if [ "$n" != "$init014_types" ] || grep -q "test_case_init_[0-9]*' failed" "$1/run.log"; then
        echo "uper-wire 014: $n passing init tests in $1, expected $init014_types, none failing"
        grep "test_case_init_[0-9]*' failed" "$1/run.log" | head -n 10
        exit 1
    fi
}
init014_mutant() {
    # init014_mutant OUT LANG FILE SED-EXPRESSION EXPECTED-LINE
    cp "$1/$3" "$1/$3.orig"
    sed "$4" "$1/$3.orig" > "$1/$3"
    if cmp -s "$1/$3.orig" "$1/$3"; then
        echo "uper-wire 014: the mutant did not change $1/$3 ($4)"
        exit 1
    fi
    if [ "$2" = c ]; then (cd "$1" && make -s clean > /dev/null 2>&1); fi
    init014_run "$1" "$2"
    if ! grep -qF "$5" "$1/run.log"; then
        echo "uper-wire 014: the mutant ($4) of $1/$3 survived (no line: $5)"
        exit 1
    fi
    cp "$1/$3.orig" "$1/$3"
}
for mode in "" "--acn-v2"; do
    for cfg in c c-ig Ada Ada-gnata; do
        out=$work/uper014$mode-$cfg
        mkdir "$out"
        lang=${cfg%%-*}
        ig=; [ $cfg = c-ig ] && ig=-ig
        run_compiler -$lang $ig -uPER -ACN -equal -atc $mode -o "$out" "$root/test-cases/uper-wire/014.asn1"
        if [ $cfg = Ada-gnata ]; then
            cp "$out/Makefile" "$out/Makefile.orig"
            sed "s/^\(${tab}gprbuild .* -gnatwa\)\$/\1 -gnata/" "$out/Makefile.orig" > "$out/Makefile"
            if cmp -s "$out/Makefile.orig" "$out/Makefile"; then
                echo "uper-wire 014: -gnata not added to $out/Makefile"
                exit 1
            fi
        fi
        init014_check "$out" $lang
        echo "uper-wire 014 init tests ($cfg) $mode OK"
    done
done
init014_mutant "$work/uper014-c" c 014.c "/^void SqE_Initialize(SqE\\* pVal)\$/,/^}/ s/^${tab}pVal->nCount = 1;\$/${tab}pVal->nCount = 0;/" \
    "failed: SqE_IsConstraintValid rejected the value of SqE_Initialize (returned FALSE"
init014_mutant "$work/uper014-c-ig" c 014.h 's/^#define BEmp_constant {.kind = y_PRESENT, .u.y = 0UL}$/#define BEmp_constant {.kind = x_PRESENT, .u.x = FALSE}/' \
    "failed: BEmp_IsConstraintValid rejected the value of BEmp_Initialize (returned FALSE"
init014_mutant "$work/uper014-Ada" Ada init_residue.ads '/^function NV7_Init  return NV7 is$/{n;s/Exist => (x => 0)/Exist => (x => 1)/;}' \
    "failed: INIT_RESIDUE.NV7_IsConstraintValid rejected the value of INIT_RESIDUE.NV7_Init (returned FALSE"
init014_mutant "$work/uper014-Ada" Ada init_residue.ads '/^function S3d_Init  return S3d is$/{n;s/^("ABC" &/("AAB" \&/;}' \
    "failed: INIT_RESIDUE.S3d_IsConstraintValid rejected the value of INIT_RESIDUE.S3d_Init (returned FALSE"
init014_mutant "$work/uper014-c" c 014.c "/^void SB_Initialize(SB\\* pVal)\$/,/^}/ s/^${tab}pVal->b.nCount = 3;\$/${tab}pVal->b.nCount = 1;/" \
    "failed: SB_IsConstraintValid rejected the value of SB_Initialize (returned FALSE"
init014_mutant "$work/uper014-c" c 014.c "/^void Sub14_Initialize(Sub14\\* pVal)\$/,/^}/ s/^${tab}pVal->a.x = 9UL;\$/${tab}pVal->a.x = 0UL;/" \
    "failed: Sub14_IsConstraintValid rejected the value of Sub14_Initialize (returned FALSE"
echo "uper-wire 014 init-test mutants (count, alternative, absence, string, BIT STRING count, complex DEFAULT) killed OK"
# 014_fp4.asn1 (round 3 of i268b): a nested REAL DEFAULT that C -fpWordSize 4 stores as a float the constraints accept
# stays the DEFAULT (C without -ig: 4 init tests, legacy and --acn-v2, also with -slim); P1's DEFAULT 1.0E300 (a float
# +inf) keeps master's text; the mutant writes the value round 2 chose (0.0). 014_slim (review b3 H1): -slim keeps
# master's DEFAULT rule for an ACN IEEE754-1985-32 REAL (5 init tests).
for mode in "" "--acn-v2"; do
    for slim in "" "-slim"; do
        out=$work/uper014fp4$mode$slim
        mkdir "$out"
        run_compiler -c $slim -fpWordSize 4 -uPER -ACN -equal -atc $mode -o "$out" "$root/test-cases/uper-wire/014_fp4.asn1"
        init014_types=4 init014_check "$out" c
        grep -q "^${tab}pVal->a = 1.0000000000000000525E+300;\$" "$out/014_fp4.c" || {
            echo "uper-wire 014_fp4: P1 does not keep its DEFAULT 1.0E300 in $out"
            exit 1
        }
        echo "uper-wire 014_fp4 init tests (C -fpWordSize 4 $slim) $mode OK"
    done
    out=$work/uper014slim$mode
    mkdir "$out"
    run_compiler -c -slim -uPER -ACN -equal -atc $mode -o "$out" "$root/test-cases/uper-wire/014_slim.asn1" \
        "$root/test-cases/uper-wire/014_slim.acn"
    init014_types=5 init014_check "$out" c
    echo "uper-wire 014_slim init tests (C -slim) $mode OK"
done
init014_mutant "$work/uper014fp4" c 014_fp4.c "/^void T_Initialize(T\\* pVal)\$/,/^}/ s/^${tab}pVal->a.x = 1.0000000099999999392E+000;\$/${tab}pVal->a.x = 0.0;/" \
    "failed: T_IsConstraintValid rejected the value of T_Initialize (returned FALSE"
echo "uper-wire 014_fp4 mutant (REAL DEFAULT judged as a double) killed OK"
for mode in "" "--acn-v2"; do
    out=$work/uper014dec$mode-c
    mkdir "$out"
    run_compiler -c -uPER -ACN -XER -equal $mode -o "$out" "$root/test-cases/uper-wire/014.asn1"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/uper-wire/014_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    out=$work/uper014dec$mode-ada
    mkdir "$out"
    run_compiler -Ada -uPER -ACN -equal $mode -o "$out" "$root/test-cases/uper-wire/014.asn1"
    cp "$root/test-cases/uper-wire/014_wire_test.adb" "$out/wire_test.adb"
    (cd "$out" && gnatmake -q -gnat2012 -gnata wire_test.adb && ./wire_test)
    echo "uper-wire 014 BIT STRING DEFAULT decoders $mode OK"
done
# the decoder mutant: master's count in bytes for the absent DEFAULT '101'B (uPER decoder of SB)
out=$work/uper014dec-c
cp "$out/014.c" "$out/014.c.orig"
sed "/^flag SB_Decode(SB\\* pVal, BitStream\\* pBitStrm, int\\* pErrCode)\$/,/^}/ s/pVal->b.nCount = 3;\$/pVal->b.nCount = 1;/" \
    "$out/014.c.orig" > "$out/014.c"
if cmp -s "$out/014.c.orig" "$out/014.c"; then
    echo "uper-wire 014: the decoder mutant did not change $out/014.c"
    exit 1
fi
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -I "$out" "$out"/*.c "$root/test-cases/uper-wire/014_wire_test.c" \
    -o "$out/wire_test_mutant"
if "$out/wire_test_mutant" > "$out/mutant.log" 2>&1; then
    echo "uper-wire 014: the decoder mutant survived"
    exit 1
fi
grep -qF "FAILED uPER: SB.b count (got 1, expected 3)" "$out/mutant.log" || {
    cat "$out/mutant.log"
    echo "uper-wire 014: the decoder mutant run does not report the SB count"
    exit 1
}
echo "uper-wire 014 decoder mutant killed OK"
}

part_uper_rejections() {
# An extension marker left in the SIZE of the last serial constraint (Issue 184, S1): the size encoders have no
# extension bit, so it is rejected (before, it was ignored after an earlier SIZE: the length of SIZE(1..6), no extension
# bit; a single extensible SIZE was "infinite size"). An extensible FROM stays legal (not PER-visible, X.691 9.3.10).
out=$work/uper009reject
mkdir "$out"
printf '%s\n' 'R DEFINITIONS AUTOMATIC TAGS ::= BEGIN' '    T ::= OCTET STRING (SIZE(1..6)) (SIZE(1..2, ...))' 'END' \
    > "$out/r1.asn1"
printf '%s\n' 'R DEFINITIONS AUTOMATIC TAGS ::= BEGIN' '    T0 ::= IA5String (SIZE(1..6))' \
    '    T ::= T0 (SIZE(MIN..2, ...))' 'END' > "$out/r2.asn1"
printf '%s\n' 'R DEFINITIONS AUTOMATIC TAGS ::= BEGIN' '    T ::= SEQUENCE (SIZE(1..6, ...)) OF BOOLEAN' 'END' \
    > "$out/r3.asn1"
printf '%s\n' 'R DEFINITIONS AUTOMATIC TAGS ::= BEGIN' '    T ::= IA5String (SIZE(1..4)) (FROM("AB"), ...)' \
    '    U ::= IA5String (SIZE(1..4)) (FROM("AB", ...))' 'END' > "$out/ok.asn1"
for r in r1:2:10 r2:3:10 r3:2:10; do
    f=${r%%:*}
    loc=${r#*:}
    if run_compiler -c -uPER -o "$out" "$out/$f.asn1" > "$out/$f.log" 2>&1; then
        echo "uper-wire 009: $f.asn1 was accepted"
        exit 1
    fi
    grep -qx "$out/$f.asn1:$loc: error: Extensible SIZE constraints are not supported" "$out/$f.log" || {
        cat "$out/$f.log"
        echo "uper-wire 009: $f.asn1 not rejected with the expected message"
        exit 1
    }
done
run_compiler -c -uPER -o "$out" "$out/ok.asn1"
echo "uper-wire 009 rejections OK"

# Names starting with tc__ are reserved for the locals of the generated automatic tests (coverage cycle 15h: "--"
# cannot occur in an ASN.1 name, so only a type prefix could make a generated name start so): -typePrefix tc__...
# (any case, also after the normalisation of identifiers: tc--, tc-_, tc._) is rejected; tc_ is accepted.
out=$work/typeprefix
mkdir "$out"
printf '%s\n' 'R DEFINITIONS AUTOMATIC TAGS ::= BEGIN' '    T ::= SEQUENCE { e ENUMERATED { other(0), skips(1) } }' 'END' \
    > "$out/r.asn1"
for p in tc__ TC__X Tc__Y tc-- tc-_ tc._ Tc.-Z; do
    if run_compiler -c -uPER -ACN -atc -equal -typePrefix "$p" -renamePolicy 0 -o "$out" "$out/r.asn1" > "$out/$p.log" 2>&1; then
        echo "-typePrefix $p was accepted"
        exit 1
    fi
    grep -q "invalid value for argument -typePrefix: names starting with tc__ are reserved for the generated automatic tests" "$out/$p.log" || {
        cat "$out/$p.log"
        echo "-typePrefix $p not rejected with the expected message"
        exit 1
    }
done
run_compiler -c -uPER -ACN -atc -equal -typePrefix tc_ -renamePolicy 0 -o "$out" "$out/r.asn1"
echo "reserved -typePrefix OK"
}

part_acn_001_005() {
# ACN INTEGER as ASCII digits with a terminator: a value outside the range of the type, or a digit string beyond the
# integer type, is an error code (Ada used to raise Constraint_Error, and accepted digit strings that wrapped around);
# C, Ada x86 and Ada msp430 (-gnata: the RTL contracts are checked too).
out=$work/acn001
mkdir "$out"
run_compiler -c -ACN -o "$out" "$root/test-cases/acn-wire/001.asn1" "$root/test-cases/acn-wire/001.acn"
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
    -I "$out" "$out"/*.c "$root/test-cases/acn-wire/001_decode_test.c" -o "$out/decode_test"
"$out/decode_test"
echo "acn-wire 001 OK"
out=$work/acn001ada
mkdir "$out"
run_compiler -Ada -ACN -o "$out" "$root/test-cases/acn-wire/001.asn1" "$root/test-cases/acn-wire/001.acn"
cp "$root/test-cases/acn-wire/001_decode_test.adb" "$out/decode_test.adb"
(cd "$out" && gnatmake -q -gnat2012 -gnata decode_test.adb && ./decode_test)
echo "acn-wire 001 (Ada) OK"
out=$work/acn001msp430
mkdir "$out"
run_compiler -Ada -ACN -t msp430 -wordSize 4 -fpWordSize 4 -o "$out" "$root/test-cases/acn-wire/001.asn1" \
    "$root/test-cases/acn-wire/001.acn"
cp "$root/test-cases/acn-wire/001_decode_test.adb" "$out/decode_test.adb"
(cd "$out" && gnatmake -q -gnat2012 -gnata -aIasn1rtl -aIsrc -aIboards/msp430 decode_test.adb && ./decode_test)
echo "acn-wire 001 (Ada msp430) OK"

# ACN fields of a referenced unsigned INTEGER type as ASCII: digits without a sign, as a component of the type
# (q: Issue 98); C (ASan / UBSan) and Ada x86 (-gnata), legacy and acn-v2.
for mode in "" "--acn-v2"; do
    out=$work/acn002c$mode
    mkdir "$out"
    run_compiler -c -ACN $mode -equal -o "$out" "$root/test-cases/acn-wire/002.asn1" "$root/test-cases/acn-wire/002.acn"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/acn-wire/002_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "acn-wire 002 $mode OK"
    out=$work/acn002ada$mode
    mkdir "$out"
    run_compiler -Ada -ACN $mode -equal -o "$out" "$root/test-cases/acn-wire/002.asn1" "$root/test-cases/acn-wire/002.acn"
    cp "$root/test-cases/acn-wire/002_wire_test.adb" "$out/wire_test.adb"
    (cd "$out" && gnatmake -q -gnat2012 -gnata wire_test.adb && ./wire_test)
    echo "acn-wire 002 (Ada) $mode OK"
done

# A determinant field inside an OPTIONAL component, its dependent outside it: with the component absent and the
# dependent present the decoders fail with the dependent's error code (they read the field's unset local), and a
# present-when on a BOOLEAN field of an absent component reads FALSE (also in SEQUENCE OF elements); C (ASan / UBSan)
# and Ada x86 (-gnata, 003 also -gnatVa), legacy and acn-v2 (003), acn-v2 only for fields exposed by a referenced
# component (004). The encoders reject a value with the component absent and the dependent present (003 encode).
for mode in "" "--acn-v2"; do
    def=
    [ "$mode" = --acn-v2 ] && def=-DWIRE_ACN_V2
    out=$work/acn003c$mode
    mkdir "$out"
    run_compiler -c -ACN $mode -equal -o "$out" "$root/test-cases/acn-wire/003.asn1" "$root/test-cases/acn-wire/003.acn"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        $def -I "$out" "$out"/*.c "$root/test-cases/acn-wire/003_decode_test.c" -o "$out/decode_test"
    "$out/decode_test"
    echo "acn-wire 003 $mode OK"
    out=$work/acn003ada$mode
    mkdir "$out"
    run_compiler -Ada -ACN $mode -equal -o "$out" "$root/test-cases/acn-wire/003.asn1" "$root/test-cases/acn-wire/003.acn"
    cp "$root/test-cases/acn-wire/003_decode_test.adb" "$out/decode_test.adb"
    # -gnatVa: a decoder that reads a Boolean local it did not set (the test dirties the stack with 2) raises;
    # ACN_V2 selects the mode's expectations (GNAT preprocessor)
    v2=False
    [ "$mode" = --acn-v2 ] && v2=True
    (cd "$out" && gnatmake -q -gnat2012 -gnata -gnatVa -gnateDACN_V2=$v2 decode_test.adb && ./decode_test)
    echo "acn-wire 003 (Ada) $mode OK"
    # the encoders: a value with the component absent and the dependent present fails with a nonzero error code
    # (q/issues.md Issue 108, rule R4)
    out=$work/acn003enc$mode
    mkdir "$out"
    run_compiler -c -ACN $mode -equal -o "$out" "$root/test-cases/acn-wire/003.asn1" "$root/test-cases/acn-wire/003.acn"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        $def -I "$out" "$out"/*.c "$root/test-cases/acn-wire/003_encode_test.c" -o "$out/encode_test"
    "$out/encode_test"
    echo "acn-wire 003 encode $mode OK"
    out=$work/acn003encada$mode
    mkdir "$out"
    run_compiler -Ada -ACN $mode -equal -o "$out" "$root/test-cases/acn-wire/003.asn1" "$root/test-cases/acn-wire/003.acn"
    cp "$root/test-cases/acn-wire/003_encode_test.adb" "$out/encode_test.adb"
    (cd "$out" && gnatmake -q -gnat2012 -gnata -gnateDACN_V2=$v2 encode_test.adb && ./encode_test)
    echo "acn-wire 003 encode (Ada) $mode OK"
done
out=$work/acn004c
mkdir "$out"
run_compiler -c -ACN --acn-v2 -equal -o "$out" "$root/test-cases/acn-wire/004.asn1" "$root/test-cases/acn-wire/004.acn" 2>/dev/null
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
    -I "$out" "$out"/*.c "$root/test-cases/acn-wire/004_decode_test.c" -o "$out/decode_test"
"$out/decode_test"
echo "acn-wire 004 --acn-v2 OK"
out=$work/acn004ada
mkdir "$out"
run_compiler -Ada -ACN --acn-v2 -equal -o "$out" "$root/test-cases/acn-wire/004.asn1" "$root/test-cases/acn-wire/004.acn" 2>/dev/null
cp "$root/test-cases/acn-wire/004_decode_test.adb" "$out/decode_test.adb"
(cd "$out" && gnatmake -q -gnat2012 -gnata decode_test.adb && ./decode_test)
echo "acn-wire 004 (Ada) --acn-v2 OK"

# --acn-v2: a determinant field in a component the stream may say absent, read outside it by a specialised function
# (an ACN argument, a CONTAINING size, a field exposed by a referenced component; also in SEQUENCE OF elements): valid
# values encode to the bytes legacy writes, streams with the component absent and the dependent present are rejected
# (q: Issue 107); C (ASan / UBSan) and Ada x86 (-gnata).
out=$work/acn005c
mkdir "$out"
run_compiler -c -ACN --acn-v2 -equal -o "$out" "$root/test-cases/acn-wire/005.asn1" "$root/test-cases/acn-wire/005.acn" 2>/dev/null
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
    -I "$out" "$out"/*.c "$root/test-cases/acn-wire/005_wire_test.c" -o "$out/wire_test"
"$out/wire_test"
echo "acn-wire 005 --acn-v2 OK"
out=$work/acn005ada
mkdir "$out"
run_compiler -Ada -ACN --acn-v2 -equal -o "$out" "$root/test-cases/acn-wire/005.asn1" "$root/test-cases/acn-wire/005.acn" 2>/dev/null
cp "$root/test-cases/acn-wire/005_wire_test.adb" "$out/wire_test.adb"
(cd "$out" && gnatmake -q -gnat2012 -gnata wire_test.adb && ./wire_test)
echo "acn-wire 005 (Ada) --acn-v2 OK"
}

part_acn_006_012() {
# --acn-v2: an ACN parameter of a referenced type with several consumers inside it (OPTIONAL, mandatory, CHOICE
# alternatives, fixed-size next to variable, determinants, present-when flags): valid values encode to the bytes legacy
# writes with a zero error code, values whose consumers disagree fail with a nonzero code (q: Issue 121); C (ASan /
# UBSan) acn-v2 and legacy (the same bytes, also with no consumer present since Issue 123), Ada x86 (-gnata,
# acn-v2: a false pragma Assume after a patch raises).
for mode in "" "--acn-v2"; do
    out=$work/acn006c$mode
    mkdir "$out"
    run_compiler -c -ACN $mode -equal -o "$out" "$root/test-cases/acn-wire/006.asn1" "$root/test-cases/acn-wire/006.acn" 2>/dev/null
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/acn-wire/006_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "acn-wire 006 $mode OK"
done
out=$work/acn006ada
mkdir "$out"
run_compiler -Ada -ACN --acn-v2 -equal -o "$out" "$root/test-cases/acn-wire/006.asn1" "$root/test-cases/acn-wire/006.acn" 2>/dev/null
cp "$root/test-cases/acn-wire/006_wire_test.adb" "$out/wire_test.adb"
(cd "$out" && gnatmake -q -gnat2012 -gnata wire_test.adb && ./wire_test)
echo "acn-wire 006 (Ada) --acn-v2 OK"

# acn-wire/012 (q/issues.md Issue 108): dependents without bits (a NULL, an empty SEQUENCE) present when a field of an
# absent component says so are rejected right after the fields before them; C (ASan / UBSan, no -pedantic-errors: the
# empty SEQUENCE is an empty struct) and Ada (-gnata), legacy and --acn-v2.
for mode in "" "--acn-v2"; do
    out=$work/acn012c$mode
    mkdir "$out"
    run_compiler -c -ACN $mode -equal -o "$out" "$root/test-cases/acn-wire/012.asn1" "$root/test-cases/acn-wire/012.acn"
    cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/acn-wire/012_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "acn-wire 012 $mode OK"
    out=$work/acn012ada$mode
    mkdir "$out"
    run_compiler -Ada -ACN $mode -equal -o "$out" "$root/test-cases/acn-wire/012.asn1" "$root/test-cases/acn-wire/012.acn"
    cp "$root/test-cases/acn-wire/012_wire_test.adb" "$out/wire_test.adb"
    (cd "$out" && gnatmake -q -gnat2012 -gnata wire_test.adb && ./wire_test)
    echo "acn-wire 012 (Ada) $mode OK"
done

# acn-wire/011 (q/issues.md Issues 123 / 125 / 142, cycle i108a): a determinant field none of whose consumers is in the
# value takes its default value, the same bytes in both modes; C (ASan / UBSan) and Ada (-gnata), legacy and --acn-v2.
for mode in "" "--acn-v2"; do
    out=$work/acn011c$mode
    mkdir "$out"
    run_compiler -c -ACN $mode -equal -o "$out" "$root/test-cases/acn-wire/011.asn1" "$root/test-cases/acn-wire/011.acn" 2>/dev/null
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/acn-wire/011_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "acn-wire 011 $mode OK"
    out=$work/acn011ada$mode
    mkdir "$out"
    run_compiler -Ada -ACN $mode -equal -o "$out" "$root/test-cases/acn-wire/011.asn1" "$root/test-cases/acn-wire/011.acn" 2>/dev/null
    cp "$root/test-cases/acn-wire/011_wire_test.adb" "$out/wire_test.adb"
    legacy=False
    [ -z "$mode" ] && legacy=True
    printf 'package Wire_Mode is\n   Legacy : constant Boolean := %s;\nend Wire_Mode;\n' "$legacy" > "$out/wire_mode.ads"
    (cd "$out" && gnatmake -q -gnat2012 -gnata wire_test.adb && ./wire_test)
    echo "acn-wire 011 (Ada) $mode OK"
done

# acn-wire/011_v2 (cycle i108a round 2, --acn-v2 only: legacy rejects the grammar): an OPTIONAL fixed-size consumer
# inside the elements of a callee's SEQUENCE OF is patched per element (no element holding it: the default 0).
out=$work/acn011v2c
mkdir "$out"
run_compiler -c -ACN --acn-v2 -equal -o "$out" "$root/test-cases/acn-wire/011_v2.asn1" "$root/test-cases/acn-wire/011_v2.acn" 2>/dev/null
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
    -I "$out" "$out"/*.c "$root/test-cases/acn-wire/011_v2_wire_test.c" -o "$out/wire_test"
"$out/wire_test"
echo "acn-wire 011_v2 --acn-v2 OK"
out=$work/acn011v2ada
mkdir "$out"
run_compiler -Ada -ACN --acn-v2 -equal -o "$out" "$root/test-cases/acn-wire/011_v2.asn1" "$root/test-cases/acn-wire/011_v2.acn" 2>/dev/null
cp "$root/test-cases/acn-wire/011_v2_wire_test.adb" "$out/wire_test.adb"
(cd "$out" && gnatmake -q -gnat2012 -gnata wire_test.adb && ./wire_test)
echo "acn-wire 011_v2 (Ada) --acn-v2 OK"

# acn-wire/007 (q/issues.md Issue 124): an ACN parameter of a referenced type consumed inside the elements of a
# SEQUENCE OF of that type: every element patches the determinant (--acn-v2; legacy rejects the shapes, below).
out=$work/acn007c
mkdir "$out"
run_compiler -c -ACN --acn-v2 -equal -o "$out" "$root/test-cases/acn-wire/007.asn1" "$root/test-cases/acn-wire/007.acn" 2>/dev/null
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
    -I "$out" "$out"/*.c "$root/test-cases/acn-wire/007_wire_test.c" -o "$out/wire_test"
"$out/wire_test"
echo "acn-wire 007 --acn-v2 OK"
out=$work/acn007ada
mkdir "$out"
run_compiler -Ada -ACN --acn-v2 -equal -o "$out" "$root/test-cases/acn-wire/007.asn1" "$root/test-cases/acn-wire/007.acn" 2>/dev/null
cp "$root/test-cases/acn-wire/007_wire_test.adb" "$out/wire_test.adb"
(cd "$out" && gnatmake -q -gnat2012 -gnata wire_test.adb && ./wire_test)
echo "acn-wire 007 (Ada) --acn-v2 OK"
# One field passed twice (`payload <n, n>`), consumed directly and in the elements: C only (Ada does not compile the
# aliased refs under -gnatwe, Issue 126).
out=$work/acn007aliased
mkdir "$out"
run_compiler -c -ACN --acn-v2 -equal -o "$out" "$root/test-cases/acn-wire/007_aliased.asn1" "$root/test-cases/acn-wire/007_aliased.acn" 2>/dev/null
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
    -I "$out" "$out"/*.c "$root/test-cases/acn-wire/007_aliased_test.c" -o "$out/wire_test"
"$out/wire_test"
echo "acn-wire 007_aliased --acn-v2 OK"
}

part_acn_rejections() {
# A determinant consumed inside the elements of a SEQUENCE OF that does not hold it (Issues 122 / 124, cycle i124a):
# legacy rejects every such shape but constant consumers (not behind an OPTIONAL / CHOICE check inside the element); --acn-v2 rejects a field consumed with no type assignment
# between it and the consumer (no per-element patch for it yet). Grammars in acn-wire/007_reject/.
reject_dir=$root/test-cases/acn-wire/007_reject
expect_rejection() {
    n=$1
    mode=$2
    text=$3
    out=$work/reject007$n$mode
    mkdir "$out"
    if run_compiler -c -ACN $mode -o "$out" "$reject_dir/$n.asn1" "$reject_dir/$n.acn" 2>"$out/stderr.txt"; then
        echo "007_reject $n $mode FAILED: accepted"
        exit 1
    fi
    if ! grep -qF "$text" "$out/stderr.txt"; then
        echo "007_reject $n $mode FAILED, got:"
        cat "$out/stderr.txt"
        exit 1
    fi
    echo "007_reject $n $mode rejection OK"
}
expect_accepted() {
    n=$1
    mode=$2
    out=$work/accept007$n$mode
    mkdir "$out"
    if ! run_compiler -c -ACN $mode -o "$out" "$reject_dir/$n.asn1" "$reject_dir/$n.acn" 2>"$out/stderr.txt"; then
        echo "007_reject $n $mode FAILED: rejected"
        cat "$out/stderr.txt"
        exit 1
    fi
    echo "007_reject $n $mode accepted OK"
}
legacy_only="This is supported only with --acn-v2."
legacy_inline="Legacy ACN does not support this; --acn-v2 supports it when the consumer, or a component that contains it inside the elements, is a reference to a type assignment."
v2_inline="with no type assignment between them. This is not supported yet: make the consumer, or a component that contains it inside the elements, a reference to a type assignment."
expect_rejection size "" "size.acn:2:17: error: ACN field 'n' is consumed inside the elements of SEQUENCE OF 'items' (by 'items.#'). $legacy_inline"
expect_rejection size --acn-v2 "size.acn:2:17: error: ACN field 'n' is consumed inside the elements of SEQUENCE OF 'items' (by 'items.#') $v2_inline"
expect_rejection presence "" "presence.acn:2:17: error: ACN field 'f' is consumed inside the elements of SEQUENCE OF 'items' (by 'items.#.x'). $legacy_inline"
expect_rejection presence --acn-v2 "presence.acn:2:17: error: ACN field 'f' is consumed inside the elements of SEQUENCE OF 'items' (by 'items.#.x') $v2_inline"
expect_rejection choice "" "choice.acn:2:17: error: ACN field 'kk' is consumed inside the elements of SEQUENCE OF 'items' (by 'items.#'). $legacy_inline"
expect_rejection choice --acn-v2 "choice.acn:2:17: error: ACN field 'kk' is consumed inside the elements of SEQUENCE OF 'items' (by 'items.#') $v2_inline"
# a size field whose type does not hold every size (Issue 292): the message about what legacy does not support comes first
expect_rejection sizetype "" "sizetype.acn:3:7: error: ACN field 'k' is passed as an argument to the elements of SEQUENCE OF 'list'. $legacy_only"
expect_rejection sizetype --acn-v2 "sizetype.acn:3:9: error: ACN field 'M.T.k' determines the size of 'M.T.list.#.d', which can be 0 .. 200, but the values of the field's type are 0 .. 100."
expect_rejection ia5 "" "ia5.acn:2:17: error: ACN field 'n' is consumed inside the elements of SEQUENCE OF 'items' (by 'items.#'). $legacy_inline"
expect_rejection ia5 --acn-v2 "ia5.acn:2:17: error: ACN field 'n' is consumed inside the elements of SEQUENCE OF 'items' (by 'items.#') $v2_inline"
expect_rejection outer "" "outer.acn:2:22: error: ACN field 'n' is consumed inside the elements of SEQUENCE OF 'items' (by 'items.#'). $legacy_inline"
expect_rejection outer --acn-v2 "outer.acn:2:22: error: ACN field 'n' is consumed inside the elements of SEQUENCE OF 'items' (by 'items.#') $v2_inline"
expect_rejection containing "" "containing.acn:2:17: error: ACN field 'n' is consumed inside the elements of SEQUENCE OF 'items' (by 'items.#'). $legacy_only"
expect_accepted containing --acn-v2
expect_rejection named "" "named.acn:2:17: error: ACN field 'n' is consumed inside the elements of SEQUENCE OF 'items' (by 'items.#'). $legacy_only"
expect_accepted named --acn-v2
expect_rejection param "" "param.acn:2:15: error: ACN parameter 'len' of type 'P' is consumed inside the elements of SEQUENCE OF 'items' (by 'items.#.o'). $legacy_only"
expect_accepted param --acn-v2
expect_rejection argument "" "argument.acn:3:15: error: ACN parameter 'len' of type 'P' is passed as an argument to the elements of SEQUENCE OF 'items' (to 'items.#'). $legacy_only"
expect_accepted argument --acn-v2
expect_rejection nested "" "nested.acn:3:61: error: ACN field 'n' is passed as an argument to the elements of SEQUENCE OF 'items' (to 'items.#.pl'). $legacy_only"
expect_accepted nested --acn-v2
expect_rejection fixedopt "" "fixedopt.acn:2:11: error: ACN field 'n' is consumed inside the elements of SEQUENCE OF 'items' (by 'items.#.o'). $legacy_inline"
expect_rejection fixedopt --acn-v2 "fixedopt.acn:2:11: error: ACN field 'n' is consumed inside the elements of SEQUENCE OF 'items' (by 'items.#.o') $v2_inline"
expect_rejection fixedopt2 "" "fixedopt2.acn:2:11: error: ACN field 'n' is consumed inside the elements of SEQUENCE OF 'items' (by 'items.#.o'). $legacy_inline"
expect_rejection fixedopt2 --acn-v2 "fixedopt2.acn:2:11: error: ACN field 'n' is consumed inside the elements of SEQUENCE OF 'items' (by 'items.#.o') $v2_inline"
expect_rejection argparam "" "argparam.acn:3:15: error: ACN parameter 'len' of type 'P' is passed as an argument to the elements of SEQUENCE OF 'items' (to 'items.#.q'). $legacy_only"
expect_accepted argparam --acn-v2
expect_rejection argopt "" "argopt.acn:3:11: error: ACN field 'n' is passed as an argument to the elements of SEQUENCE OF 'list' (to 'c.list.#.q'). $legacy_only"
expect_accepted argopt --acn-v2
expect_rejection argchoice "" "argchoice.acn:3:11: error: ACN field 'n' is passed as an argument to the elements of SEQUENCE OF 'list' (to 'c.list.#.q'). $legacy_only"
expect_accepted argchoice --acn-v2
expect_rejection argchain "" "argchain.acn:4:11: error: ACN field 'n' is passed as an argument to the elements of SEQUENCE OF 'list' (to 'c.list.#'). $legacy_only"
expect_accepted argchain --acn-v2
expect_accepted argmand ""
expect_accepted argmand --acn-v2
expect_accepted fixed ""
expect_accepted fixed --acn-v2
# Issue 309 review: a field exposed upward by a referenced component (read through the producer parameter after
# closure conversion) consumed in the elements with no type assignment between them, also when the consumer is the
# presence of a component of a referenced type (which the check before closure conversion exempts): --acn-v2 patched it
# once after the loop, from past the last element (no loop for NULL components: an undeclared index)
expect_rejection exposed "" "exposed.acn:2:19: error: ACN field 'p' is consumed inside the elements of SEQUENCE OF 'items' (by 'items.#.x'). $legacy_only"
expect_rejection exposed --acn-v2 "exposed.acn:2:19: error: ACN field 'p' is consumed inside the elements of SEQUENCE OF 'items' (by 'items.#.x') $v2_inline"
expect_rejection exposeddir "" "exposeddir.acn:2:19: error: ACN field 'p' is consumed inside the elements of SEQUENCE OF 'items' (by 'items.#.x'). $legacy_only"
expect_rejection exposeddir --acn-v2 "exposeddir.acn:2:19: error: ACN field 'p' is consumed inside the elements of SEQUENCE OF 'items' (by 'items.#.x') $v2_inline"
expect_rejection exposednull "" "exposednull.acn:2:19: error: ACN field 'p' is consumed inside the elements of SEQUENCE OF 'items' (by 'items.#.x'). $legacy_only"
expect_rejection exposednull --acn-v2 "exposednull.acn:2:19: error: ACN field 'p' is consumed inside the elements of SEQUENCE OF 'items' (by 'items.#.x') $v2_inline"
expect_rejection exposednamed "" "exposednamed.acn:2:19: error: ACN field 'p' is passed as an argument to the elements of SEQUENCE OF 'items' (to 'items.#'). $legacy_only"
expect_accepted exposednamed --acn-v2
expect_accepted exposedfixed --acn-v2
out=$work/legacy007
mkdir "$out"
if run_compiler -c -ACN -o "$out" "$root/test-cases/acn-wire/007.asn1" "$root/test-cases/acn-wire/007.acn" 2>"$out/stderr.txt"; then
    echo "legacy 007 FAILED: accepted without --acn-v2"
    exit 1
fi
if ! grep -qF "$legacy_only" "$out/stderr.txt"; then
    echo "legacy 007 FAILED, got:"
    cat "$out/stderr.txt"
    exit 1
fi
echo "legacy 007 rejection OK"

# 036 in Ada on the 32-bit board msp430: sign extension in the upper bytes of 64-bit fields
# (compiled with -gnata: the RTL's pragma Assume are checked too).
out=$work/ada036
mkdir "$out"
run_compiler -Ada -ACN -t msp430 -wordSize 4 -fpWordSize 4 -o "$out" "$cases/036.asn1" "$cases/036.acn"
cp "$cases/036_decode_test_msp430.adb" "$out/decode_test.adb"
(cd "$out" && gnatmake -q -gnat2012 -gnata -aIasn1rtl -aIsrc -aIboards/msp430 decode_test.adb && ./decode_test)
echo "wire 036 (Ada msp430) OK"

# Decoding truncated input must not read a deferred determinant's temporary
# that the failed read never wrote. UBSan's bool check reports that read.
out=$work/truncated001
mkdir "$out"
run_compiler -c -ACN --acn-v2 -fp AUTO -o "$out" "$cases/001.asn1" "$cases/001.acn" 2>/dev/null
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror \
    -fsanitize=bool -fno-sanitize-recover=bool -I "$out" \
    "$out"/*.c "$cases/001_truncated_test.c" -o "$out/truncated_test"
"$out/truncated_test"
echo "truncated 001 OK"

expect_warning() {
    n=$1
    text=$2
    out=$work/warn$n
    mkdir "$out"
    run_compiler -c -ACN --acn-v2 -fp AUTO -o "$out" "$cases/$n.asn1" "$cases/$n.acn" 2>"$out/stderr.txt"
    if ! grep -qF "$text" "$out/stderr.txt"; then
        echo "warning check $n FAILED: expected '$text', got:"
        cat "$out/stderr.txt"
        exit 1
    fi
    echo "warning $n OK"
}

expect_warning 001 "001.acn:9:4: warning: ACN field 'more' determines a field outside type 'Byte'; with --acn-v2 its value is determined by the enclosing type, so no standalone ACN encoder/decoder is generated for 'Byte'."
expect_warning 006 "006.acn:4:4: warning: ACN field 'b.more' determines a field outside type 'Outer'"

# Without --acn-v2, an ACN field passed to SEQUENCE OF elements is rejected.
out=$work/legacy016
mkdir "$out"
if run_compiler -c -ACN -o "$out" "$cases/016.asn1" "$cases/016.acn" 2>"$out/stderr.txt"; then
    echo "legacy 016 FAILED: accepted without --acn-v2"
    exit 1
fi
if ! grep -qF "016.acn:8:4: error: ACN field 'len' is passed as an argument to the elements of SEQUENCE OF 'items'. This is supported only with --acn-v2." "$out/stderr.txt"; then
    echo "legacy 016 FAILED, got:"
    cat "$out/stderr.txt"
    exit 1
fi
echo "legacy 016 rejection OK"

# Without --acn-v2, two CONTAINING components with external sizes in one encoding function are rejected (Issue 80:
# legacy encodes them through one shared temporary buffer).
out=$work/legacy039
mkdir "$out"
if run_compiler -c -ACN -o "$out" "$cases/039.asn1" "$cases/039.acn" 2>"$out/stderr.txt"; then
    echo "legacy 039 FAILED: accepted without --acn-v2"
    exit 1
fi
if ! grep -qF "039.acn:11:4: error: OCTET / BIT STRING (CONTAINING ...) components 'p1' and 'p2' take their sizes from ACN fields of one encoding function (here 'l'), which legacy ACN encodes through one shared temporary buffer. This is supported only with --acn-v2." "$out/stderr.txt"; then
    echo "legacy 039 FAILED, got:"
    cat "$out/stderr.txt"
    exit 1
fi
echo "legacy 039 rejection OK"
}

part_acn_008_010() {
# An ACN align-to-next of a CONTAINING aligns the octet / bit string, not the contents (Issue 134: it entered the
# contents' sizes, the region's length range grew by one octet and the legacy decoders wrote past their temporary
# buffer). Legacy and --acn-v2; C with ASan / UBSan, Ada with and without -gnata.
for mode in "" "--acn-v2"; do
    out=$work/acn008$mode
    mkdir "$out"
    run_compiler -c -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/008.asn1" "$root/test-cases/acn-wire/008.acn"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/acn-wire/008_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "acn-wire 008 $mode OK"
    for gnata in "" "-gnata"; do
        out=$work/acn008ada$mode$gnata
        mkdir "$out"
        run_compiler -Ada -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/008.asn1" \
            "$root/test-cases/acn-wire/008.acn"
        cp "$root/test-cases/acn-wire/008_wire_test.adb" "$out/wire_test.adb"
        (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
        echo "acn-wire 008 (Ada) $mode $gnata OK"
    done
done

# A CONTAINING region longer than the largest encoding of its contents (--acn-v2, external size: Ada read the fields
# after it past the end of the stream, C skipped its unused part), BIT STRING contents that end past their region (Ada
# both modes, C legacy inside the region's last octet), the region around a CHOICE bounded by the CHOICE's own maximum
# (010_choice, --acn-v2 only): rejected streams and round trips (Issue 132). Legacy and --acn-v2; C with ASan / UBSan,
# Ada with and without -gnata.
for mode in "" "--acn-v2"; do
    grammars="$root/test-cases/acn-wire/010.asn1 $root/test-cases/acn-wire/010.acn"
    def=
    v2=False
    if [ "$mode" = --acn-v2 ]; then
        grammars="$grammars $root/test-cases/acn-wire/010_choice.asn1 $root/test-cases/acn-wire/010_choice.acn"
        def=-DWIRE_ACN_V2
        v2=True
    fi
    out=$work/acn010$mode
    mkdir "$out"
    run_compiler -c -ACN -equal $mode -o "$out" $grammars
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        $def -I "$out" "$out"/*.c "$root/test-cases/acn-wire/010_decode_test.c" -o "$out/decode_test"
    "$out/decode_test"
    echo "acn-wire 010 $mode OK"
    for gnata in "" "-gnata"; do
        out=$work/acn010ada$mode$gnata
        mkdir "$out"
        run_compiler -Ada -ACN -equal $mode -o "$out" $grammars
        cp "$root/test-cases/acn-wire/010_decode_test.adb" "$out/decode_test.adb"
        (cd "$out" && gnatmake -q -gnat2012 $gnata -gnateDACN_V2=$v2 decode_test.adb && ./decode_test)
        echo "acn-wire 010 (Ada) $mode $gnata OK"
    done
done

# An ACN specification of the contents at the site of a CONTAINING (009.asn1): encoded as specified, with and without --acn-v2 (Issues 134, 513)
for variant in emb fix bits bits12 emb6 narrow ext ext_same same; do
    for mode in "" "--acn-v2"; do
        run_066_driver "$work/acn009$variant$mode" "009_$variant" ACN_WIRE_SITE_SPEC "$mode" "" "$root/test-cases/acn-wire/009.asn1" \
            "$root/test-cases/acn-wire/009_$variant.acn"
    done
done
}

part_acn_013_017() {
# An embedded-length / fixed-size CONTAINING whose ACN specification (at the site or on the CONTAINING type assignment)
# overrides the encoding of the contents encodes them as specified (Issue 135, --acn-v2: before, the region's sizes
# followed the specification but the code called T's own function; the embedded forms wrote a length outside their
# range; without --acn-v2 Issue 513, see 009). Controls with unchanged bytes: present-when only, an external size.
# C with ASan / UBSan, Ada with and without -gnata.
for mode in "" "--acn-v2"; do
    out=$work/acn013$mode
    mkdir "$out"
    run_compiler -c -ACN $mode -equal -o "$out" "$root/test-cases/acn-wire/013.asn1" "$root/test-cases/acn-wire/013.acn"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/acn-wire/013_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "acn-wire 013 $mode OK"
    for gnata in "" "-gnata"; do
        out=$work/acn013ada$mode$gnata
        mkdir "$out"
        run_compiler -Ada -ACN $mode -equal -o "$out" "$root/test-cases/acn-wire/013.asn1" "$root/test-cases/acn-wire/013.acn"
        cp "$root/test-cases/acn-wire/013_wire_test.adb" "$out/wire_test.adb"
        (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
        echo "acn-wire 013 (Ada) $mode $gnata OK"
    done
done

# The contents of a CONTAINING are encoded by the referenced type assignment's functions, also when it shares another
# type's typedef (an alias with an ACN specification of its own, a WITH COMPONENTS subtype; Issue 138: before, the call
# and its buffer followed the typedef, --acn-v2 wrote another encoding, legacy rejected the sites). Legacy and
# --acn-v2; C with ASan / UBSan into buffers of exactly REQUIRED_BYTES, Ada with and without -gnata.
for mode in "" "--acn-v2"; do
    out=$work/acn014$mode
    mkdir "$out"
    run_compiler -c -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/014.asn1" "$root/test-cases/acn-wire/014.acn"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/acn-wire/014_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "acn-wire 014 $mode OK"
    for gnata in "" "-gnata"; do
        out=$work/acn014ada$mode$gnata
        mkdir "$out"
        run_compiler -Ada -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/014.asn1" \
            "$root/test-cases/acn-wire/014.acn"
        cp "$root/test-cases/acn-wire/014_wire_test.adb" "$out/wire_test.adb"
        (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
        echo "acn-wire 014 (Ada) $mode $gnata OK"
    done
done

# The REQUIRED_BITS of an --acn-v2 OCTET STRING region around a CHOICE count its padding to whole octets (Issue 141:
# before, the C encoder of a maximal value wrote one octet past a buffer of REQUIRED_BYTES). C built with -DNDEBUG (the
# runtime's assert would stop first) and ASan / UBSan, Ada with and without -gnata. --acn-v2 only.
out=$work/acn015
mkdir "$out"
run_compiler -c -ACN --acn-v2 -equal -o "$out" "$root/test-cases/acn-wire/015.asn1" "$root/test-cases/acn-wire/015.acn"
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -DNDEBUG -fsanitize=address,undefined -fno-sanitize-recover=undefined \
    -I "$out" "$out"/*.c "$root/test-cases/acn-wire/015_wire_test.c" -o "$out/wire_test"
"$out/wire_test"
echo "acn-wire 015 OK"
for gnata in "" "-gnata"; do
    out=$work/acn015ada$gnata
    mkdir "$out"
    run_compiler -Ada -ACN --acn-v2 -equal -o "$out" "$root/test-cases/acn-wire/015.asn1" "$root/test-cases/acn-wire/015.acn"
    cp "$root/test-cases/acn-wire/015_wire_test.adb" "$out/wire_test.adb"
    (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
    echo "acn-wire 015 (Ada) $gnata OK"
done

# The REQUIRED_BITS of a type with a WITH COMPONENT(S) site / subtype that narrows a string (ACN default encoding) or a
# BIT STRING (uPER) count what the encoder writes (Issue 168, Issue 92: before, the narrowed sizes, smaller than the
# length field of the PER-visible range that the encoder writes; the C encoders of valid values wrote past a buffer of
# REQUIRED_BYTES, the Ada encoders raised). Bytes unchanged by the fix, REQUIRED_BITS pinned, uPER and ACN. Legacy and
# --acn-v2; C built with -DNDEBUG and ASan / UBSan into buffers of exactly REQUIRED_BYTES, Ada with and without -gnata.
for mode in "" "--acn-v2"; do
    out=$work/acn016$mode
    mkdir "$out"
    run_compiler -c -uPER -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/016.asn1" \
        "$root/test-cases/acn-wire/016.acn"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -DNDEBUG -fsanitize=address,undefined \
        -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/016_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "acn-wire 016 $mode OK"
    for gnata in "" "-gnata"; do
        out=$work/acn016ada$mode$gnata
        mkdir "$out"
        run_compiler -Ada -uPER -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/016.asn1" \
            "$root/test-cases/acn-wire/016.acn"
        cp "$root/test-cases/acn-wire/016_wire_test.adb" "$out/wire_test.adb"
        (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
        echo "acn-wire 016 (Ada) $mode $gnata OK"
    done
done

# The ACN decoder of a default-encoding IA5String / NumericString that a WITH COMPONENT(S) constraint narrows rejects a
# length above the narrowed maximum right after the length field (Issue 171: before, it read that many characters, past
# REQUIRED_BITS: Ada failed contracts under -gnata, C failed later with another code), and the Ada value-set check of a
# BIT / OCTET STRING whose typedef allows length 0 no longer violates the RTL precondition (Issue 172). Rows decoded from
# buffers of exactly REQUIRED_BYTES: result, error code and bit position pinned (C = Ada), valid rows re-encoded
# byte-exact. Legacy and --acn-v2; C built with -DNDEBUG and ASan / UBSan, Ada with and without -gnata.
for mode in "" "--acn-v2"; do
    out=$work/acn017$mode
    mkdir "$out"
    run_compiler -c -uPER -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/017.asn1" \
        "$root/test-cases/acn-wire/017.acn"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -DNDEBUG -fsanitize=address,undefined \
        -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/017_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "acn-wire 017 $mode OK"
    for gnata in "" "-gnata"; do
        out=$work/acn017ada$mode$gnata
        mkdir "$out"
        run_compiler -Ada -uPER -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/017.asn1" \
            "$root/test-cases/acn-wire/017.acn"
        cp "$root/test-cases/acn-wire/017_wire_test.adb" "$out/wire_test.adb"
        (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
        echo "acn-wire 017 (Ada) $mode $gnata OK"
    done
done
}

part_acn_018_023() {
# The ACN side of Issue 173: the default ACN encoding of a type assignment with such a range (its uPER body), the length
# fields of OCTET / BIT STRING / SEQUENCE OF / ASCII strings narrowed by SIZE(MIN..m) at a WITH COMPONENTS site (1..m,
# was m..max), SIZE(0..MAX) at a site (was "infinite size"), ACN specs that fit the corrected range (were rejected), and
# a default-encoding string narrowed at a site (REQUIRED_BITS, decoder rejects a length above m). Byte-exact, legacy and
# --acn-v2; C with -DNDEBUG and ASan / UBSan into buffers of exactly REQUIRED_BYTES, Ada plain and with -gnata.
for mode in "" "--acn-v2"; do
    out=$work/acn019$mode
    mkdir "$out"
    run_compiler -c -uPER -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/019.asn1" \
        "$root/test-cases/acn-wire/019.acn"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -DNDEBUG -fsanitize=address,undefined \
        -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/019_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "acn-wire 019 $mode OK"
    for gnata in "" "-gnata"; do
        out=$work/acn019ada$mode$gnata
        mkdir "$out"
        run_compiler -Ada -uPER -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/019.asn1" \
            "$root/test-cases/acn-wire/019.acn"
        cp "$root/test-cases/acn-wire/019_wire_test.adb" "$out/wire_test.adb"
        (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
        echo "acn-wire 019 (Ada) $mode $gnata OK"
    done
done

# Validators of constraints at the composite level (Issue 174): the Ada validator of a WITH COMPONENT on a SEQUENCE OF
# checked nothing (the encoders then wrote past a stream of REQUIRED_BYTES where the narrowing narrows the elements'
# sizes, or encoded the invalid value); a union whose second operand is such a loop or an OPTIONAL child check rejected
# values valid by that operand (C and Ada); a loop combined with an expression and a value-set string longer than the
# maximum did not compile in Ada (Issue 183). Invalid values rejected by IsConstraintValid, the uPER / ACN encoders and
# the decoders with the constraint's error code, valid values byte-exact; legacy and --acn-v2; C with -DNDEBUG and
# ASan / UBSan into buffers of exactly REQUIRED_BYTES, Ada plain (+ the package alone with -gnatwa -gnatwe), with
# -gnata, and with -gnatp + ASan (guard regions around each encoder's stream).
for mode in "" "--acn-v2"; do
    out=$work/acn018$mode
    mkdir "$out"
    run_compiler -c -uPER -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/018.asn1"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -DNDEBUG -fsanitize=address,undefined \
        -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/018_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "acn-wire 018 $mode OK"
    for gnat in "" "-gnata" "-gnatp"; do
        out=$work/acn018ada$mode$gnat
        mkdir "$out"
        run_compiler -Ada -uPER -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/018.asn1"
        cp "$root/test-cases/acn-wire/018_wire_test.adb" "$out/wire_test.adb"
        if [ "$gnat" = -gnatp ]; then
            (cd "$out" && gnatmake -q -gnat2012 -gnatp -g wire_test.adb -cargs -fsanitize=address \
                -largs -fsanitize=address && if [ "$(ulimit -s)" = unlimited ]; then ulimit -s 524288; fi && ./wire_test)
        else
            if [ -z "$gnat" ]; then
                # the generated package alone, with the warnings of the -atc builds as errors (an alphabet function
                # nothing calls, -gnatwu)
                (cd "$out" && gcc -c -gnat2012 -gnatwa -gnatwe acn_wire_with_component.adb)
            fi
            (cd "$out" && gnatmake -q -gnat2012 $gnat wire_test.adb && ./wire_test)
        fi
        echo "acn-wire 018 (Ada) $mode $gnat OK"
    done
done

# The final validity check of a C decoder rejects a value the decoding accepts (cycle 15j): a null-terminated ACN
# IA5String with SIZE (3 .. 8) whose terminator comes after fewer than 3 characters decodes without error, and the
# validator called at the end of the decoder returns FALSE with the constraint's code (Name_ACN_Decode: ERR_NAME; Msg,
# an inline component that only Msg_ACN_Decode's own check rejects: ERR_MSG_TEXT); a decode that fails keeps its own
# code (the validator runs only after a successful decode). Result, error code and stream position pinned per row;
# legacy and --acn-v2, ASan / UBSan.
for mode in "" "--acn-v2"; do
    out=$work/acn020$mode
    mkdir "$out"
    run_compiler -c -ACN $mode -o "$out" "$root/test-cases/acn-wire/020.asn1" "$root/test-cases/acn-wire/020.acn"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/acn-wire/020_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "acn-wire 020 $mode OK"
done

# The ACN minimum size of a SEQUENCE OF without an ACN size property is the minimum count times the element's minimum
# size (Issue 208: before, the element's maximum). CONTAINING regions of such contents: the embedded length range (R6 /
# B1: 1..6 octets / 5..41 bits, was 3..6 / 21..41), FIXED regions of fixed-count contents that vary (R5, N1: now an
# embedded length), and an --acn-v2 external-size region that took its contents as whole octets (E3). Byte-exact from
# bit 0 and bit 3, REQUIRED_BITS and end positions pinned, regions above the new maximum rejected (error code and
# position); legacy and --acn-v2; C with -DNDEBUG and ASan / UBSan into buffers of exactly the octets needed, Ada plain
# and with -gnata.
for mode in "" "--acn-v2"; do
    out=$work/acn021$mode
    mkdir "$out"
    run_compiler -c -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/021.asn1" "$root/test-cases/acn-wire/021.acn"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -DNDEBUG -fsanitize=address,undefined \
        -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/021_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "acn-wire 021 $mode OK"
    for gnata in "" "-gnata"; do
        out=$work/acn021ada$mode$gnata
        mkdir "$out"
        run_compiler -Ada -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/021.asn1" "$root/test-cases/acn-wire/021.acn"
        cp "$root/test-cases/acn-wire/021_wire_test.adb" "$out/wire_test.adb"
        (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
        echo "acn-wire 021 (Ada) $mode $gnata OK"
    done
done

# Encoders into buffers that are too short (cycle 15k): the C runtime writes are bound-checked, a write that does not
# fit writes nothing and the encoder returns FALSE with ERR_BITSTREAM_OVERFLOW (-1), the position inside the buffer.
# Every shorter buffer from start bits 0 .. 7 between guard bytes, rows with positions worked out by hand, the full
# encodings byte-exact, the bits a short buffer holds equal to the start of the encoding (the stream freezes at the first
# refused write, also for the byte writers and the alignments: Fz / Fb / Fw / Fd; -DWIRE_ACNV2 names the types that
# write a value again at a saved position) (uPER and ACN, legacy and
# --acn-v2): with -DNDEBUG and ASan / UBSan (also -wordSize 4), with
# assertions on (a short buffer must not stop the program), with ASN1SCC_STREAMING (no push callback; with one, chunk
# buffers of 1 .. 10 bytes giving the plain encoding, and the write functions at the end of a chunk), and the opt-out
# ASN1SCC_UNCHECKED_WRITES (full buffers only).
for mode in "" "--acn-v2"; do
    for ws in 8 4; do
        out=$work/acn022$mode$ws
        mkdir "$out"
        run_compiler -c -uPER -ACN $mode -wordSize $ws -o "$out" "$root/test-cases/acn-wire/022.asn1" \
            "$root/test-cases/acn-wire/022.acn"
        if [ $ws = 8 ]; then
            builds="ndebug asserts streaming unchecked"
        else
            builds=ndebug
        fi
        for b in $builds; do
            case $b in
                ndebug) flags="-DNDEBUG -fsanitize=address,undefined -fno-sanitize-recover=undefined" ;;
                asserts) flags="-fsanitize=address,undefined -fno-sanitize-recover=undefined" ;;
                streaming) flags="-DNDEBUG -DASN1SCC_STREAMING -fsanitize=address,undefined -fno-sanitize-recover=undefined" ;;
                unchecked) flags="-DNDEBUG -DASN1SCC_UNCHECKED_WRITES" ;;
            esac
            if [ -n "$mode" ]; then
                flags="$flags -DWIRE_ACNV2"
            fi
            cc -std=c11 -pedantic-errors -Wall -Wextra -Werror $flags -I "$out" "$out"/*.c \
                "$root/test-cases/acn-wire/022_wire_test.c" -o "$out/wire_test_$b" -lm
            "$out/wire_test_$b"
            echo "acn-wire 022 $mode ws$ws $b OK"
        done
    done
done

# A determinant shared by several consumers (cycle 15k, --acn-v2): after a refused write the region length computed from
# positions disagrees with the other element's, and the encoder returns its own error code with the overflow member of
# the BitStream set (the authoritative test for a short buffer). -DNDEBUG + ASan / UBSan, assertions on, the opt-out.
out=$work/acn023
mkdir "$out"
run_compiler -c -ACN --acn-v2 -o "$out" "$root/test-cases/acn-wire/023.asn1" "$root/test-cases/acn-wire/023.acn"
for b in ndebug asserts unchecked; do
    case $b in
        ndebug) flags="-DNDEBUG -fsanitize=address,undefined -fno-sanitize-recover=undefined" ;;
        asserts) flags="-fsanitize=address,undefined -fno-sanitize-recover=undefined" ;;
        unchecked) flags="-DNDEBUG -DASN1SCC_UNCHECKED_WRITES" ;;
    esac
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror $flags -I "$out" "$out"/*.c \
        "$root/test-cases/acn-wire/023_wire_test.c" -o "$out/wire_test_$b" -lm
    "$out/wire_test_$b"
    echo "acn-wire 023 --acn-v2 $b OK"
done
}

part_acn_024_026() {
# C string values without their terminating NUL (cycle 15n): an IA5String SIZE (0 .. N) is a char[N + 1] that a user
# can fill with N + 1 characters. The validators (SIZE, FROM before / after SIZE, a subtype on a wider array), the
# uPER / ACN (uPER-like, ASCII internal length, external size field, null-terminated, size field passed to a reference:
# --acn-v2 PatchDet) / XER encoders (checked: rejected with the validator's code; unchecked: bounded encodings pinned
# byte by byte, XER refused) and Equal never read past the array: rows with a marker component after the filled one
# (ASan cannot see a read inside the struct) and rows where the filled string ends an exact heap block. Legacy and
# --acn-v2, ASan / UBSan with assertions on, with -DNDEBUG, and with -DASN1SCC_UNCHECKED_WRITES (rows that encode values
# without NUL unchecked into buffers of exactly REQUIRED_BYTES: the encoders write at most the maximum number of
# characters; Sub's encoders read at most its own maximum of a wider array).
for mode in "" "--acn-v2"; do
    out=$work/acn024$mode
    mkdir "$out"
    run_compiler -c -uPER -ACN -XER -equal $mode -o "$out" "$root/test-cases/acn-wire/024.asn1" \
        "$root/test-cases/acn-wire/024.acn"
    for b in asserts ndebug unchecked; do
        case $b in
            asserts) flags="-fsanitize=address,undefined -fno-sanitize-recover=undefined" ;;
            ndebug) flags="-DNDEBUG -fsanitize=address,undefined -fno-sanitize-recover=undefined" ;;
            unchecked) flags="-DNDEBUG -DASN1SCC_UNCHECKED_WRITES -fsanitize=address,undefined -fno-sanitize-recover=undefined" ;;
        esac
        cc -std=c11 -pedantic-errors -Wall -Wextra -Werror $flags -I "$out" "$out"/*.c \
            "$root/test-cases/acn-wire/024_wire_test.c" -o "$out/wire_test_$b"
        "$out/wire_test_$b"
        echo "acn-wire 024 $mode $b OK"
    done
done

# A WITH COMPONENTS that reaches a CHOICE through an outer WITH COMPONENT(S) (Issue 246, ACN wire change): ALWAYS ABSENT
# alternatives get no index value and no arm, a pushed SIZE fixes an alternative's length, as for the alias form (nested
# mark, three levels, CHOICE in CHOICE, SEQUENCE OF element, renumbered selectors, a union that excludes one alternative
# in every branch, a CONTAINING region around a shrunk type, an ENUMERATED / present-when / size determinant). Bytes,
# REQUIRED_BITS and end positions pinned from bit 0 and bit 3, round trips; values and streams selecting an ABSENT
# alternative rejected (error code and position; --acn-v2 numbers via -DWIRE_ACNV2 / the Ada argument). Legacy and
# --acn-v2; C with -DNDEBUG and ASan / UBSan into buffers of exactly the octets needed, Ada plain and with -gnata (the
# same rows: C and Ada write the same bytes).
for mode in "" "--acn-v2"; do
    out=$work/acn025$mode
    mkdir "$out"
    run_compiler -c -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/025.asn1" "$root/test-cases/acn-wire/025.acn"
    v2flag=
    [ -n "$mode" ] && v2flag=-DWIRE_ACNV2
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -DNDEBUG -fsanitize=address,undefined $v2flag \
        -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/025_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "acn-wire 025 $mode OK"
    for gnata in "" "-gnata"; do
        out=$work/acn025ada$mode$gnata
        mkdir "$out"
        run_compiler -Ada -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/025.asn1" "$root/test-cases/acn-wire/025.acn"
        cp "$root/test-cases/acn-wire/025_wire_test.adb" "$out/wire_test.adb"
        (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test $mode)
        echo "acn-wire 025 (Ada) $mode $gnata OK"
    done
done
# Contents of 0 ACN bits in a CONTAINING (Issue 246): when an outer WITH COMPONENTS pushed into a CHOICE leaves it only
# its NULL alternative, legacy rejects the CONTAINING (its code sized a buffer of 0 octets and did not build: C
# zero-size array under -pedantic, Ada BitStream_init (0)); --acn-v2 builds (C strict, Ada -gnata). Contents that are
# 0 bits by themselves (the alias form, a NULL, CHOICE { b NULL }) keep master's legacy code: generated, C builds
# without -pedantic as the generated Makefile does. (Files directly in acn-wire/: asn1python/tools/check_generated_code.sh
# generates the first grammar of every directory two levels below test-cases/ in legacy ACN.)
f=025_zero_push
out=$work/acn025zero$f
mkdir "$out"
if run_compiler -c -ACN -o "$out" "$root/test-cases/acn-wire/$f.asn1" 2>"$out/stderr.txt"; then
    echo "acn-wire $f FAILED: accepted"
    exit 1
fi
if ! sed "s|^.*/||" "$out/stderr.txt" | \
    grep -qxF "$f.asn1:7:51: error: the contents of this CONTAINING region (W3) have an ACN encoding of 0 bits; not supported without --acn-v2"; then
    echo "acn-wire $f FAILED, got:"
    cat "$out/stderr.txt"
    exit 1
fi
for f in 025_zero_push 025_zero_alias 025_zero_null 025_zero_onealt; do
    out=$work/acn025zerov2$f
    mkdir "$out" "$out/c" "$out/ada"
    run_compiler -c -ACN --acn-v2 -o "$out/c" "$root/test-cases/acn-wire/$f.asn1"
    (cd "$out/c" && cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -c ./*.c)
    run_compiler -Ada -ACN --acn-v2 -o "$out/ada" "$root/test-cases/acn-wire/$f.asn1"
    (cd "$out/ada" && gnatmake -q -c -gnat2012 -gnata -gnatwe ./*.adb)
    echo "acn-wire $f: --acn-v2 builds OK"
done
for f in 025_zero_alias 025_zero_null 025_zero_onealt; do
    out=$work/acn025zeroleg$f
    mkdir "$out"
    run_compiler -c -ACN -o "$out" "$root/test-cases/acn-wire/$f.asn1"
    (cd "$out" && cc -std=c11 -Wall -Wextra -Werror -c ./*.c)
    echo "acn-wire $f: legacy generates and builds (C, no -pedantic) OK"
done

# A decode part that holds a value assigned without a read (one-item ENUMERATED, one-value INTEGER, a one-value
# reference, an ACN inserted one-item ENUMERATED field, also an --acn-v2 deferred one) behind a word / dword alignment
# can fail (q/issues.md Issue 301, cycle 15q): the check after it stays, so a stream that ends before the boundary is
# rejected by the alignment (ERR_INSUFFICIENT_DATA, position at the boundary) and not accepted by the part after it (a
# one-value INTEGER, a NULL type assignment's decoder); the uPER row: a component a WITH COMPONENTS makes ABSENT that
# the uPER decoder still reads when its presence bit is set. Result, error code and position pinned per row, from a
# value struct a valid decode filled; legacy and --acn-v2, ASan / UBSan.
for mode in "" "--acn-v2"; do
    out=$work/acn026$mode
    mkdir "$out"
    run_compiler -c -uPER -ACN $mode -o "$out" "$root/test-cases/acn-wire/026.asn1" "$root/test-cases/acn-wire/026.acn"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/acn-wire/026_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "acn-wire 026 $mode OK"
done
}

part_acn_027_028() {
# An ACN inserted field with align-to-next (byte / word / dword) that --acn-v2 defers to InitDet / PatchDet (a field
# passed to a reference, a size / CHOICE determinant / present-when flag consumed inside a referenced type, a CONTAINING
# external size, an OPTIONAL holder, a SEQUENCE OF element, and with --acn-v2 a field exposed upward, 027up): the
# --acn-v2 encoder dropped the alignment that its decoder applies (Issue 302); an aligned field of an INTEGER type
# (uPER-like) was not deferred at all and its encoder always failed. Bytes and end positions from start bits 0, 3, 11,
# 19, and 5 / 13 / 29 where the field starts on its boundary (legacy's bytes), round trips, the same success into
# buffers of exactly the octets used, every shorter buffer FALSE with ERR_BITSTREAM_OVERFLOW and the position pinned
# (C, -DNDEBUG + ASan / UBSan); Ada plain and with -gnata. Such INTEGER fields with a negative lower bound (Ada did not compile
# the PatchDet value `x - -1`); MA / MB / MS had a mapping-function, which is an error on them since cycle fe1 (Issue 476:
# 00-ExpectToFail/061). The generated code is pinned too, since an alignment
# applied twice writes the same bytes: per aligned field one encoder alignment (in --acn-v2 directly before its
# InitDet) and one decoder alignment, and one padding row per aligned field in the ICD.
align027_check() {
    # align027_check FILE.c ENC DEC INITDET
    e=$(grep -cE 'Acn_AlignToNext(Byte|Word|DWord)\(pBitStrm, TRUE\);' "$1" || true)
    d=$(grep -cE 'Acn_Dec_AlignToNextByte\(pBitStrm\);|Acn_AlignToNext(Word|DWord)\(pBitStrm, FALSE\);' "$1" || true)
    i=$(grep -A1 -E 'Acn_AlignToNext(Byte|Word|DWord)\(pBitStrm, TRUE\);' "$1" | grep -c 'Acn_InitDet_' || true)
    if [ "$e $d $i" != "$2 $3 $4" ]; then
        echo "acn-wire 027 FAILED: $1: encoder / decoder alignments, before InitDet: $e $d $i, expected $2 $3 $4"
        exit 1
    fi
}
align027_check_ada() {
    # align027_check_ada FILE.adb ALL INITDET
    a=$(grep -c -- '--align to next' "$1" || true)
    i=$(grep -A4 -- '--align to next' "$1" | grep -c 'Acn_InitDet_' || true)
    if [ "$a $i" != "$2 $3" ]; then
        echo "acn-wire 027 FAILED: $1: alignments, before InitDet: $a $i, expected $2 $3"
        exit 1
    fi
}
for mode in "" "--acn-v2"; do
    out=$work/acn027$mode
    mkdir "$out"
    if [ -n "$mode" ]; then
        # 027up: 'determines a field outside type' warnings on stderr
        run_compiler -c -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/027.asn1" \
            "$root/test-cases/acn-wire/027.acn" "$root/test-cases/acn-wire/027up.asn1" \
            "$root/test-cases/acn-wire/027up.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
        v2flag=-DWIRE_ACNV2
        align027_check "$out/027.c" 13 13 13
        align027_check "$out/027up.c" 3 3 3
    else
        run_compiler -c -ACN -equal -o "$out" "$root/test-cases/acn-wire/027.asn1" "$root/test-cases/acn-wire/027.acn"
        v2flag=
        align027_check "$out/027.c" 13 13 0
    fi
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -DNDEBUG -fsanitize=address,undefined $v2flag \
        -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/027_wire_test.c" \
        -o "$out/wire_test"
    "$out/wire_test"
    echo "acn-wire 027 $mode OK"
    mkdir "$out/icd"
    run_compiler -c -ACN $mode -icdAcn "$out/icd/icd.html" -o "$out/icd" "$root/test-cases/acn-wire/027.asn1" \
        "$root/test-cases/acn-wire/027.acn"
    p=$(grep -o "Padding inserted by the ACN 'align-to-next" "$out/icd/icd_new.html" | wc -l)
    if [ "$p" -ne 14 ]; then
        echo "acn-wire 027 $mode FAILED: $p padding rows in the ICD, expected 14"
        exit 1
    fi
    for gnata in "" "-gnata"; do
        out=$work/acn027ada$mode$gnata
        mkdir "$out"
        run_compiler -Ada -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/027.asn1" "$root/test-cases/acn-wire/027.acn"
        if [ -n "$mode" ]; then
            align027_check_ada "$out/acn_wire_deferred_align.adb" 26 13
        else
            align027_check_ada "$out/acn_wire_deferred_align.adb" 26 0
        fi
        cp "$root/test-cases/acn-wire/027_wire_test.adb" "$out/wire_test.adb"
        (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
        echo "acn-wire 027 (Ada) $mode $gnata OK"
        if [ -n "$mode" ]; then
            out=$work/acn027upada$gnata
            mkdir "$out"
            run_compiler -Ada -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/027up.asn1" \
                "$root/test-cases/acn-wire/027up.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
            align027_check_ada "$out/acn_wire_deferred_align_up.adb" 6 3
            cp "$root/test-cases/acn-wire/027up_wire_test.adb" "$out/wire_test.adb"
            (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
            echo "acn-wire 027up (Ada) $mode $gnata OK"
        fi
    done
done

# Issue 307: an align-to-next inside the contents of an OCTET / BIT STRING CONTAINING counts from the first bit of the
# contents (legacy: a stream of their own; --acn-v2 runs them in place and sets BitStream.alignOrigin /
# Bitstream.Align_Origin around them). 028: shapes legacy also builds, legacy's bytes in both modes (both mode rows of
# 028_wire_test.c / .adb); 028v2 (--acn-v2 only): CHOICE regions (origin at the selected alternative's contents; the
# CHOICE's own and the alternatives' site alignments stay in the enclosing coordinates), contents with an ACN
# parameter, a site that overrides the contents' encoding, and an encode failing inside the contents (the origin is
# restored on every exit). C: -DNDEBUG + ASan / UBSan, assertions on, ASN1SCC_STREAMING (no push callback) and the
# opt-out ASN1SCC_UNCHECKED_WRITES (full buffers only); Ada plain and -gnata. The generated code is pinned too: per
# file the number of origin restores in the region templates (acn_saved_origin) and around the calls of specialised
# functions that run contents inline (acn_contents_origin), and as many sets (legacy: none), so that a template that
# forgets one is seen also where the bytes cannot show it.
origin028_check() {
    # origin028_check FILE.c SAVED CONTENTS
    s=$(grep -c 'alignOrigin = acn_saved_origin;' "$1" || true)
    c=$(grep -c 'alignOrigin = acn_contents_origin;' "$1" || true)
    t=$(grep -c 'alignOrigin = (int)((pBitStrm->currentByte \* 8L + pBitStrm->currentBit) % 32);' "$1" || true)
    if [ "$s $c $t" != "$2 $3 $(($2 + $3))" ]; then
        echo "acn-wire 028 FAILED: $1: origin restores / sets: $s $c $t, expected $2 $3 $(($2 + $3))"
        exit 1
    fi
}
origin028_check_ada() {
    # origin028_check_ada FILE.adb SAVED CONTENTS
    s=$(grep -c 'Align_Origin := acn_saved_origin;' "$1" || true)
    c=$(grep -c 'Align_Origin := acn_contents_origin;' "$1" || true)
    t=$(grep -c 'Align_Origin := bs.Current_Bit_Pos mod 32;' "$1" || true)
    if [ "$s $c $t" != "$2 $3 $(($2 + $3))" ]; then
        echo "acn-wire 028 FAILED: $1: origin restores / sets: $s $c $t, expected $2 $3 $(($2 + $3))"
        exit 1
    fi
}
# --acn-v2 encoding into a streaming chunk buffer with a push callback (cycles i307 review F1, s2): every chunk size
# 1 .. 20 octets (malloc'ed, ASan), two push callbacks (zeroed in place, new zeroed buffer). An alignment counts from
# the start of the message and passes each chunk end with a push; a value written again after the data that follows it
# (determinant, region length) is refused (FALSE, ERR_BITSTREAM_OVERFLOW, overflow, frozen stream) exactly when a chunk
# was pushed in between (model in 028s_stream_test.c), else the bytes are the plain encoding. With and without NDEBUG.
out=$work/acn028s
mkdir "$out"
run_compiler -c -ACN --acn-v2 -o "$out" "$root/test-cases/acn-wire/028s.asn1" "$root/test-cases/acn-wire/028s.acn"
for ndebug in -DNDEBUG ""; do
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror $ndebug -DASN1SCC_STREAMING -fsanitize=address,undefined \
        -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/028s_stream_test.c" \
        -o "$out/stream_test"
    "$out/stream_test" >"$out/stream_test.txt" || { cat "$out/stream_test.txt"; exit 1; }
done
echo "acn-wire 028s --acn-v2 streaming OK"

# The runtime pruning drops the origin helper (Acn_AlignToNextFromOrigin), with the alignment functions that call it,
# from an output without any alignment (acn-wire/001), and keeps it with them in 028's output.
out=$work/acn028prune
mkdir "$out"
run_compiler -c -ACN --acn-v2 -o "$out" "$root/test-cases/acn-wire/001.asn1" "$root/test-cases/acn-wire/001.acn"
if grep -q 'Acn_AlignToNext' "$out/asn1crt_encoding_acn.c" "$out/asn1crt_encoding_acn.h"; then
    echo "acn-wire 028 FAILED: an alignment function is left in the pruned runtime of a grammar without alignment"
    exit 1
fi
for mode in "" "--acn-v2"; do
    out=$work/acn028$mode
    mkdir "$out"
    if [ -n "$mode" ]; then
        run_compiler -c -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/028.asn1" \
            "$root/test-cases/acn-wire/028.acn" "$root/test-cases/acn-wire/028v2.asn1" "$root/test-cases/acn-wire/028v2.acn"
        v2flag=-DWIRE_ACNV2
        origin028_check "$out/028.c" 18 10
        origin028_check "$out/028v2.c" 2 26
    else
        run_compiler -c -ACN -equal -o "$out" "$root/test-cases/acn-wire/028.asn1" "$root/test-cases/acn-wire/028.acn"
        v2flag=
        origin028_check "$out/028.c" 0 0
    fi
    if [ "$(grep -c '^flag Acn_AlignToNextFromOrigin(' "$out/asn1crt_encoding_acn.c")" != 1 ]; then
        echo "acn-wire 028 $mode FAILED: Acn_AlignToNextFromOrigin missing from the pruned runtime"
        exit 1
    fi
    for b in ndebug asserts streaming unchecked; do
        case $b in
            ndebug) flags="-DNDEBUG -fsanitize=address,undefined -fno-sanitize-recover=undefined" ;;
            asserts) flags="-fsanitize=address,undefined -fno-sanitize-recover=undefined" ;;
            streaming) flags="-DNDEBUG -DASN1SCC_STREAMING -fsanitize=address,undefined -fno-sanitize-recover=undefined" ;;
            unchecked) flags="-DNDEBUG -DASN1SCC_UNCHECKED_WRITES" ;;
        esac
        cc -std=c11 -pedantic-errors -Wall -Wextra -Werror $flags $v2flag -I "$out" "$out"/*.c \
            "$root/test-cases/acn-wire/028_wire_test.c" -o "$out/wire_test_$b"
        "$out/wire_test_$b"
        echo "acn-wire 028 $mode $b OK"
    done
    for gnata in "" "-gnata"; do
        out=$work/acn028ada$mode$gnata
        mkdir "$out"
        run_compiler -Ada -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/028.asn1" "$root/test-cases/acn-wire/028.acn"
        if [ -n "$mode" ]; then
            origin028_check_ada "$out/acn_wire_align_origin.adb" 18 10
        else
            origin028_check_ada "$out/acn_wire_align_origin.adb" 0 0
        fi
        cp "$root/test-cases/acn-wire/028_wire_test.adb" "$out/wire_test.adb"
        (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
        echo "acn-wire 028 (Ada) $mode $gnata OK"
        if [ -n "$mode" ]; then
            out=$work/acn028v2ada$gnata
            mkdir "$out"
            run_compiler -Ada -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/028v2.asn1" \
                "$root/test-cases/acn-wire/028v2.acn"
            origin028_check_ada "$out/acn_wire_align_origin_v2.adb" 2 26
            cp "$root/test-cases/acn-wire/028v2_wire_test.adb" "$out/wire_test.adb"
            (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
            echo "acn-wire 028v2 (Ada) $mode $gnata OK"
        fi
    done
done
}

part_acn_029() {
# Issue 310: an ACN inserted field of an ENUMERATED / IA5String / INTEGER type assignment whose ACN spec has
# align-to-next, written with an empty property list (`k En2 []`), takes the type assignment's alignment (legacy and
# --acn-v2), and so does a field with properties of its own (Issue 471, TEown / TIown; before
# Issue 310, ENUMERATED / IA5String fields counted the padding in their sizes only, INTEGER fields ignored it).
# Exact oracle: the generated C and Ada of 029.acn equal those of 029_explicit.acn (the alignment written at each such
# field); plus the rows of 029_wire_test.c / .adb (bytes of the explicit grammar on the compiler before the fix), the
# REQUIRED_BITS of the INTEGER-field types, the number of alignments in the generated code (an alignment applied twice
# writes the same bytes) and the padding rows of the ICD.
align029_check() {
    # align029_check FILE.c ENC DEC
    e=$(grep -cE 'Acn_AlignToNext(Byte|Word|DWord)\(pBitStrm, TRUE\);' "$1" || true)
    d=$(grep -cE 'Acn_Dec_AlignToNextByte\(pBitStrm\);|Acn_AlignToNext(Word|DWord)\(pBitStrm, FALSE\);' "$1" || true)
    if [ "$e $d" != "$2 $3" ]; then
        echo "acn-wire 029 FAILED: $1: encoder / decoder alignments: $e $d, expected $2 $3"
        exit 1
    fi
}
for mode in "" "--acn-v2"; do
    out=$work/acn029$mode
    mkdir "$out" "$out/x"
    run_compiler -c -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/029.asn1" "$root/test-cases/acn-wire/029.acn"
    run_compiler -c -ACN -equal $mode -o "$out/x" "$root/test-cases/acn-wire/029.asn1" \
        "$root/test-cases/acn-wire/029_explicit.acn"
    for f in "$out"/*.c "$out"/*.h; do
        cmp "$f" "$out/x/$(basename "$f")" || { echo "acn-wire 029 $mode FAILED: $f differs from the explicit grammar"; exit 1; }
    done
    for tb in TE:23 TEalias:23 TEown:30 TI:26 TIown:26 TS:36 TD:23 TZ:48 TZD:48 TC:31; do
        grep -qE "^#define ${tb%%:*}_REQUIRED_BITS_FOR_ACN_ENCODING +${tb#*:}\$" "$out/029.h" || {
            echo "acn-wire 029 $mode FAILED: ${tb%%:*}_REQUIRED_BITS_FOR_ACN_ENCODING is not ${tb#*:}"; exit 1; }
    done
    align029_check "$out/029.c" 17 17
    v2flag=
    [ -n "$mode" ] && v2flag=-DWIRE_ACNV2
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -DNDEBUG -fsanitize=address,undefined $v2flag \
        -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/029_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "acn-wire 029 $mode OK"
    mkdir "$out/icd"
    run_compiler -c -ACN $mode -icdAcn "$out/icd/icd.html" -o "$out/icd" "$root/test-cases/acn-wire/029.asn1" \
        "$root/test-cases/acn-wire/029.acn"
    p=$(grep -o "Padding inserted by the ACN 'align-to-next" "$out/icd/icd_new.html" | wc -l)
    if [ "$p" -ne 19 ]; then
        echo "acn-wire 029 $mode FAILED: $p padding rows in the ICD, expected 19"
        exit 1
    fi
    for gnata in "" "-gnata"; do
        out=$work/acn029ada$mode$gnata
        mkdir "$out" "$out/x"
        run_compiler -Ada -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/029.asn1" "$root/test-cases/acn-wire/029.acn"
        run_compiler -Ada -ACN -equal $mode -o "$out/x" "$root/test-cases/acn-wire/029.asn1" \
            "$root/test-cases/acn-wire/029_explicit.acn"
        for f in "$out"/*.ad?; do
            cmp "$f" "$out/x/$(basename "$f")" || { echo "acn-wire 029 $mode FAILED: $f differs from the explicit grammar"; exit 1; }
        done
        cp "$root/test-cases/acn-wire/029_wire_test.adb" "$out/wire_test.adb"
        (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
        echo "acn-wire 029 (Ada) $mode $gnata OK"
    done
done

# Issue 310 on INTEGER type assignments whose only ACN property is the alignment (In3 [align-to-next word], uPER-like
# encoding) and an alias of one (In4 ::= In3): CHOICE determinants (same level, one level down), size determinants
# (same level, through a parameter), inside embedded-length and external-size contents (029b, from the i307 review).
# Exact oracle: the generated code of 029b.acn equals that of 029b_explicit.acn, C (compiled strict) and Ada.
for mode in "" "--acn-v2"; do
    for lang in c Ada; do
        out=$work/acn029b$lang$mode
        mkdir "$out" "$out/x"
        run_compiler -$lang -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/029b.asn1" "$root/test-cases/acn-wire/029b.acn"
        run_compiler -$lang -ACN -equal $mode -o "$out/x" "$root/test-cases/acn-wire/029b.asn1" \
            "$root/test-cases/acn-wire/029b_explicit.acn"
        for f in "$out"/*.*; do
            cmp "$f" "$out/x/$(basename "$f")" || { echo "acn-wire 029b $lang $mode FAILED: $f differs from the explicit grammar"; exit 1; }
        done
    done
    (cd "$work/acn029bc$mode" && cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -c ./*.c)
    echo "acn-wire 029b $mode OK"
done
}

part_acn_030_031() {
# Issue 309 (--acn-v2 only: legacy rejects a field that determines a component outside its type): an ACN field exposed
# upward by a referenced component whose every consumer is absent gets its default (a fallback PatchDet in the function
# that holds the field in a local, at the innermost SEQUENCE holding the producer and every consumer outside it), not
# InitDet's zero placeholder; a producer inside an inline component is patched at all; a direct consumer beside the
# producer inside an inline component is patched from that component's root. Rows of 030_wire_test.c / .adb (bytes,
# rejections with code and position), plus the number of fallback blocks per encoder (C `if (!<ref>.is_set) {`, Ada
# `if not <ref>.Is_Set then`): a fallback emitted twice or in the wrong function writes the same bytes. Top5w's
# fallback must lie inside its OPTIONAL component w (before z is encoded).
fallback030_counts() {
    # fallback030_counts FILE PATTERN-OF-ENCODER PATTERN-OF-FALLBACK: "TYPE:N" per encoder, sorted, one line
    awk -v fn="$2" -v fb="$3" '$0 ~ fn { n = $2; sub(/_ACN_Encode.*/, "", n) } $0 ~ fb { c[n]++ }
        END { for (k in c) print k ":" c[k] }' "$1" | LC_ALL=C sort | tr '\n' ' ' | sed 's/ $//'
}
fallback030="Top12:1 Top2:1 Top3:1 Top3o:1 Top4:1 Top4k:1 Top5:1 Top5w:1 Top9:1 TopA:1 TopL:1 TopN:1"
out=$work/acn030
mkdir "$out"
run_compiler -c -ACN --acn-v2 -equal -o "$out" "$root/test-cases/acn-wire/030.asn1" "$root/test-cases/acn-wire/030.acn" \
    2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
got=$(fallback030_counts "$out/030.c" '^flag [A-Za-z0-9_]+_ACN_Encode[(]' 'if [(]![A-Za-z0-9_]+[.]is_set[)] [{]')
if [ "$got" != "$fallback030" ]; then
    echo "acn-wire 030 FAILED: C fallback blocks per encoder: $got, expected $fallback030"
    exit 1
fi
pos=$(awk '/^flag Top5w_ACN_Encode\(/ { on = 1 } on && /is_set\) \{/ { f = NR } on && /Encode z \*\// { z = NR }
    on && /^}/ { on = 0 } END { print (f && z && f < z) ? "inside" : "outside" }' "$out/030.c")
if [ "$pos" != inside ]; then
    echo "acn-wire 030 FAILED: the fallback of Top5w is not inside its component w"
    exit 1
fi
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -DNDEBUG -fsanitize=address,undefined \
    -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/030_wire_test.c" -o "$out/wire_test"
"$out/wire_test"
echo "acn-wire 030 OK"
# Round 3 / Issues 398, 335, 325 (030_orphan.asn1): a field consumed inside its producer (S: in an inline child of the
# producer; S2: beside the field) or in an intermediate type that passes it on (S3), and outside the producer. Until
# Issue 398 these consumers were "orphans" (the inside one read the producer's AcnInsertedFieldRef formal as the value:
# C compared a pointer, Ada and S3 did not build; nothing patched the field for it) and the block pinned master's
# fallback count (Mid:1). Now the producer's encoder patches the field for the inside consumer: fallback blocks per
# encoder S:1 (both consumers may be absent), S3:1, Mid:1 (the field local to Mid), none in S2 (its inside consumer is
# always patched), and the rows of 030_orphan_wire_test.c / .adb (bytes = legacy output of the inline twins; the
# disagreeing consumers rejected with 203 at the pinned position), C with ASan / UBSan, Ada with and without -gnata.
out=$work/acn030orphan
mkdir "$out"
run_compiler -c -ACN --acn-v2 -equal -o "$out" "$root/test-cases/acn-wire/030_orphan.asn1" \
    "$root/test-cases/acn-wire/030_orphan.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
got=$(fallback030_counts "$out/030_orphan.c" '^flag [A-Za-z0-9_]+_ACN_Encode[(]' 'if [(]![A-Za-z0-9_]+[.]is_set[)] [{]')
if [ "$got" != "Mid:1 S3:1 S:1" ]; then
    echo "acn-wire 030 orphan FAILED: C fallback blocks per encoder: $got, expected Mid:1 S3:1 S:1"
    exit 1
fi
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -DNDEBUG -fsanitize=address,undefined \
    -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/030_orphan_wire_test.c" \
    -o "$out/wire_test"
"$out/wire_test"
for gnata in "" "-gnata"; do
    out=$work/acn030orphanada$gnata
    mkdir "$out"
    run_compiler -Ada -ACN --acn-v2 -equal -o "$out" "$root/test-cases/acn-wire/030_orphan.asn1" \
        "$root/test-cases/acn-wire/030_orphan.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
    cp "$root/test-cases/acn-wire/030_orphan_wire_test.adb" "$out/wire_test.adb"
    (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
done
echo "acn-wire 030 orphan OK"
# Cut round: fields whose consumers the branch cannot patch right keep master's code (030_cut.asn1): no fallback in
# any encoder, the review's values round-trip (C), the package builds under -gnatwae in Ada (-gnatw.I: the aliased
# formals of TopA overlap, Issue 126, as on master).
out=$work/acn030cut
mkdir "$out"
run_compiler -c -ACN --acn-v2 -equal -o "$out" "$root/test-cases/acn-wire/030_cut.asn1" \
    "$root/test-cases/acn-wire/030_cut.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
got=$(fallback030_counts "$out/030_cut.c" '^flag [A-Za-z0-9_]+_ACN_Encode[(]' 'if [(]![A-Za-z0-9_]+[.]is_set[)] [{]')
if [ -n "$got" ]; then
    echo "acn-wire 030 cut FAILED: C fallback blocks per encoder: $got, expected none"
    exit 1
fi
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -DNDEBUG -fsanitize=address,undefined \
    -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/030_cut_test.c" -o "$out/cut_test"
"$out/cut_test"
out=$work/acn030cutada
mkdir "$out"
run_compiler -Ada -ACN --acn-v2 -equal -o "$out" "$root/test-cases/acn-wire/030_cut.asn1" \
    "$root/test-cases/acn-wire/030_cut.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
(cd "$out" && gcc -c -gnat2012 -gnatwae -gnatw.I acn_wire_cut.adb)
echo "acn-wire 030 cut OK"
for gnata in "" "-gnata"; do
    out=$work/acn030ada$gnata
    mkdir "$out"
    run_compiler -Ada -ACN --acn-v2 -equal -o "$out" "$root/test-cases/acn-wire/030.asn1" \
        "$root/test-cases/acn-wire/030.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
    got=$(fallback030_counts "$out/acn_wire_exposed_fallback.adb" '^procedure [A-Za-z0-9_]+_ACN_Encode_aux[(]' \
        'if not [A-Za-z0-9_]+[.]Is_Set then')
    if [ "$got" != "$fallback030" ]; then
        echo "acn-wire 030 (Ada) FAILED: fallback blocks per encoder: $got, expected $fallback030"
        exit 1
    fi
    cp "$root/test-cases/acn-wire/030_wire_test.adb" "$out/wire_test.adb"
    (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
    echo "acn-wire 030 (Ada) $gnata OK"
done

# Issues 398 / 325 (--acn-v2 only, 041.asn1): an ACN field of a referenced type consumed inside that type and outside
# it (size + callee argument, BOOLEAN present-when, three levels), each beside its inline twin (same component names):
# the same bytes for both (= legacy output of the twins), the disagreeing consumers rejected with the error code and
# the stream position pinned. Before Issue 398 the encoder wrote the field from the outside consumer alone (C) and
# the decoder read the producer's AcnInsertedFieldRef formal as the value (C pointer, Ada did not build).
out=$work/acn041
mkdir "$out"
run_compiler -c -ACN --acn-v2 -equal -o "$out" "$root/test-cases/acn-wire/041.asn1" "$root/test-cases/acn-wire/041.acn" \
    2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -DNDEBUG -fsanitize=address,undefined \
    -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/041_wire_test.c" -o "$out/wire_test"
"$out/wire_test"
for gnata in "" "-gnata"; do
    out=$work/acn041ada$gnata
    mkdir "$out"
    run_compiler -Ada -ACN --acn-v2 -equal -o "$out" "$root/test-cases/acn-wire/041.asn1" \
        "$root/test-cases/acn-wire/041.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
    cp "$root/test-cases/acn-wire/041_wire_test.adb" "$out/wire_test.adb"
    (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
done
echo "acn-wire 041 OK"

# Issue 306: IA5String ACN fields used as present-when determinants, every encoding class (uPER fixed / variable, with
# and without FROM, ASCII fixed / variable, null-terminated with one and two terminator octets). --acn-v2 writes such a
# field from the encodings of its values (Acn_InitDet / PatchDet_Bits), except the uPER fixed size with the full
# alphabet (TopS: master's Acn_InitDet / PatchDet_IA5String_FixSize, bytes unchanged). Rows of 031_wire_test.c / .adb
# (legacy and --acn-v2; the fallback of a field whose consumers are absent = the first value of the first consumer and
# the consistency rejection: --acn-v2 only) and 031_exp_wire_test.c / .adb (fields exposed by a referenced header,
# --acn-v2 only), expected bytes from the reference model of 031_gen.py; C under ASan / UBSan, Ada plain and -gnata.
# Generated code: which InitDet each encoder calls, and one fallback (TopQ).
for stem in 031 031_exp; do
    for mode in v2 legacy; do
        [ "$stem" = 031_exp ] && [ "$mode" = legacy ] && continue
        flag=--acn-v2
        def=
        arg=
        [ "$mode" = legacy ] && { flag=; def=-DWIRE_LEGACY; arg=legacy; }
        out=$work/acn$stem$mode
        mkdir "$out"
        run_compiler -c -ACN $flag -equal -o "$out" "$root/test-cases/acn-wire/$stem.asn1" "$root/test-cases/acn-wire/$stem.acn" \
            2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
        if [ "$stem$mode" = 031v2 ]; then
            got=$(fallback030_counts "$out/031.c" '^flag [A-Za-z0-9_]+_ACN_Encode[(]' 'Acn_InitDet_Bits[(]')
            want="TopA:1 TopAV:1 TopF:1 TopN1:1 TopN2:1 TopQ:1 TopV:1 TopVF:1"
            [ "$got" = "$want" ] || { echo "acn-wire 031 FAILED: Acn_InitDet_Bits per encoder: $got, expected $want"; exit 1; }
            got=$(fallback030_counts "$out/031.c" '^flag [A-Za-z0-9_]+_ACN_Encode[(]' 'Acn_InitDet_IA5String_FixSize[(]')
            [ "$got" = "TopS:1" ] || { echo "acn-wire 031 FAILED: Acn_InitDet_IA5String_FixSize per encoder: $got, expected TopS:1"; exit 1; }
            got=$(fallback030_counts "$out/031.c" '^flag [A-Za-z0-9_]+_ACN_Encode[(]' 'if [(]![A-Za-z0-9_]+[.]is_set[)] [{]')
            [ "$got" = "TopQ:1" ] || { echo "acn-wire 031 FAILED: fallback blocks per encoder: $got, expected TopQ:1"; exit 1; }
        fi
        cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -DNDEBUG $def -fsanitize=address,undefined \
            -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/${stem}_wire_test.c" -o "$out/wire_test"
        "$out/wire_test"
        for gnata in "" "-gnata"; do
            outa=$work/acn${stem}${mode}ada$gnata
            mkdir "$outa"
            run_compiler -Ada -ACN $flag -equal -o "$outa" "$root/test-cases/acn-wire/$stem.asn1" \
                "$root/test-cases/acn-wire/$stem.acn" 2>"$outa/stderr.txt" || { cat "$outa/stderr.txt"; exit 1; }
            cp "$root/test-cases/acn-wire/${stem}_wire_test.adb" "$outa/wire_test.adb"
            (cd "$outa" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test $arg)
        done
        echo "acn-wire $stem $mode OK"
    done
done
}

part_atc_counts() {
# Constraint violations of reference sites and behind alias type assignments (cycle 15p, 11c -atc tests): the number of
# appended tests (C tc__constraint_site_*, Ada test_case_constraint_site_*) per type assignment is pinned per
# configuration for the corpus files 20-WithComponents/020 (the sites' own constraints) and 22-modules/025 (violations
# behind aliases), so a rule that silently stops emitting, or starts emitting where it must not, fails here (the corpus
# runs build and run the tests). Generation only.
site15p_counts() {
    # site15p_counts DIR: "TYPE:N" for each type assignment whose validator the appended tests call, sorted, one line
    cat "$1"/test_case_*.c "$1"/test_case_*.adb 2>/dev/null | awk '
        /^(void tc__constraint_site_|procedure test_case_constraint_site_)/ { on = 1; next }
        on && /_IsConstraintValid/ { s = $0; sub(/_IsConstraintValid.*/, "", s); sub(/.*[ .(!]/, "", s); n[s]++; on = 0 }
        END { for (k in n) print k ":" n[k] }' | LC_ALL=C sort | tr '\n' ' ' | sed 's/ $//'
}
site15p_check() {
    # site15p_check NAME FILE CONFIG-FLAGS EXPECTED
    out=$work/site15p-$1
    mkdir "$out"
    # shellcheck disable=SC2086
    run_compiler $3 -uPER -ACN -equal -atc -o "$out" "$root/test-cases/acn/$2.asn1"
    got=$(site15p_counts "$out")
    if [ "$got" != "$4" ]; then
        echo "15p site tests $1 ($2, $3): got"
        echo "  $got"
        echo "expected"
        echo "  $4"
        exit 1
    fi
    echo "15p site tests $1 ($2, $3) OK"
}

# 020: C every INTEGER site value the base typedef holds, Ada only the gaps of a union (Gap, SGap: the subtype holds the
# range); no test for NegSite (Issue 263), Whole (size 65 above the array), WCOnly / AllFit / ChainArr / NFull / NI /
# NChain (undecided or a chain), C2 / E3 / G3 (not lifted); SEQUENCE OF: n elements, all 0 (SEArr: elements of a
# SEQUENCE, no test). Sorted with LC_ALL=C (the order of "A1:" and "A13:" depends on the locale).
# 025: C only (the Ada INTEGER subtypes hold the ranges; A10 is
# the string test behind RA); with -slim day is a 16-bit typedef (no 65536 value), so a site with two uses keeps only
# the selector tests (A4, A7, A13).
site15p_c020="AlSite:1 C1:4 D1:5 E1:1 E2:1 Exc:1 Fix:2 FreeSite:2 G1:1 G2:1 Gap:3 Mid:2 NA:1 NAA:2 NM:1 NP:2 NU:1 Num2:2 Part:1 SAl:2 SF:2 SGap:4 Short:1 Single:2 Small:1 SmallArr:1 Tiny:1 TinyS:1 Two:4 Union:3 Zero:2"
site15p_a020="D1:5 E1:1 E2:1 Fix:2 FreeSite:2 G1:1 G2:1 Gap:2 Mid:2 NA:1 NAA:2 NM:1 NP:2 NU:1 Num2:2 SAl:2 SF:2 SGap:2 Short:1 SmallArr:1 TinyS:1 Two:4 Union:3 Zero:2"
for cfg in "-c" "-c --acn-v2" "-c -slim" "-c -ig"; do
    site15p_check "020$cfg" 20-WithComponents/020 "$cfg" "$site15p_c020"
done
for cfg in "-Ada" "-Ada --acn-v2" "-Ada -slim"; do
    site15p_check "020$cfg" 20-WithComponents/020 "$cfg" "$site15p_a020"
done
for cfg in "-c" "-c --acn-v2" "-c -ig"; do
    site15p_check "025$cfg" 22-modules/025 "$cfg" "A10:2 A11:1 A13:4 A1:2 A2:2 A3:2 A4:4 A6:2 A7:4 Al2:2 B1:2 XAl:2"
done
site15p_check "025-c-slim" 22-modules/025 "-c -slim" "A10:2 A11:1 A13:2 A1:2 A2:2 A3:2 A4:2 A6:2 A7:2 Al2:2 B1:2 XAl:2"
for cfg in "-Ada" "-Ada --acn-v2" "-Ada -slim"; do
    site15p_check "025$cfg" 22-modules/025 "$cfg" "A10:1"
done

# Coverage cycle 15v (-atc): tests built from the automatic test values' own variants, appended in test files of their
# own: a presence flag set against a WITH COMPONENTS mark (C tc__constraint_marks_*, Ada test_case_constraint_marks_*,
# rejected by the validator and every checked encoder; tc__unequal_marks_* / test_case_unequal_marks_*: Equal with an
# ALWAYS ABSENT child made present), a string node's own violation at a witness of the node (tc__constraint_witness_*
# / test_case_constraint_witness_*). The number of checks per type assignment and kind (TYPE:KIND:N, KIND = marks /
# unequal_marks / witness) is pinned per configuration for the corpus files 20-WithComponents/021, 022 and
# 03-IA5String/031
# (ws4: test-cases-32), so a rule that silently stops emitting, or starts emitting where it must not (an incomplete
# start value, a mark from a union / ALL EXCEPT / extensible WITH COMPONENTS, an ALWAYS ABSENT child whose own values
# are incomplete, a C string above its maximum without its NUL, a node master's 11c already tests), fails here; the
# corpus runs build and run the tests. Generation only.
marks15v_counts() {
    # marks15v_counts DIR: "TYPE:KIND:N" of the cycle 15v checks (a guarded test is one check, an Equal test one per
    # changed child), sorted, one line (Ada -t msp430 writes into src/)
    cat "$1"/test_case_*.c "$1"/test_case_*.adb "$1"/src/test_case_*.adb 2>/dev/null | awk '
        /^(void tc__|procedure test_case_)(unequal_marks|constraint_marks|constraint_witness)_[0-9]+/ {
            k = ($0 ~ /unequal_marks/) ? "unequal_marks" : (($0 ~ /witness/) ? "witness" : "marks"); ta = ""; next }
        k != "" && ta == "" && /_(IsConstraintValid|Equal) ?\(/ {
            s = $0; sub(/_(IsConstraintValid|Equal) ?\(.*/, "", s); sub(/.*[ .(!]/, "", s); ta = s }
        (k == "marks" || k == "witness") && /check skipped \(the start value is not valid\)/ { n[ta ":" k]++ }
        k == "unequal_marks" && (/equal for: / || (/equalFor = "/ && !/equalFor = "[A-Za-z0-9_]*_Equal returned/)) { n[ta ":" k]++ }
        k != "" && /^(}|end test_case_)/ { k = "" }
        END { for (x in n) print x ":" n[x] }' | LC_ALL=C sort | tr '\n' ' ' | sed 's/ $//'
}
marks15v_check() {
    # marks15v_check NAME FILE CONFIG-FLAGS EXPECTED (FILE without .asn1; its .acn is used when present)
    out=$work/marks15v-$1
    mkdir "$out"
    acn=
    [ -f "$2.acn" ] && acn="$2.acn"
    # shellcheck disable=SC2086
    run_compiler $3 -uPER -ACN -equal -atc -o "$out" "$2.asn1" $acn
    got=$(marks15v_counts "$out")
    if [ "$got" != "$4" ]; then
        echo "15v mark tests $1 ($2, $3): got"
        echo "  $got"
        echo "expected"
        echo "  $4"
        exit 1
    fi
    echo "15v mark tests $1 ($3) OK"
}
# 021: no test for Base, S3, O1, C1, L1 (Base's OPTIONAL NULL leaves the start values incomplete), SF1 (the ALWAYS ABSENT
# child's type Inner2 has an OPTIONAL NULL: not made present; SF4 with Inner4 is), C1K / O1K / S3K (made absent only:
# no ALWAYS ABSENT child); PW: an ACN present-when child next to the marked ones. C also has a witness test of BaseK.c
# in C1K / O1K / S3K (size 0; Ada's 11c places one there). The same in every configuration of a language.
marks15v_c021="Alias5:marks:1 C1K:marks:1 C1K:witness:1 C2:marks:4 C2:unequal_marks:2 CfgNo:marks:1 CfgNo:unequal_marks:1 CfgSub:marks:1 Dflt2:marks:1 FwdNo:marks:1 FwdNo:unequal_marks:1 FwdSub:marks:1 H2:marks:6 H2:unequal_marks:4 H:marks:6 H:unequal_marks:4 L1K:marks:1 L1K:unequal_marks:1 L3:marks:3 L3:unequal_marks:2 O1K:marks:1 O1K:witness:1 PMD7:marks:2 PMD7:unequal_marks:2 PW:marks:2 PW:unequal_marks:1 S3K:marks:1 S3K:witness:1 S7:marks:3 S7:unequal_marks:2 SF4:marks:1 SF4:unequal_marks:1 SingleNo:marks:1 SingleNo:unequal_marks:1 SingleSub:marks:1"
marks15v_a021="Alias5:marks:1 C1K:marks:1 C2:marks:4 C2:unequal_marks:2 CfgNo:marks:1 CfgNo:unequal_marks:1 CfgSub:marks:1 Dflt2:marks:1 FwdNo:marks:1 FwdNo:unequal_marks:1 FwdSub:marks:1 H2:marks:6 H2:unequal_marks:4 H:marks:6 H:unequal_marks:4 L1K:marks:1 L1K:unequal_marks:1 L3:marks:3 L3:unequal_marks:2 O1K:marks:1 PMD7:marks:2 PMD7:unequal_marks:2 PW:marks:2 PW:unequal_marks:1 S3K:marks:1 S7:marks:3 S7:unequal_marks:2 SF4:marks:1 SF4:unequal_marks:1 SingleNo:marks:1 SingleNo:unequal_marks:1 SingleSub:marks:1"
for cfg in "-c" "-c --acn-v2" "-c -slim" "-c -ig"; do
    marks15v_check "021$cfg" "$root/test-cases/acn/20-WithComponents/021" "$cfg" "$marks15v_c021"
done
for cfg in "-Ada" "-Ada --acn-v2" "-Ada -slim"; do
    marks15v_check "021$cfg" "$root/test-cases/acn/20-WithComponents/021" "$cfg" "$marks15v_a021"
done
marks15v_check "021-ws4-c" "$root/test-cases-32/acn/20-WithComponents/021" "-c -wordSize 4 -fpWordSize 4" "$marks15v_c021"
marks15v_check "021-ws4-Ada" "$root/test-cases-32/acn/20-WithComponents/021" "-Ada -wordSize 4 -fpWordSize 4 -t msp430" "$marks15v_a021"
# 022: ALWAYS ABSENT children of every kind made present (also through a reference and a SEQUENCE OF element); the
# same in every configuration (no composed violations: cut after review round 3).
marks15v_022="F4O:marks:1 F4O:unequal_marks:1 HP:marks:2 HP:unequal_marks:2 LPI6:marks:1 LPI6:unequal_marks:1 LPS:marks:1 LPS:unequal_marks:1 PC:marks:1 PC:unequal_marks:1 PE:marks:1 PE:unequal_marks:1 PI6:marks:1 PI6:unequal_marks:1 PI:marks:1 PI:unequal_marks:1 PL:marks:1 PL:unequal_marks:1 PMD7:marks:2 PMD7:unequal_marks:2 PS:marks:1 PS:unequal_marks:1"
for cfg in "-c" "-c --acn-v2" "-c -slim" "-c -ig" "-Ada" "-Ada --acn-v2" "-Ada -slim"; do
    marks15v_check "022$cfg" "$root/test-cases/acn/20-WithComponents/022" "$cfg" "$marks15v_022"
done
marks15v_check "022-ws4-c" "$root/test-cases-32/acn/20-WithComponents/022" "-c -wordSize 4 -fpWordSize 4" "$marks15v_022"
marks15v_check "022-ws4-Ada" "$root/test-cases-32/acn/20-WithComponents/022" "-Ada -wordSize 4 -fpWordSize 4 -t msp430" "$marks15v_022"
# 031: C has no size max + 1 value (a C string without its NUL writes past the start value: not grows), Ada has (TStr2
# size 9); C has Message.pl.file.fname (master's C 11c tests only the unterminated string there), Ada does not (its
# 11c places size 7 at Message); TStr.c1.sv: Ada only (C's 11c places it); no test for Payload (11c places fname).
witness15v_c031="LL:witness:3 LS:witness:1 Message:witness:1 Packet:witness:1 TStr2:witness:1 Two:witness:3"
witness15v_a031="LL:witness:3 LS:witness:1 Packet:witness:1 TStr2:witness:2 TStr:witness:1 Two:witness:3"
for cfg in "-c" "-c --acn-v2" "-c -slim" "-c -ig"; do
    marks15v_check "031$cfg" "$root/test-cases/acn/03-IA5String/031" "$cfg" "$witness15v_c031"
done
for cfg in "-Ada" "-Ada --acn-v2" "-Ada -slim"; do
    marks15v_check "031$cfg" "$root/test-cases/acn/03-IA5String/031" "$cfg" "$witness15v_a031"
done
marks15v_check "031-ws4-c" "$root/test-cases-32/acn/03-IA5String/031" "-c -wordSize 4 -fpWordSize 4" "$witness15v_c031"
marks15v_check "031-ws4-Ada" "$root/test-cases-32/acn/03-IA5String/031" "-Ada -wordSize 4 -fpWordSize 4 -t msp430" "$witness15v_a031"
}

part_acn_032_036() {
# Coverage cycle 15s: an Ada align-to-next whose residue (position - origin) mod 8 the earlier siblings of its SEQUENCE
# prove takes no test and pads by the computed amount (N - residue mod N) mod N. Round trips cannot see a wrong amount
# (encoder and decoder share the template), so 032_wire_test.c / .adb pin the bytes (C's, legacy == --acn-v2) of a
# claimed byte alignment that always pads, one that never pads, a word and a dword alignment that always pad, from start
# bits 0 .. 29 (C: -DNDEBUG + ASan / UBSan; Ada plain and -gnata), and the same as OCTET STRING CONTAINING contents that
# start off an octet boundary (COuter / COuterW: --acn-v2 aligns them from the contents' origin, so an amount computed
# without Align_Origin fails there). The decided alignments are counted per Ada encoder /
# decoder too (only the ones whose residue is proved; an OCTET / BIT STRING CONTAINING of an aligned type, directly or
# through an alias, is no anchor: NOct / NBit / NAlias keep their test; SExt: after a string sized by an ACN field only
# the encoder decides, the decoder accepts every length 0 .. max), and in the corpus files 23-CONTAINING/025 (the
# same rule) and 25-ACNV2-BOUNDARIES/058 (a parameterised CHOICE region aligned in its own ACN specification is no
# anchor either).
claims15s_counts() {
    # claims15s_counts FILE.adb: "SUBPROGRAM:N" of the decided alignments per encoder / decoder, sorted, one line
    awk '/^(procedure|PROCEDURE) [A-Za-z0-9_]+_ACN_(Encode|Decode)(_Body)?_aux/ { split($2, a, "("); p = a[1] }
         /-- no alignment test:/ { n[p]++ }
         END { for (k in n) print k ":" n[k] }' "$1" | LC_ALL=C sort | tr '\n' ' ' | sed 's/ $//'
}
claims15s_check() {
    # claims15s_check NAME FILE.adb EXPECTED
    got=$(claims15s_counts "$2")
    if [ "$got" != "$3" ]; then
        echo "acn-wire $1 FAILED: decided alignments per subprogram in $2: got"
        echo "  $got"
        echo "expected"
        echo "  $3"
        exit 1
    fi
}
claims032="BNever_ACN_Decode_aux:1 BNever_ACN_Encode_aux:1 BPad_ACN_Decode_aux:1 BPad_ACN_Encode_aux:1 DPad_ACN_Decode_aux:1 DPad_ACN_Encode_aux:1 SExt_ACN_Encode_Body_aux:1 WPad_ACN_Decode_aux:1 WPad_ACN_Encode_aux:1"
for mode in "" "--acn-v2"; do
    out=$work/acn032$mode
    mkdir "$out"
    run_compiler -c -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/032.asn1" "$root/test-cases/acn-wire/032.acn"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -DNDEBUG -fsanitize=address,undefined \
        -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/032_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    echo "acn-wire 032 $mode OK"
    for gnata in "" "-gnata"; do
        out=$work/acn032ada$mode$gnata
        mkdir "$out"
        run_compiler -Ada -ACN -equal $mode -o "$out" "$root/test-cases/acn-wire/032.asn1" "$root/test-cases/acn-wire/032.acn"
        claims15s_check "032 $mode" "$out/acn_wire_align_residue.adb" "$claims032"
        cp "$root/test-cases/acn-wire/032_wire_test.adb" "$out/wire_test.adb"
        (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
        echo "acn-wire 032 (Ada) $mode $gnata OK"
    done
    out=$work/acn032c025$mode
    mkdir "$out"
    run_compiler -Ada -ACN -equal $mode -o "$out" "$root/test-cases/acn/23-CONTAINING/025.asn1" \
        "$root/test-cases/acn/23-CONTAINING/025.acn"
    claims15s_check "032 (23-CONTAINING/025) $mode" "$out/test_case.adb" \
        "S1_ACN_Decode_aux:1 S1_ACN_Encode_aux:1 S2_ACN_Decode_aux:1 S2_ACN_Encode_aux:1"
done
out=$work/acn032b058
mkdir "$out"
run_compiler -Ada -ACN -equal --acn-v2 -o "$out" "$root/test-cases/acn/25-ACNV2-BOUNDARIES/058.asn1" \
    "$root/test-cases/acn/25-ACNV2-BOUNDARIES/058.acn"
claims15s_check "032 (25-ACNV2-BOUNDARIES/058)" "$out/test_case.adb" "P2_ACN_Decode_aux:1 P2_ACN_Encode_aux:1"
echo "acn-wire 032 decided alignment counts OK"

# q/issues.md Issue 352: ACN-inserted uPER-class strings (a character loop) inside SEQUENCE OF elements, used as
# present-when determinants (levels 1 to 3, in a CHOICE alternative of the element, through a component, passed as an
# argument: --acn-v2 decodes it through the deferred redirect, two strings around an inner SEQUENCE OF). The string's
# loop took the index of the enclosing SEQUENCE OF (C: write past the array; Ada: Constraint_Error). Rows of
# 033_wire_test.c / .adb (the same in both modes), expected bytes from the reference model of 033_gen.py: encode from
# bits 0 and 3 (bytes, end bit), decode (value field by field), rejections (CHOICE error code, position); C under
# ASan / UBSan, Ada plain and -gnata (streams of exactly REQUIRED_BYTES).
for mode in legacy v2; do
    flag=--acn-v2
    [ "$mode" = legacy ] && flag=
    out=$work/acn033$mode
    mkdir "$out"
    run_compiler -c -ACN $flag -equal -o "$out" "$root/test-cases/acn-wire/033.asn1" "$root/test-cases/acn-wire/033.acn" \
        2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -DNDEBUG -fsanitize=address,undefined \
        -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/033_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    for gnata in "" "-gnata"; do
        outa=$work/acn033${mode}ada$gnata
        mkdir "$outa"
        run_compiler -Ada -ACN $flag -equal -o "$outa" "$root/test-cases/acn-wire/033.asn1" \
            "$root/test-cases/acn-wire/033.acn" 2>"$outa/stderr.txt" || { cat "$outa/stderr.txt"; exit 1; }
        cp "$root/test-cases/acn-wire/033_wire_test.adb" "$outa/wire_test.adb"
        (cd "$outa" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
    done
    echo "acn-wire 033 $mode OK"
done

# q/issues.md Issue 353: CHOICE alternatives selected by several present-when conditions, one or more on an IA5String
# field (INTEGER then string, two strings, three conditions, parameterised CHOICE, SEQUENCE OF element, OPTIONAL
# CHOICE, ASCII strings, two levels of parameters, a later longer string). The decoder read, for a condition followed
# by a string condition, that string's field (C / Ada did not build, or rejected every valid stream). Rows of
# 034_wire_test.c / .adb (the same in both modes), expected bytes from the reference model of 034_gen.py: encode from
# bits 0 and 3 (bytes, end bit), decode (value field by field), rejections with one wrong determinant each (CHOICE
# error code, position); C under ASan / UBSan, Ada plain and -gnata (streams of exactly REQUIRED_BYTES).
for mode in legacy v2; do
    flag=--acn-v2
    [ "$mode" = legacy ] && flag=
    out=$work/acn034$mode
    mkdir "$out"
    run_compiler -c -ACN $flag -equal -o "$out" "$root/test-cases/acn-wire/034.asn1" "$root/test-cases/acn-wire/034.acn" \
        2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -DNDEBUG -fsanitize=address,undefined \
        -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/034_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    for gnata in "" "-gnata"; do
        outa=$work/acn034${mode}ada$gnata
        mkdir "$outa"
        run_compiler -Ada -ACN $flag -equal -o "$outa" "$root/test-cases/acn-wire/034.asn1" \
            "$root/test-cases/acn-wire/034.acn" 2>"$outa/stderr.txt" || { cat "$outa/stderr.txt"; exit 1; }
        cp "$root/test-cases/acn-wire/034_wire_test.adb" "$outa/wire_test.adb"
        (cd "$outa" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
    done
    echo "acn-wire 034 $mode OK"
done

# Cycle h1: HEX / BIT literals as present-when values where the number is the determinant's wire bits (pos-int 16
# big-endian, twos-complement 16 up to '7FFF'H, pos-int 12 bits, uPER-like INTEGER (0..15), a parameterised CHOICE):
# fixed streams pin which alternative a determinant selects (a round trip would also pass with a reading shared by
# encoder and decoder), plus the encoded bits and a rejection (CHOICE error code, position). C under ASan / UBSan,
# Ada plain and -gnata, legacy and --acn-v2.
for mode in legacy v2; do
    flag=--acn-v2
    [ "$mode" = legacy ] && flag=
    out=$work/acn035$mode
    mkdir "$out"
    run_compiler -c -ACN $flag -equal -o "$out" "$root/test-cases/acn-wire/035.asn1" "$root/test-cases/acn-wire/035.acn" \
        2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined \
        -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/035_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    for gnata in "" "-gnata"; do
        outa=$work/acn035${mode}ada$gnata
        mkdir "$outa"
        run_compiler -Ada -ACN $flag -equal -o "$outa" "$root/test-cases/acn-wire/035.asn1" \
            "$root/test-cases/acn-wire/035.acn" 2>"$outa/stderr.txt" || { cat "$outa/stderr.txt"; exit 1; }
        cp "$root/test-cases/acn-wire/035_wire_test.adb" "$outa/wire_test.adb"
        (cd "$outa" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
    done
    echo "acn-wire 035 $mode OK"
done

# Cycles w1 / s1: decoding through a fetch callback (C streaming, -DASN1SCC_STREAMING, Docs/c-streaming.md).
# 036_fetch_test.c hands out the chunks with two callbacks, one refilling the buffer in place and one replacing it by a
# new buffer of the chunk's size (count = 0 = end of data), and checks for every chunk schedule and every truncation:
# result, error code, value, end bit and number of callback calls against the plain decode of the same octets and the
# source value; the encoding is pinned byte by byte. Also --acn-v2 CONTAINING regions (the fetch is suspended inside;
# a region that crosses a chunk end gives what the plain decode of the data up to that chunk end gives) and 'size
# deduced' (FALSE, ERR_ACN_DEDUCED_SIZE_FETCH with a callback), and align-to-next word / dword counted from the start of
# the message (cycle s2; also inside a region decoded in a later chunk). uPER and ACN, legacy and --acn-v2, with and
# without NDEBUG, ASan / UBSan.
for mode in legacy v2; do
    flag=--acn-v2
    def=
    [ "$mode" = legacy ] && { flag=; def=-DFETCH_LEGACY; }
    out=$work/acn036$mode
    mkdir "$out"
    run_compiler -c -uPER -ACN $flag -equal -o "$out" "$root/test-cases/acn-wire/036.asn1" \
        "$root/test-cases/acn-wire/036.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
    for ndebug in "" -DNDEBUG; do
        cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -DASN1SCC_STREAMING $def $ndebug \
            -fsanitize=address,undefined -fno-sanitize-recover=undefined -I "$out" "$out"/*.c \
            "$root/test-cases/acn-wire/036_fetch_test.c" -o "$out/fetch_test" -lm
        "$out/fetch_test" >"$out/fetch_test.txt" || { cat "$out/fetch_test.txt"; exit 1; }
    done
    echo "acn-wire 036 $mode streaming fetch OK"
done
}

part_acn_039() {
# Issue 440 (cycle s3): a null-terminated SEQUENCE OF / OCTET STRING with its maximum number of items must be followed
# by its termination pattern (the C decoder returned TRUE with the count it found in the value). Fixed streams: values,
# end bits, encodings of the maximum, rejections with the type's error code at the end of the last item. C under
# ASan / UBSan, Ada plain and -gnata (parity), legacy and --acn-v2.
for mode in legacy v2; do
    flag=--acn-v2
    [ "$mode" = legacy ] && flag=
    out=$work/acn039$mode
    mkdir "$out"
    run_compiler -c -ACN $flag -equal -o "$out" "$root/test-cases/acn-wire/039.asn1" "$root/test-cases/acn-wire/039.acn" \
        2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined \
        -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/039_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    for gnata in "" "-gnata"; do
        outa=$work/acn039${mode}ada$gnata
        mkdir "$outa"
        run_compiler -Ada -ACN $flag -equal -o "$outa" "$root/test-cases/acn-wire/039.asn1" \
            "$root/test-cases/acn-wire/039.acn" 2>"$outa/stderr.txt" || { cat "$outa/stderr.txt"; exit 1; }
        cp "$root/test-cases/acn-wire/039_wire_test.adb" "$outa/wire_test.adb"
        (cd "$outa" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
    done
    echo "acn-wire 039 $mode OK"
done

# Issue 414 (cycle s3): termination patterns decoded through a fetch callback (C streaming, Docs/c-streaming.md
# "Termination patterns"). 039s_fetch_test.c decodes generated streams (and encodings of random values) of every type
# of 039s.asn1 once from one buffer and then through the fetch callback, with every chunk size 1..20 and random sizes,
# refilling in place and replacing the buffer: same result, value, end bit, error code, callback calls; the callback
# always gets its own buffer; patterns longer than the look-ahead window are refused; --acn-v2 regions after a pattern
# check keep the chunk ends; two messages on one stream. Legacy and --acn-v2, with and without NDEBUG, ASan / UBSan.
for mode in legacy v2; do
    flag=--acn-v2
    def=-DFETCH_V2
    [ "$mode" = legacy ] && { flag=; def=; }
    out=$work/acn039s$mode
    mkdir "$out"
    run_compiler -c -ACN $flag -equal -o "$out" "$root/test-cases/acn-wire/039s.asn1" \
        "$root/test-cases/acn-wire/039s.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
    for ndebug in "" -DNDEBUG; do
        cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -DASN1SCC_STREAMING $def $ndebug \
            -fsanitize=address,undefined -fno-sanitize-recover=undefined -I "$out" "$out"/*.c \
            "$root/test-cases/acn-wire/039s_fetch_test.c" -o "$out/fetch_test" -lm
        "$out/fetch_test" >"$out/fetch_test.txt" || { cat "$out/fetch_test.txt"; exit 1; }
    done
    echo "acn-wire 039s $mode streaming termination patterns OK"
done
}

part_acn_037_048() {
# Issue 402: present-when expressions on unsigned INTEGER fields are evaluated in the signed integer type (Issue 416:
# a unary minus operand of '+' is parenthesised, Ada). Rows of 038_wire_test.c / .adb: which values make the OPTIONAL
# component present (int1 - 3 > 2 wrapped for int1 = 1, 2 before), byte-exact encodings, decodes (value, end bit),
# rejections (PRESENT_WHEN_EXP_FAILED code, position); unsigned == signed; sums that pass 2^31 (T4 unsigned; 038d: T5
# signed -slim, word size 8 only: at word size 4 no integer type holds it, cycle pw2). C under ASan / UBSan, also
# -wordSize 4 and -slim; Ada plain, -gnata, -slim, msp430 board; legacy and --acn-v2. 038b (ws8) / 038c (-wordSize 4):
# a comparison is evaluated in the signed type when every sub-expression and literal fits it, else unsigned (cycle
# pw2): the conversions to the signed type are counted per field in the generated C and Ada (Sum, Lit and Lit2 only at
# word size 8; Mixed never), and both build (C -Werror, Ada -gnatwae).
for mode in legacy v2; do
    flag=--acn-v2
    [ "$mode" = legacy ] && flag=
    for variant in plain ws4 slim; do
        vflags=
        [ "$variant" = ws4 ] && vflags="-wordSize 4 -fpWordSize 4"
        [ "$variant" = slim ] && vflags=-slim
        out=$work/acn038$mode$variant
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler -c -ACN $flag $vflags -equal -o "$out" "$root/test-cases/acn-wire/038.asn1" \
            "$root/test-cases/acn-wire/038.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
        cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined \
            -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/038_wire_test.c" -o "$out/wire_test"
        "$out/wire_test"
    done
    for variant in "" "-gnata" "-slim" "-msp430"; do
        outa=$work/acn038${mode}ada$variant
        mkdir "$outa"
        gflags=
        sflags=
        incs=
        [ "$variant" = -gnata ] && gflags=-gnata
        [ "$variant" = -slim ] && sflags=-slim
        # the msp430 board (word size 4: Asn1Int / Asn1UInt 32 bits), built and run natively, with -gnata
        [ "$variant" = -msp430 ] && { sflags="-t msp430 -wordSize 4 -fpWordSize 4"; gflags=-gnata
                                      incs="-Isrc -Iasn1rtl -Iboards/msp430"; }
        # shellcheck disable=SC2086
        run_compiler -Ada -ACN $flag $sflags -equal -o "$outa" "$root/test-cases/acn-wire/038.asn1" \
            "$root/test-cases/acn-wire/038.acn" 2>"$outa/stderr.txt" || { cat "$outa/stderr.txt"; exit 1; }
        cp "$root/test-cases/acn-wire/038_wire_test.adb" "$outa/wire_test.adb"
        # shellcheck disable=SC2086
        (cd "$outa" && gnatmake -q -gnat2012 $gflags $incs wire_test.adb && ./wire_test)
    done
    echo "acn-wire 038 $mode OK"
    for variant in plain slim; do
        vflags=
        [ "$variant" = slim ] && vflags=-slim
        out=$work/acn038d$mode$variant
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler -c -ACN $flag $vflags -equal -o "$out" "$root/test-cases/acn-wire/038d.asn1" \
            "$root/test-cases/acn-wire/038d.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
        cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined \
            -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/038d_wire_test.c" -o "$out/wire_test"
        "$out/wire_test"
    done
    for variant in "" "-gnata" "-slim"; do
        outa=$work/acn038d${mode}ada$variant
        mkdir "$outa"
        gflags=
        sflags=
        [ "$variant" = -gnata ] && gflags=-gnata
        [ "$variant" = -slim ] && sflags=-slim
        # shellcheck disable=SC2086
        run_compiler -Ada -ACN $flag $sflags -equal -o "$outa" "$root/test-cases/acn-wire/038d.asn1" \
            "$root/test-cases/acn-wire/038d.acn" 2>"$outa/stderr.txt" || { cat "$outa/stderr.txt"; exit 1; }
        cp "$root/test-cases/acn-wire/038d_wire_test.adb" "$outa/wire_test.adb"
        # shellcheck disable=SC2086
        (cd "$outa" && gnatmake -q -gnat2012 $gflags wire_test.adb && ./wire_test)
    done
    echo "acn-wire 038d $mode OK"
done
pw_count() {
    n=$(grep -c "$2" "$1" || true)
    [ "$n" = "$3" ] || { echo "acn-wire $4: $n lines with '$2' in $1, expected $3"; exit 1; }
}
for ws in 8 4; do
    case $ws in
        8) g=038b; wsflags=; target=; adadir=.; adainc=; conv=2 ;;
        *) g=038c; wsflags="-wordSize 4 -fpWordSize 4"; target="-t msp430"; adadir=src
           adainc="-Iasn1rtl -Isrc -Iboards/msp430"; conv=0 ;;
    esac
    out=$work/acn$g
    mkdir "$out" "$out/ada"
    # shellcheck disable=SC2086
    run_compiler -c -ACN $wsflags -equal -o "$out" "$root/test-cases/acn-wire/$g.asn1" "$root/test-cases/acn-wire/$g.acn" \
        2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
    # encoder check + decoder _exist: two lines per converted expression, per field converted
    for fe in ms:0 mbig:0 su:$conv sw:$conv lu:$conv ku:$conv; do
        pw_count "$out/$g.c" "(asn1SccSint)pVal->${fe%%:*})" "${fe#*:}" "$g ${fe%%:*} (C)"
    done
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -c -I "$out" "$out/$g.c" -o "$out/$g.o"
    # shellcheck disable=SC2086
    run_compiler -Ada -ACN $wsflags $target -equal -o "$out/ada" "$root/test-cases/acn-wire/$g.asn1" \
        "$root/test-cases/acn-wire/$g.acn" 2>"$out/ada/stderr.txt" || { cat "$out/ada/stderr.txt"; exit 1; }
    for fe in ms:0 mbig:0 su:$conv sw:$conv lu:$conv ku:$conv; do
        pw_count "$out/ada/$adadir/pwbound.adb" "Asn1Int (val.${fe%%:*})" "${fe#*:}" "$g ${fe%%:*} (Ada)"
    done
    # shellcheck disable=SC2086
    (cd "$out/ada" && gcc -c -gnat2012 -gnatwa -gnatwe $adainc "$adadir/pwbound.adb")
    echo "acn-wire $g (word size $ws) conversions OK"
done

# Issue 404: the source locals of a MultiAcnUpdate (one per consumer of a determinant, then the agreement check) were
# declared without an initial value; gcc -O1 and up warns -Wmaybe-uninitialized on them (a false positive: a source is
# read only after its update set it), an error under -Werror, while the generated Makefile builds -O0, so no other CI
# leg sees it. The generated codec files (no -atc: no test files) compile at -O1 and -O2 with -Wall -Wextra -Werror:
# 09-CHOICE/032 legacy (TG_det00, TF_det00 at -O1 and -O2 on master), 09-CHOICE/017 legacy (-O1 only on master),
# PUS-C service 12 legacy TransitionNotification.c (the file a user hit; also -Os) and, as a non-regression leg,
# 09-CHOICE/032 --acn-v2 (clean on master too). The warning depends on the gcc version (gcc 13.3.0 in CI).
cc --version | head -n 1
uninit_check() {
    name=$1
    shift
    out=$work/uninit-$name
    mkdir "$out"
    run_compiler -c -uPER -ACN -typePrefix ASN1SCC_ -renamePolicy 3 -fp AUTO -equal -o "$out" "$@" \
        2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
}
uninit_compile() {
    for opt in $2; do
        cc -std=c11 -c $opt -Wall -Wextra -Werror -I "$work/uninit-$1" "$work/uninit-$1/$3" -o "$work/uninit-$1/$3.o"
    done
    echo "uninit $1 $3 $2 OK"
}
choice=$root/test-cases/acn/09-CHOICE
uninit_check 032legacy "$choice/032.asn1" "$choice/032.acn"
uninit_compile 032legacy "-O1 -O2" 032.c
uninit_check 032v2 --acn-v2 "$choice/032.asn1" "$choice/032.acn"
uninit_compile 032v2 "-O1 -O2" 032.c
uninit_check 017legacy "$choice/017.asn1" "$choice/017.acn"
uninit_compile 017legacy "-O1 -O2" 017.c
pusc=$root/../PUSCInteropTest/asn1-pusc-lib-asn1CompilerTestInput
s12=
for f in common/ApplicationProcess common/ApplicationProcessUser common/BasicTypes common/Dummy common/EventDefinition \
    common/Parameter service-12/CheckValidityCondition service-12/FMON service-12/ParameterMonitoringDefinition \
    service-12/PMON-FailingNumber service-12/PMON service-12/TransitionNotification; do
    s12="$s12 $pusc/$f.asn1"
    [ -f "$pusc/$f.acn" ] && s12="$s12 $pusc/$f.acn"
done
# shellcheck disable=SC2086
uninit_check s12legacy $s12
uninit_compile s12legacy "-O1 -O2 -Os" TransitionNotification.c

# Issues 400 / 407 (cycle i400): CHOICEs whose alternative is selected at the site by present-when on a field of the
# enclosing SEQUENCE carry no CHOICE index, and an OPTIONAL component present when an expression holds is rejected when
# its presence contradicts the expression. C (legacy and --acn-v2, ASan / UBSan) and the experimental Python backend
# print the same table, 037_expected.txt: a round trip cannot see the extra CHOICE index Python wrote (symmetric).
# Python needs python3 only (standard library).
for mode in legacy v2; do
    flag=--acn-v2
    [ "$mode" = legacy ] && flag=
    out=$work/acn037$mode
    mkdir "$out"
    run_compiler -c -ACN $flag -typePrefix ASN1SCC_ -renamePolicy 3 -fp AUTO -equal -o "$out" \
        "$root/test-cases/acn-wire/037.asn1" "$root/test-cases/acn-wire/037.acn" 2>"$out/stderr.txt" \
        || { cat "$out/stderr.txt"; exit 1; }
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined \
        -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/037_wire_test.c" -o "$out/wire_test"
    "$out/wire_test" >"$out/wire.out" || { cat "$out/wire.out"; exit 1; }
    diff "$root/test-cases/acn-wire/037_expected.txt" "$out/wire.out"
    echo "acn-wire 037 $mode OK"
done
# Python twice: with the CI field prefix (-fp AUTO) and with -fp fld_ (the inlining decision once compared the backend
# name fld_item with the ASN.1 path item and was off).
for fp in AUTO fld_; do
    out=$work/acn037python$fp
    mkdir "$out"
    run_compiler -python -ACN -typePrefix ASN1SCC_ -renamePolicy 3 -fp $fp -equal -o "$out" \
        "$root/test-cases/acn-wire/037.asn1" "$root/test-cases/acn-wire/037.acn" 2>"$out/stderr.txt" \
        || { cat "$out/stderr.txt"; exit 1; }
    python3 -I "$root/test-cases/acn-wire/037_wire_test.py" "$out" >"$out/wire.out" 2>&1 || { cat "$out/wire.out"; exit 1; }
    diff "$root/test-cases/acn-wire/037_expected.txt" "$out/wire.out"
    # every name a generated function reads as a global is bound (an inlined body that reads a local of another
    # scope, a formal or a class of another module; i400 design review)
    python3 -I "$root/scripts/pyNameClosure.py" "$out" >"$out/closure.out" 2>&1 || { cat "$out/closure.out"; exit 1; }
    echo "acn-wire 037 (Python, -fp $fp) OK"
done

# Cycle i400 round 4 (q/issues.md Issue 429): a CHOICE of another module selected at the site, C (legacy, --acn-v2) and Python.
for mode in legacy v2; do
    flag=--acn-v2
    [ "$mode" = legacy ] && flag=
    out=$work/acn037b$mode
    mkdir "$out"
    run_compiler -c -ACN $flag -typePrefix ASN1SCC_ -renamePolicy 3 -fp AUTO -equal -o "$out" \
        "$root/test-cases/acn-wire/037b.asn1" "$root/test-cases/acn-wire/037b.acn" 2>"$out/stderr.txt" \
        || { cat "$out/stderr.txt"; exit 1; }
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined \
        -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/037b_wire_test.c" -o "$out/wire_test"
    "$out/wire_test" >"$out/wire.out" || { cat "$out/wire.out"; exit 1; }
    diff "$root/test-cases/acn-wire/037b_expected.txt" "$out/wire.out"
    echo "acn-wire 037b $mode OK"
done
out=$work/acn037bpython
mkdir "$out"
run_compiler -python -ACN -typePrefix ASN1SCC_ -renamePolicy 3 -fp AUTO -equal -o "$out" \
    "$root/test-cases/acn-wire/037b.asn1" "$root/test-cases/acn-wire/037b.acn" 2>"$out/stderr.txt" \
    || { cat "$out/stderr.txt"; exit 1; }
python3 -I "$root/test-cases/acn-wire/037b_wire_test.py" "$out" >"$out/wire.out" 2>&1 || { cat "$out/wire.out"; exit 1; }
diff "$root/test-cases/acn-wire/037b_expected.txt" "$out/wire.out"
python3 -I "$root/scripts/pyNameClosure.py" "$out" >"$out/closure.out" 2>&1 || { cat "$out/closure.out"; exit 1; }
echo "acn-wire 037b (Python) OK"

# Issues 425 / 432 (cycle pw1): the shared present-when expression printer parenthesises a comparison or 'not'
# operand of a comparison and a 'not' operand of 'not', puts a blank after a word operator (Ada / Python 'not'), and
# prints a named ACN constant's value (before: nothing; the constants come from two files, defined by arithmetic and
# forward references, next to a field kk). 040_model.py prints, for every value of d, kk, f, g, which of
# x1 .. x17 are present; the C, Ada and Python tests print the presence their encoders accept (each single flip
# rejected with the component's code and position), C and Ada also decode the pinned bytes. C legacy / --acn-v2 (also
# -wordSize 4) under ASan / UBSan, Ada plain / -gnata / msp430 board, Python encoder. C alone cannot see a missing
# parenthesis (C reads 'd < 2 == f' as intended, only -Wall warns): Ada, Python and the C -Werror build do.
python3 -I "$root/test-cases/acn-wire/040_model.py" >"$work/model040.txt"
for mode in legacy v2; do
    flag=--acn-v2
    [ "$mode" = legacy ] && flag=
    for variant in plain ws4; do
        vflags=
        [ "$variant" = ws4 ] && vflags="-wordSize 4 -fpWordSize 4"
        out=$work/acn040$mode$variant
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler -c -ACN $flag $vflags -equal -o "$out" "$root/test-cases/acn-wire/040.asn1" \
            "$root/test-cases/acn-wire/040.acn" \
            "$root/test-cases/acn-wire/040b.asn1" "$root/test-cases/acn-wire/040b.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
        cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined \
            -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/040_wire_test.c" -o "$out/wire_test"
        "$out/wire_test" >"$out/wire.out" || { grep FAILED "$out/wire.out" | head -20; exit 1; }
        diff "$work/model040.txt" "$out/wire.out"
    done
    for variant in "" "-gnata" "-msp430"; do
        outa=$work/acn040${mode}ada$variant
        mkdir "$outa"
        gflags=
        sflags=
        incs=
        [ "$variant" = -gnata ] && gflags=-gnata
        [ "$variant" = -msp430 ] && { sflags="-t msp430 -wordSize 4 -fpWordSize 4"; gflags=-gnata
                                      incs="-Isrc -Iasn1rtl -Iboards/msp430"; }
        # shellcheck disable=SC2086
        run_compiler -Ada -ACN $flag $sflags -equal -o "$outa" "$root/test-cases/acn-wire/040.asn1" \
            "$root/test-cases/acn-wire/040.acn" \
            "$root/test-cases/acn-wire/040b.asn1" "$root/test-cases/acn-wire/040b.acn" 2>"$outa/stderr.txt" || { cat "$outa/stderr.txt"; exit 1; }
        cp "$root/test-cases/acn-wire/040_wire_test.adb" "$outa/wire_test.adb"
        # shellcheck disable=SC2086
        (cd "$outa" && gnatmake -q -gnat2012 $gflags $incs wire_test.adb && ./wire_test >wire.out) \
            || { grep FAILED "$outa/wire.out" | head -20; exit 1; }
        diff "$work/model040.txt" "$outa/wire.out"
    done
    echo "acn-wire 040 $mode OK"
done
out=$work/acn040python
mkdir "$out"
run_compiler -python -ACN -typePrefix ASN1SCC_ -renamePolicy 3 -fp AUTO -equal -o "$out" \
    "$root/test-cases/acn-wire/040.asn1" "$root/test-cases/acn-wire/040.acn" \
            "$root/test-cases/acn-wire/040b.asn1" "$root/test-cases/acn-wire/040b.acn" 2>"$out/stderr.txt" \
    || { cat "$out/stderr.txt"; exit 1; }
python3 -I "$root/test-cases/acn-wire/040_wire_test.py" "$out" >"$out/wire.out" 2>&1 || { grep -v '^[0-9]' "$out/wire.out" | head -20; exit 1; }
diff "$work/model040.txt" "$out/wire.out"
echo "acn-wire 040 (Python) OK"

# Cycle pw2 (Issues 422 / 423 / 424 / 444; 048.asn1 at word size 8, 048b at word size 4): present-when arithmetic is
# exact or rejected. 048_model.py prints, for every value tuple of 19 types, whether x is present (Python integers, C
# truncating division and remainder); the C and Ada drivers encode each tuple with x present and absent (exactly one
# accepted, the other with the PRESENT_WHEN_EXP_FAILED code), decode the accepted bytes back and print the same table;
# they also decode hand-built messages whose first field is outside its type but inside its ACN encoding (H1 .. H3:
# one per branch of the judge's received-message pass), which must fail without undefined behaviour (C under ASan /
# UBSan) or an exception (Ada). C legacy / --acn-v2 x plain / -slim / -wordSize 4; Ada x plain / -gnata / -slim / msp430
# board, -gnatwae (Ada 'mod' gave 76 wrong rows on master, C did not build: '50000 * 50000' overflowed int). Text
# oracle (no value can see it once a divisor cannot be 0, Issue 444): the Ada expressions use 'rem', 'and then' and
# 'or else'.
python3 -I "$root/test-cases/acn-wire/048_model.py" >"$work/model048.txt"
python3 -I "$root/test-cases/acn-wire/048_model.py" 4 >"$work/model048b.txt"
for mode in legacy v2; do
    flag=--acn-v2
    [ "$mode" = legacy ] && flag=
    for variant in plain slim ws4; do
        g=048
        vflags=
        [ "$variant" = slim ] && vflags=-slim
        [ "$variant" = ws4 ] && { g=048b; vflags="-wordSize 4 -fpWordSize 4"; }
        out=$work/acn048$mode$variant
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler -c -ACN $flag $vflags -equal -o "$out" "$root/test-cases/acn-wire/$g.asn1" \
            "$root/test-cases/acn-wire/$g.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
        cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined \
            -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/${g}_wire_test.c" -o "$out/wire_test"
        "$out/wire_test" >"$out/wire.out" 2>&1 || { grep -E 'FAILED|runtime error' "$out/wire.out" | head -20; exit 1; }
        diff "$work/model$g.txt" "$out/wire.out"
    done
    for variant in "" "-gnata" "-slim" "-msp430"; do
        g=048
        outa=$work/acn048${mode}ada$variant
        mkdir "$outa"
        gflags=
        sflags=
        incs=
        [ "$variant" = -gnata ] && gflags=-gnata
        [ "$variant" = -slim ] && sflags=-slim
        [ "$variant" = -msp430 ] && { g=048b; sflags="-t msp430 -wordSize 4 -fpWordSize 4"; gflags=-gnata
                                      incs="-Isrc -Iasn1rtl -Iboards/msp430"; }
        # shellcheck disable=SC2086
        run_compiler -Ada -ACN $flag $sflags -equal -o "$outa" "$root/test-cases/acn-wire/$g.asn1" \
            "$root/test-cases/acn-wire/$g.acn" 2>"$outa/stderr.txt" || { cat "$outa/stderr.txt"; exit 1; }
        cp "$root/test-cases/acn-wire/${g}_wire_test.adb" "$outa/wire_test.adb"
        # shellcheck disable=SC2086
        (cd "$outa" && gnatmake -q -gnat2012 -gnatwae $gflags $incs wire_test.adb && ./wire_test >wire.out 2>&1) \
            || { grep FAILED "$outa/wire.out" | head -20; exit 1; }
        diff "$work/model$g.txt" "$outa/wire.out"
    done
    # the Ada operators (encoder and decoder: two lines each): C remainder, short-circuit 'and' / 'or'
    pw_count "$work/acn048${mode}ada/pwtwo.adb" "(val.s rem 3 = 2)" 2 "048 R1 rem (Ada $mode)"
    pw_count "$work/acn048${mode}ada/pwtwo.adb" "(adaasn1rtl.Asn1Int (val.d) > 3 and then val.f) or else adaasn1rtl.Asn1Int (val.d) = 0" 2 \
        "048 A1 and then / or else (Ada $mode)"
    pw_count "$work/acn048${mode}ada/pwtwo.adb" "(val.u > 5 and then val.s < 0)" 2 "048 P1 and then (Ada $mode)"
    echo "acn-wire 048 $mode OK"
done
}

part_acn_042_045() {
# Issue 435 (cycle pw4, 042.asn1): an INTEGER ACN field passed to an ENUMERATED determinant parameter holds the selected
# item's position; byte-exact rows for every value of the CHOICE, decoded back; every k = 2 .. 255 rejected with the
# error code and the stream position after k. The alternatives cannot fail in Ada and an empty SEQUENCE whose decoder
# writes the result follows the CHOICE, so only the decoder's own check after its `when others` stops such a k (a
# legacy Ada decoder without it returned success with the CHOICE unset). Legacy and --acn-v2; C with ASan / UBSan
# (no -pedantic-errors: the empty SEQUENCE is a C struct without members), Ada with and without -gnata.
for mode in legacy v2; do
    flag=--acn-v2
    [ "$mode" = legacy ] && flag=
    out=$work/acn042$mode
    mkdir "$out"
    # shellcheck disable=SC2086
    run_compiler -c -ACN $flag -equal -o "$out" "$root/test-cases/acn-wire/042.asn1" "$root/test-cases/acn-wire/042.acn" \
        2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
    cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/acn-wire/042_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    for gnata in "" "-gnata"; do
        out=$work/acn042${mode}ada$gnata
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler -Ada -ACN $flag -equal -o "$out" "$root/test-cases/acn-wire/042.asn1" \
            "$root/test-cases/acn-wire/042.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
        cp "$root/test-cases/acn-wire/042_wire_test.adb" "$out/wire_test.adb"
        (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test >wire.out) \
            || { grep FAILED "$out/wire.out" | head -20; exit 1; }
    done
    echo "acn-wire 042 $mode OK"
done

# Issue 449 (cycle pw4b, 043.asn1): an ACN-inserted ENUMERATED field without properties of its own is written as a
# component of its type: the item numbers of the type's encode-values, the merged ACN of a reference chain (outer link
# first: a three-link chain with item lists on the links), as a direct determinant, as an argument of a parameter of
# another type, forwarded, shared by three consumers (an inconsistent value rejected by the encoder), read from inside
# a component; a field with properties of its own takes the others from its type (Issue 471). Byte-exact rows decoded back;
# the old numbers and gaps rejected by the field's decoder with its code and position. Legacy and --acn-v2; C with
# ASan / UBSan, Ada with and without -gnata (wire_mode.ads names the code of the inconsistent row per mode).
for mode in legacy v2; do
    flag=--acn-v2
    [ "$mode" = legacy ] && flag=
    out=$work/acn043$mode
    mkdir "$out"
    # shellcheck disable=SC2086
    run_compiler -c -ACN $flag -equal -o "$out" "$root/test-cases/acn-wire/043.asn1" "$root/test-cases/acn-wire/043.acn" \
        2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
    cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/acn-wire/043_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    code=acn_wire_enum_field.ERR_ACN_ENCODE_UPDATE_T2_K
    [ "$mode" = v2 ] && code=adaasn1rtl.ERR_ACN_DET_CONSISTENCY_MISMATCH
    for gnata in "" "-gnata"; do
        out=$work/acn043${mode}ada$gnata
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler -Ada -ACN $flag -equal -o "$out" "$root/test-cases/acn-wire/043.asn1" \
            "$root/test-cases/acn-wire/043.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
        cp "$root/test-cases/acn-wire/043_wire_test.adb" "$out/wire_test.adb"
        printf 'with adaasn1rtl;\nwith acn_wire_enum_field;\npackage Wire_Mode is\n   Inconsistent_Code : constant Integer := %s;\nend Wire_Mode;\n' \
            "$code" >"$out/wire_mode.ads"
        # shellcheck disable=SC2086
        (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test >wire.out) \
            || { grep FAILED "$out/wire.out" | head -20; exit 1; }
    done
    echo "acn-wire 043 $mode OK"
done

# Issue 449 (cycle pw4b, 043 with -eee 1), cycle en2: with -eee every ACN codec of an ENUMERATED is switch-free (item
# numbers that are neither the enumeration indexes nor the values come from tables, the --acn-v2 copy of a determinant
# field takes the number its decoder read), and writes the numbers of the switch: the rows of 043_wire_test.c hold
# with -eee too. Text oracles, plain vs -eee 1: (a) no ENUMERATED switch is left with -eee (the decode switch
# `switch (intVal_...)`, the encode arms `intVal_... = <number>;`, the --acn-v2 determinant copy `case <item>:
# k.value = <number>; break;`; CHOICE switches and PatchDet `_patchDetVal` arms never match), while the build without
# -eee has them (keeps the patterns alive); (b) the C ACN functions of the types without an ENUMERATED codec (the
# CHOICEs C* and SP / SD) are identical; (c) the C -atc invalid-stream tests exist for the same ENUMERATED types; (d)
# the whole Ada output is identical (-eee applies to C only, the other languages ignore it).
acn_functions() {
    awk -v keep="$2" '/^[A-Za-z].*_ACN_[A-Za-z0-9_]*\(/ && !/;[ \t]*$/ { on = 1; ok = ($0 ~ keep) } on && ok { print } on && /^}/ { on = 0 }' "$1"
}
invalid_stream_decoders() {
    cat "$1"/test_case_*.c | grep -o 'ret = ![A-Za-z0-9_]*_ACN_Decode(&decodedPDU' | sed 's/ret = !//; s/_ACN_Decode.*//' | sort
}
enum_switch_lines() {
    cat "$@" | grep -cE 'switch *\(intVal_|intVal_[A-Za-z0-9_]* = -?[0-9]+U?L*;|case [A-Za-z0-9_]+: [A-Za-z0-9_]+(\.|->)value = [0-9]+; break;' || true
}
for mode in legacy v2; do
    flag=--acn-v2
    [ "$mode" = legacy ] && flag=
    for eee in plain eee; do
        eeeFlag=
        [ "$eee" = eee ] && eeeFlag="-eee 1"
        for kind in c atc Ada; do
            out=$work/acn043$mode$eee$kind
            mkdir "$out"
            case $kind in
                c) gen="-c" ;;
                atc) gen="-c -atc" ;;
                *) gen="-Ada" ;;
            esac
            # shellcheck disable=SC2086
            run_compiler $gen -ACN $flag $eeeFlag -equal -o "$out" "$root/test-cases/acn-wire/043.asn1" \
                "$root/test-cases/acn-wire/043.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
        done
    done
    out=$work/acn043${mode}eeec
    cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/acn-wire/043_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    n=$(enum_switch_lines "$out/043.c")
    [ "$n" = 0 ] || { echo "043 -eee $mode: $n ENUMERATED switch lines left"; exit 1; }
    n=$(enum_switch_lines "$work/acn043${mode}plainc/043.c")
    [ "$n" -gt 0 ] || { echo "043 $mode: no ENUMERATED switch line found without -eee (pattern out of date)"; exit 1; }
    keep='(^|[ *])(C|C2|C3|CG|CP|CA|CH|CJ|CMV|CU|CO|CM|SP|SD)_ACN_'
    acn_functions "$work/acn043${mode}plainc/043.c" "$keep" >"$work/acn043${mode}plain.fn"
    acn_functions "$out/043.c" "$keep" >"$work/acn043${mode}eee.fn"
    [ -s "$work/acn043${mode}plain.fn" ] || { echo "043 -eee $mode: no ACN function found"; exit 1; }
    diff "$work/acn043${mode}plain.fn" "$work/acn043${mode}eee.fn" \
        || { echo "043 -eee $mode: ACN functions differ from the build without -eee"; exit 1; }
    diff -r -x stderr.txt "$work/acn043${mode}plainAda" "$work/acn043${mode}eeeAda" >/dev/null \
        || { echo "043 -eee $mode: the Ada output differs from the output without -eee (Ada ignores -eee)"; exit 1; }
    invalid_stream_decoders "$work/acn043${mode}plainatc" >"$work/acn043${mode}plain.inv"
    invalid_stream_decoders "$work/acn043${mode}eeeatc" >"$work/acn043${mode}eee.inv"
    [ -s "$work/acn043${mode}plain.inv" ] || { echo "043 -eee $mode: no invalid-stream test found"; exit 1; }
    diff "$work/acn043${mode}plain.inv" "$work/acn043${mode}eee.inv" \
        || { echo "043 -eee $mode: -atc invalid-stream tests differ from the build without -eee"; exit 1; }
    echo "acn-wire 043 -eee $mode OK"
done

# Cycle en1 (044.asn1): without encode-values an ENUMERATED item is written as its enumeration index (X.691 13.1, the
# position after sorting the items by value, as uPER), for a type the .acn does not name, an inline component without a
# child specification, no properties, its own encoding, ignored item numbers, a reference chain, automatic numbering, a
# constraint removing an item, an ACN-inserted determinant field (also with properties of its own, through the chain);
# before, the declaration position. Byte-exact rows decoded back, the indexes past the last item rejected with the code
# and position. Legacy and --acn-v2; C without and with -eee 1 (the same rows) under ASan / UBSan, Ada without and with
# -gnata (with --acn-v2 the determinant field is written by its patch).
for mode in legacy v2; do
    flag=--acn-v2
    [ "$mode" = legacy ] && flag=
    for eee in plain eee; do
        eeeFlag=
        [ "$eee" = eee ] && eeeFlag="-eee 1"
        out=$work/acn044$mode$eee
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler -c -ACN $flag $eeeFlag -equal -o "$out" "$root/test-cases/acn-wire/044.asn1" \
            "$root/test-cases/acn-wire/044.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
        cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
            -I "$out" "$out"/*.c "$root/test-cases/acn-wire/044_wire_test.c" -o "$out/wire_test"
        "$out/wire_test"
    done
    for gnata in "" "-gnata"; do
        out=$work/acn044${mode}ada$gnata
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler -Ada -ACN $flag -equal -o "$out" "$root/test-cases/acn-wire/044.asn1" \
            "$root/test-cases/acn-wire/044.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
        cp "$root/test-cases/acn-wire/044_wire_test.adb" "$out/wire_test.adb"
        # shellcheck disable=SC2086
        (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test >wire.out) \
            || { grep FAILED "$out/wire.out" | head -20; exit 1; }
    done
    echo "acn-wire 044 $mode OK"
done

# Cycle en2 (045.asn1, 045b.asn1): with -eee the ACN codecs of every ENUMERATED are switch-free and write the numbers
# of the switch for every numbering: declaration, value and number order all different, 16 bits with gaps, subtypes,
# constrained types with and without item numbers, one item in 0 / 8 bits, BCD, ASCII, little-endian 32 bits with
# numbers above INT32_MAX, 64 bits with numbers above INT64_MAX (045b, ws8 only), component sites (an item list
# replacing the type's, own encode-values, inline, SEQUENCE OF element), a three-link chain, determinant fields,
# mirrored inline types in CHOICE alternatives, two sites whose access paths give the same C identifier. Every item
# encoded, every code of the fields up to 16 bits decoded (ret, code, position, item); legacy and --acn-v2, C without
# and with -eee 1 (the same rows, the model in 045_wire_test.c), ws8 and ws4, ASan / UBSan; no ENUMERATED switch left
# with -eee (enum_switch_lines above).
for ws in 8 4; do
    for mode in legacy v2; do
        flag=--acn-v2
        [ "$mode" = legacy ] && flag=
        for eee in plain eee; do
            eeeFlag=
            [ "$eee" = eee ] && eeeFlag="-eee 1"
            out=$work/acn045$ws$mode$eee
            mkdir "$out"
            if [ "$ws" = 8 ]; then
                # shellcheck disable=SC2086
                run_compiler -c -ACN $flag $eeeFlag -equal -o "$out" "$root/test-cases/acn-wire/045.asn1" \
                    "$root/test-cases/acn-wire/045.acn" "$root/test-cases/acn-wire/045b.asn1" \
                    "$root/test-cases/acn-wire/045b.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
                cc -std=c11 -Wall -Wextra -Werror -DWIDE64 -fsanitize=address,undefined -fno-sanitize-recover=undefined \
                    -I "$out" "$out"/*.c "$root/test-cases/acn-wire/045_wire_test.c" -o "$out/wire_test"
            else
                # shellcheck disable=SC2086
                run_compiler -c -ACN $flag $eeeFlag -equal -wordSize 4 -fpWordSize 4 -o "$out" \
                    "$root/test-cases/acn-wire/045.asn1" "$root/test-cases/acn-wire/045.acn" 2>"$out/stderr.txt" \
                    || { cat "$out/stderr.txt"; exit 1; }
                cc -std=c11 -Wall -Wextra -Werror -DWORD_SIZE=4 -DFP_WORD_SIZE=4 -fsanitize=address,undefined \
                    -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$root/test-cases/acn-wire/045_wire_test.c" \
                    -o "$out/wire_test"
            fi
            "$out/wire_test" >"$out/wire.out" || { head -20 "$out/wire.out"; tail -1 "$out/wire.out"; exit 1; }
            if [ "$eee" = eee ]; then
                n=$(enum_switch_lines "$out"/045*.c)
                [ "$n" = 0 ] || { echo "045 -eee $mode ws$ws: $n ENUMERATED switch lines left"; exit 1; }
            fi
        done
        echo "acn-wire 045 ws$ws $mode OK"
    done
done
}

part_acn_045_eee() {
# Cycle en2 (045c.asn1, 045d.asn1, Issue 466): with -eee the values array of an ENUMERATED and its count are declared
# in the header (extern), so an ACN field of a type declared later in the same file (Fwd) and the types of another
# input file (D ::= A, a subtype, components) compile; before, the array was private to the declaring file's .c. C,
# -uPER -ACN, legacy and --acn-v2, without and with -eee 1, -std=c99 -pedantic -Werror, ASan / UBSan; the four
# encoding sets with -eee 1 build (the validators use the arrays without any encoding).
for mode in legacy v2; do
    flag=--acn-v2
    [ "$mode" = legacy ] && flag=
    for eee in plain eee; do
        eeeFlag=
        [ "$eee" = eee ] && eeeFlag="-eee 1"
        out=$work/acn045c$mode$eee
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler -c -uPER -ACN $flag $eeeFlag -equal -o "$out" "$root/test-cases/acn-wire/045c.asn1" \
            "$root/test-cases/acn-wire/045c.acn" "$root/test-cases/acn-wire/045d.asn1" \
            "$root/test-cases/acn-wire/045d.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
        cc -std=c99 -pedantic -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
            -I "$out" "$out"/*.c "$root/test-cases/acn-wire/045c_wire_test.c" -o "$out/wire_test"
        "$out/wire_test"
    done
    echo "acn-wire 045c $mode OK"
done
for enc in -uPER -XER none -ACN; do
    out=$work/acn045conly$enc
    mkdir "$out"
    encFlag=$enc
    [ "$enc" = none ] && encFlag=
    # shellcheck disable=SC2086
    run_compiler -c $encFlag -eee 1 -o "$out" "$root/test-cases/acn-wire/045c.asn1" "$root/test-cases/acn-wire/045c.acn" \
        "$root/test-cases/acn-wire/045d.asn1" "$root/test-cases/acn-wire/045d.acn" 2>"$out/stderr.txt" \
        || { cat "$out/stderr.txt"; exit 1; }
    (cd "$out" && cc -std=c99 -pedantic -Wall -Wextra -Werror -c ./*.c)
done
echo "acn-wire 045c builds OK"

# Cycle en2 (George 2026-12-20, Issues 464 / 465 / 467): -eee applies to the C code only. Ada, Python, Scala and Rust
# ignore it with a warning on stderr (asn1scc: warning: -eee ... ignored for <language>) and generate exactly what they
# generate without it (before, their -eee code did not build or had empty ENUMERATED codecs). The whole output with and
# without -eee 1 (uPER + ACN, -atc; Ada also --acn-v2) for 043, 044, 045 / 045b, 045c / 045d and uper-wire 017.
eee_inputs() {
    case $1 in
        017) echo "$root/test-cases/uper-wire/017.asn1" ;;
        045) echo "$root/test-cases/acn-wire/045.asn1 $root/test-cases/acn-wire/045.acn $root/test-cases/acn-wire/045b.asn1 $root/test-cases/acn-wire/045b.acn" ;;
        045c) echo "$root/test-cases/acn-wire/045c.asn1 $root/test-cases/acn-wire/045c.acn $root/test-cases/acn-wire/045d.asn1 $root/test-cases/acn-wire/045d.acn" ;;
        *) echo "$root/test-cases/acn-wire/$1.asn1 $root/test-cases/acn-wire/$1.acn" ;;
    esac
}
for lang in Ada python Scala Rust; do
    modes=legacy
    [ "$lang" = Ada ] && modes="legacy v2"
    for mode in $modes; do
        flag=
        [ "$mode" = v2 ] && flag=--acn-v2
        for t in 043 044 045 045c 017; do
            # the Scala backend stops on 043 without -eee too (StgScala/ProofGen.fs acnTypeSizeExpr: TODO)
            [ "$lang$t" = Scala043 ] && continue
            for eee in plain eee; do
                eeeFlag=
                [ "$eee" = eee ] && eeeFlag="-eee 1"
                out=$work/eee-$lang$mode$t$eee
                mkdir "$out"
                # shellcheck disable=SC2046,SC2086
                run_compiler -$lang -uPER -ACN -atc $flag $eeeFlag -equal -typePrefix ASN1SCC_ -renamePolicy 3 -o "$out" \
                    $(eee_inputs $t) 2>"$out.stderr" || { cat "$out.stderr"; exit 1; }
            done
            grep -q ": warning: -eee (efficient enumerations) is implemented for C only: ignored for " "$work/eee-$lang$mode${t}eee.stderr" \
                || { echo "-$lang -eee 1 ($t): no warning"; cat "$work/eee-$lang$mode${t}eee.stderr"; exit 1; }
            if grep -q "eee" "$work/eee-$lang$mode${t}plain.stderr"; then echo "-$lang ($t): a -eee warning without -eee"; exit 1; fi
            diff -r "$work/eee-$lang$mode${t}plain" "$work/eee-$lang$mode${t}eee" >/dev/null \
                || { echo "-$lang $mode -eee 1 ($t): the output differs from the output without -eee"; exit 1; }
        done
    done
    echo "-$lang ignores -eee OK"
done
}

part_acn_046() {
# Cycle if1 (046.asn1, 046b.asn1; q/issues.md Issue 469): an --acn-v2 ENUMERATED determinant field encoded with BCD or
# ASCII of a fixed size or two's complement little-endian is patched; before, it was never patched (encoder
# "uninitialised", decoder 0, C -Werror and Ada did not build). Shapes: beside the field, through a parameter, two
# CHOICEs sharing it (consistent / inconsistent), in a SEQUENCE OF element, an absent OPTIONAL consumer (fallback), one
# item through a parameter (the Ada contract constant, -gnata), and an INTEGER BCD field consumed beside it (not
# deferred). C (ASan / UBSan, ws8 and ws4, legacy and --acn-v2): hand-written bytes from bits 0 and 3, rejection rows,
# and a dump of every code of each field decoded (ret, error code by name, position, the CHOICE): the --acn-v2 dump
# equals the legacy one. Ada (x86 board, 046 and 046b: its negative item numbers compile with --acn-v2 since cycle ad1,
# Issue 460) with and without -gnata.
for ws in 8 4; do
    for mode in legacy v2; do
        flag=
        def=
        [ "$mode" = v2 ] && { flag=--acn-v2; def=-DACN_V2; }
        wsFlags=
        wsDefs=
        [ "$ws" = 4 ] && { wsFlags="-wordSize 4 -fpWordSize 4"; wsDefs="-DWORD_SIZE=4 -DFP_WORD_SIZE=4"; }
        out=$work/acn046$ws$mode
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler -c -ACN $flag $wsFlags -equal -o "$out" "$root/test-cases/acn-wire/046.asn1" \
            "$root/test-cases/acn-wire/046.acn" "$root/test-cases/acn-wire/046b.asn1" "$root/test-cases/acn-wire/046b.acn" \
            2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
        # shellcheck disable=SC2086
        cc -std=c11 -Wall -Wextra -Werror $def $wsDefs -fsanitize=address,undefined -fno-sanitize-recover=undefined \
            -I "$out" "$out"/*.c "$root/test-cases/acn-wire/046_wire_test.c" -o "$out/wire_test"
        "$out/wire_test" "$out/dump.txt"
    done
    # Cycle dp1 (Issue 470): the patches write the item's number with the field's own encoder (before, its precomputed
    # bits), one text per encoding (acn-wire/063 has the bytes of every encoding).
    for lit in "Acn_PatchDet_BCD_ConstSize((asn1SccUint)42, pBitStrm, 8, &k, pErrCode);" "_patchDetVal = 142; break;" \
        "Acn_PatchDet_UInt_ASCII_ConstSize((asn1SccUint)_patchDetVal, pBitStrm, 16, PO16_pp_d, pErrCode);" \
        "Acn_PatchDet_SInt_ASCII_ConstSize((asn1SccUint)-5, pBitStrm, 24, &k, pErrCode);" "_patchDetVal = -70000; break;" \
        "Acn_PatchDet_TwosComplement_LE((asn1SccUint)-5, pBitStrm, 16, &k, pErrCode);"; do
        grep -qF "$lit" "$work/acn046${ws}v2/046.c" "$work/acn046${ws}v2/046b.c" \
            || { echo "046 ws$ws --acn-v2: patch value text not found: $lit"; exit 1; }
    done
    cmp -s "$work/acn046${ws}legacy/dump.txt" "$work/acn046${ws}v2/dump.txt" || {
        echo "046 ws$ws: the --acn-v2 decode dump differs from the legacy one"
        diff "$work/acn046${ws}legacy/dump.txt" "$work/acn046${ws}v2/dump.txt" | head -20
        exit 1
    }
    echo "acn-wire 046 ws$ws OK"
done
for mode in legacy v2; do
    flag=
    [ "$mode" = v2 ] && flag=--acn-v2
    for gnata in "" "-gnata"; do
        out=$work/acn046${mode}ada$gnata
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler -Ada -ACN $flag -equal -o "$out" "$root/test-cases/acn-wire/046.asn1" \
            "$root/test-cases/acn-wire/046.acn" "$root/test-cases/acn-wire/046b.asn1" \
            "$root/test-cases/acn-wire/046b.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
        cp "$root/test-cases/acn-wire/046_wire_test.adb" "$out/wire_test.adb"
        # shellcheck disable=SC2086
        (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test $mode >wire.out) \
            || { grep FAILED "$out/wire.out" | head -20; exit 1; }
    done
    echo "acn-wire 046 (Ada) $mode OK"
done
# The Ada --acn-v2 text: the contract constant of the one-item field (PO16: 37), a negative item number as the ref's
# unsigned value Asn1UInt'Last - k (Issue 460, cycle ad1; -5: 'Last - 4, -70000: 'Last - 69999): patch values, fallbacks,
# the case labels and the decode copy of the specialised decoder.
out=$work/acn046adatext
mkdir "$out"
run_compiler -Ada -ACN --acn-v2 -equal -o "$out" "$root/test-cases/acn-wire/046.asn1" "$root/test-cases/acn-wire/046.acn" \
    "$root/test-cases/acn-wire/046b.asn1" "$root/test-cases/acn-wire/046b.acn" 2>"$out/stderr.txt" \
    || { cat "$out/stderr.txt"; exit 1; }
for lit in "Acn_PatchDet_BCD_ConstSize(adaasn1rtl.Asn1UInt(42), bs, k, 8, result);" "PO16_pp_d.Value = 37)" \
    "Acn_PatchDet_UInt_ASCII_ConstSize(adaasn1rtl.Asn1UInt(patchDetVal), bs, PO16_pp_d, 16, result);" \
    "Acn_PatchDet_Int_ASCII_ConstSize(adaasn1rtl.Asn1UInt(adaasn1rtl.Asn1UInt'Last - 4), bs, k, 24, result);" \
    "Acn_PatchDet_TwosComplement_LE(adaasn1rtl.Asn1UInt(adaasn1rtl.Asn1UInt'Last - 4), bs, k, 16, result);" \
    "when adaasn1rtl.Asn1UInt'Last - 4 =>" "when adaasn1rtl.Asn1UInt'Last - 69999 =>" \
    "=> adaasn1rtl.Asn1UInt(adaasn1rtl.Asn1UInt'Last - 4),"; do
    grep -qF "$lit" "$out"/acn_wire_det_enc*.adb \
        || { echo "046 Ada --acn-v2: patch value text not found: $lit"; exit 1; }
done
echo "acn-wire 046 patch value texts OK"
}

part_acn_049() {
# Cycle pw5 (q/issues.md Issues 436 / 103; 049.asn1 at word size 8, 049b at word size 4, both with 049top.asn1): mapped
# ACN INTEGER fields. The mapping functions take and return the RTL integer type of the encoding also with -slim, where
# the field types are narrower: the decoder reads the wire value into a temporary of that type, maps it, checks the
# field's range (code ERR_ACN_DECODE_<T>_<F>, position after the field), then converts. 049_model.py prints the rows
# (every wire value of the 8 / 16 bit fields, hostile wire values whose mapped value wraps or exceeds the field, a
# CONTAINING and a size sized by mapped fields, a plain INTEGER field, a mapped type assignment, a signed field
# narrower than its wire, wire reads that fail: ASCII / BCD non-digits) and the expected output; C without -slim decodes
# in place (the type's validator or the consumer rejects). Master: C / Ada -slim did not build (conflicting
# declarations, no RTL read of 8 wire bits into a 16-bit type, Ada assigned the 64-bit value), C plain ignored the
# mapping function of a twos-complement 16-bit big-endian field. All 24 legs: C legacy / --acn-v2 x plain / -slim /
# -wordSize 4 / -wordSize 4 -slim (ASan / UBSan), Ada legacy / --acn-v2 x plain / -gnata / -slim / -slim -gnata x x86 /
# msp430 board (CI runs no other Ada --acn-v2 -slim, C ws4 -slim or msp430 -slim leg). Text check: each generated C file
# declares each mapping function it calls once, with asn1SccUint / asn1SccSint (master: the field's type).
for mode in legacy v2; do
    flag=
    [ "$mode" = v2 ] && flag=--acn-v2
    for variant in plain slim ws4 ws4slim; do
        g=049
        ws=8
        inplace=1
        vflags=
        case $variant in
            slim) vflags=-slim; inplace=0 ;;
            ws4) vflags="-wordSize 4 -fpWordSize 4"; ws=4; g=049b ;;
            ws4slim) vflags="-slim -wordSize 4 -fpWordSize 4"; ws=4; g=049b; inplace=0 ;;
        esac
        out=$work/acn049$mode$variant
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler -c -ACN $flag $vflags -equal -o "$out" "$root/test-cases/acn-wire/$g.asn1" \
            "$root/test-cases/acn-wire/$g.acn" "$root/test-cases/acn-wire/049top.asn1" \
            "$root/test-cases/acn-wire/049top.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
        for unit in "$g:minus10 neg plus100 plus200 sub5 times10" "049top:plus200 sub5"; do
            file=$out/${unit%%:*}.c
            expected=
            for fn in ${unit#*:}; do
                t=asn1SccUint
                [ "$fn" = neg ] && t=asn1SccSint
                expected="$expected
extern $t ${fn}_decode($t);
extern $t ${fn}_encode($t);"
            done
            printf '%s\n' "$expected" | sed '1d' | LC_ALL=C sort >"$out/decl.expected"
            grep -E '^extern .*_(en|de)code\(' "$file" | LC_ALL=C sort >"$out/decl.txt" || true
            diff "$out/decl.expected" "$out/decl.txt" \
                || { echo "049 $mode $variant: mapping function declarations of $file"; exit 1; }
        done
        cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined \
            -fno-sanitize-recover=undefined -I "$out" -I "$root/test-cases/acn-wire/049.helpers" "$out"/*.c \
            "$root/test-cases/acn-wire/049.helpers/mappers.c" "$root/test-cases/acn-wire/049_wire_test.c" -o "$out/wire_test"
        python3 -I "$root/test-cases/acn-wire/049_model.py" input $ws >"$out/input.txt"
        "$out/wire_test" <"$out/input.txt" >"$out/wire.out" 2>&1 \
            || { grep -E 'FAILED|runtime error' "$out/wire.out" | head -20; exit 1; }
        python3 -I "$root/test-cases/acn-wire/049_model.py" expect $ws $inplace >"$out/model.txt"
        diff "$out/model.txt" "$out/wire.out" | head -40
        cmp -s "$out/model.txt" "$out/wire.out" || { echo "049 C $mode $variant: rows differ"; exit 1; }
    done
    for board in x86 msp430; do
        for variant in plain gnata slim slimgnata; do
            g=049
            ws=8
            sflags=
            incs=
            if [ "$board" = msp430 ]; then
                g=049b; ws=4; sflags="-t msp430 -wordSize 4 -fpWordSize 4"; incs="-Isrc -Iasn1rtl -Iboards/msp430"
            fi
            gflags=
            case $variant in
                slim*) sflags="$sflags -slim" ;;
            esac
            case $variant in
                *gnata) gflags=-gnata ;;
            esac
            outa=$work/acn049${mode}ada$board$variant
            mkdir "$outa"
            # shellcheck disable=SC2086
            run_compiler -Ada -ACN $flag $sflags -equal -o "$outa" "$root/test-cases/acn-wire/$g.asn1" \
                "$root/test-cases/acn-wire/$g.acn" "$root/test-cases/acn-wire/049top.asn1" \
                "$root/test-cases/acn-wire/049top.acn" 2>"$outa/stderr.txt" || { cat "$outa/stderr.txt"; exit 1; }
            cp "$root/test-cases/acn-wire/049_wire_test.adb" "$outa/wire_test.adb"
            cp "$root/test-cases/acn-wire/049.helpers/test_mappers.ads" "$outa/"
            python3 -I "$root/test-cases/acn-wire/049_model.py" input $ws >"$outa/input.txt"
            # shellcheck disable=SC2086
            (cd "$outa" && gnatmake -q -gnat2012 -gnatwae $gflags $incs wire_test.adb && ./wire_test <input.txt >wire.out 2>&1) \
                || { grep FAILED "$outa/wire.out" | head -20; exit 1; }
            # -gnata: the mapped ASCII / BCD reads (TC, TD) pass the RTL precondition since cycle ad1 (q/issues.md
            # Issue 472: their bounds are capped at the encoding's range); before, every one failed it
            python3 -I "$root/test-cases/acn-wire/049_model.py" expect $ws 0 >"$outa/model.txt"
            diff "$outa/model.txt" "$outa/wire.out" | head -40
            cmp -s "$outa/model.txt" "$outa/wire.out" || { echo "049 Ada $mode $board $variant: rows differ"; exit 1; }
        done
    done
    echo "acn-wire 049 $mode OK"
done
}

part_acn_050() {
# Cycle pw6 (q/issues.md Issue 475; 050.asn1 at word size 8, 050b at word size 4, 050v2 = the --acn-v2 only shapes):
# the encoder of an ACN INTEGER with a mapping-function writes f_encode(value) only when the field's encoding can hold
# it, else fails with the field's ACN encode error code (position after the parts written before; --acn-v2: a patched
# field is checked at its patch). 050_model.py prints the rows (every class at the bounds of its encoding, no check for
# the widest classes / null-terminated / size 0, length / CONTAINING / fallback / CHOICE determinants, a signed
# determinant as wide as the runtime type (no check; --acn-v2 patches a negative value), the code of a field patched by
# a child's function, two consumers (also inconsistent), SEQUENCE OF elements, a mapped type assignment in a CHOICE and
# an OPTIONAL component, a field whose holder is absent with its consumer absent / present, the CONTAINING region of a
# CHOICE) and the expected lines.
# Master: truncated bytes, C assertion aborts, Ada precondition failures (-gnata) and Constraint_Error (signed --acn-v2
# patch). C 8 legs (legacy / --acn-v2 x plain / -slim x word size 8 / 4, ASan / UBSan, a rejection must leave the
# overflow flag clear), Ada 12 legs (legacy / --acn-v2 x -gnata / -gnatp / -slim x x86 / msp430). Ada -gnata legacy
# also checks the TZ0 rows since cycle ad1 (q/issues.md Issue 478: the RTL precondition of the 0-bit write accepts any
# mapped value; before, f_encode != 0 failed it).
for mode in legacy v2; do
    flag=
    files2=
    defs=
    if [ "$mode" = v2 ]; then
        flag=--acn-v2; defs=-DACN_WIRE_V2
        files2="$root/test-cases/acn-wire/050v2.asn1 $root/test-cases/acn-wire/050v2.acn"
    fi
    for variant in plain slim ws4 ws4slim; do
        g=050; ws=8; vflags=; wdef=
        case $variant in
            slim) vflags=-slim ;;
            ws4) vflags="-wordSize 4 -fpWordSize 4"; ws=4; g=050b; wdef=-DACN_WIRE_WS4 ;;
            ws4slim) vflags="-slim -wordSize 4 -fpWordSize 4"; ws=4; g=050b; wdef=-DACN_WIRE_WS4 ;;
        esac
        out=$work/acn050$mode$variant
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler -c -ACN $flag $vflags -o "$out" "$root/test-cases/acn-wire/$g.asn1" \
            "$root/test-cases/acn-wire/$g.acn" $files2 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
        # shellcheck disable=SC2086
        cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined \
            -fno-sanitize-recover=undefined $defs $wdef -I "$out" -I "$root/test-cases/acn-wire/050.helpers" "$out"/*.c \
            "$root/test-cases/acn-wire/050.helpers/enc_mappers.c" "$root/test-cases/acn-wire/050_wire_test.c" \
            -o "$out/wire_test"
        python3 -I "$root/test-cases/acn-wire/050_model.py" input $ws $mode >"$out/input.txt"
        "$out/wire_test" <"$out/input.txt" >"$out/wire.out" 2>&1 \
            || { grep -E 'FAILED|runtime error' "$out/wire.out" | head -20; exit 1; }
        python3 -I "$root/test-cases/acn-wire/050_model.py" expect $ws $mode >"$out/model.txt"
        diff "$out/model.txt" "$out/wire.out" | head -40
        cmp -s "$out/model.txt" "$out/wire.out" || { echo "050 C $mode $variant: rows differ"; exit 1; }
    done
    for board in x86 msp430; do
        for variant in gnata gnatp slim; do
            g=050; ws=8; sflags=; incs=; gflags=
            if [ "$board" = msp430 ]; then
                g=050b; ws=4; sflags="-t msp430 -wordSize 4 -fpWordSize 4"; incs="-Isrc -Iasn1rtl -Iboards/msp430"
            fi
            case $variant in
                gnata) gflags=-gnata ;;
                gnatp) gflags=-gnatp ;;
                slim) sflags="$sflags -slim" ;;
            esac
            outa=$work/acn050${mode}ada$board$variant
            mkdir "$outa"
            # shellcheck disable=SC2086
            run_compiler -Ada -ACN $flag $sflags -o "$outa" "$root/test-cases/acn-wire/$g.asn1" \
                "$root/test-cases/acn-wire/$g.acn" $files2 2>"$outa/stderr.txt" || { cat "$outa/stderr.txt"; exit 1; }
            cp "$root/test-cases/acn-wire/050_wire_test.adb" "$outa/wire_test.adb"
            for f in enc_mappers.ads enc_mappers.adb wire_util.ads wire_util.adb wire_v2.ads; do
                cp "$root/test-cases/acn-wire/050.helpers/$f" "$outa/"
            done
            if [ "$mode" = v2 ]; then
                cp "$root/test-cases/acn-wire/050.helpers/wire_v2_on.adb" "$outa/wire_v2.adb"
            else
                cp "$root/test-cases/acn-wire/050.helpers/wire_v2_off.adb" "$outa/wire_v2.adb"
            fi
            python3 -I "$root/test-cases/acn-wire/050_model.py" input $ws $mode >"$outa/input.txt"
            # shellcheck disable=SC2086
            (cd "$outa" && gnatmake -q -gnat2012 -gnatwae $gflags $incs wire_test.adb && ./wire_test <input.txt >wire.out 2>&1) \
                || { grep FAILED "$outa/wire.out" | head -20; exit 1; }
            python3 -I "$root/test-cases/acn-wire/050_model.py" expect $ws $mode >"$outa/model.txt"
            diff "$outa/model.txt" "$outa/wire.out" | head -40
            cmp -s "$outa/model.txt" "$outa/wire.out" || { echo "050 Ada $mode $board $variant: rows differ"; exit 1; }
        done
    done
    echo "acn-wire 050 $mode OK"
done
}

part_acn_051() {
# Cycle ad1 (051.asn1; q/issues.md Issues 460, 311, 472): Ada --acn-v2 determinants with negative numbers, and the Ada
# digit reads (BCD / ASCII) of unbounded or mapped INTEGER fields. 051_model.py prints the rows and the expected lines:
# ENUMERATED determinants of two's complement 8 / 16 / 5 bits with negative items (beside the field, through a
# parameter, two CHOICEs sharing it, an absent OPTIONAL consumer: the fallback writes the first item -2), a one-item
# negative field through a parameter with two consumers, CHOICE present-when on an INTEGER parameter with negative ACN
# constants (-3; -2147483647 at word size 4), a negative-only determinant whose consumer is absent (rule R2 default -1,
# as legacy: --acn-v2 wrote 0 before), uPER-encoded signed determinants (present-when, a CONTAINING size: the offset of
# a negative minimum is added in Ada, Issue 311), an unbounded BCD size field, a one-character unsigned ASCII field,
# null-terminated BCD (the 32-bit maximum, mapped), digit read failures (code + position). Master: Ada --acn-v2 did not
# compile, C --acn-v2 did not build with -Werror (present-when compared asn1SccUint with -3), Ada -gnata failed the
# digit read preconditions. C (ASan / UBSan) legacy / --acn-v2 x word size 8 / 4, Ada legacy / --acn-v2 x x86 / msp430 /
# x86 with -wordSize 4 (ignored: the null-terminated BCD bound comes from the board) / -t allboards built for
# x86 (the bound of the 20-digit boards, not the narrowest board's) x plain / -gnata. A signed determinant with a
# mapping-function under a negative present-when constant (SM): Ada --acn-v2 passes the switch value through To_Int.
# S12 v0 pins a documented difference: C accepts a value outside the field's type when its consumer is absent, Ada does not
# (Issue 484).
# Text: the literals of the Ada --acn-v2 and C --acn-v2 code.
for mode in legacy v2; do
    flag=
    [ "$mode" = v2 ] && flag=--acn-v2
    for ws in 8 4; do
        wsFlags=
        [ "$ws" = 4 ] && wsFlags="-wordSize 4 -fpWordSize 4"
        out=$work/acn051$mode$ws
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler -c -ACN $flag $wsFlags -o "$out" "$root/test-cases/acn-wire/051.asn1" \
            "$root/test-cases/acn-wire/051.acn" >"$out/stderr.txt" 2>&1 || { cat "$out/stderr.txt"; exit 1; }
        cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined \
            -fno-sanitize-recover=undefined -I "$out" -I "$root/test-cases/acn-wire/051.helpers" "$out"/*.c \
            "$root/test-cases/acn-wire/051.helpers/mappers.c" "$root/test-cases/acn-wire/051_wire_test.c" -o "$out/wire_test"
        python3 -I "$root/test-cases/acn-wire/051_model.py" input >"$out/input.txt"
        "$out/wire_test" <"$out/input.txt" >"$out/wire.out" 2>&1 \
            || { grep -E 'FAILED|runtime error' "$out/wire.out" | head -20; exit 1; }
        python3 -I "$root/test-cases/acn-wire/051_model.py" expect >"$out/model.txt"
        diff "$out/model.txt" "$out/wire.out" | head -40
        cmp -s "$out/model.txt" "$out/wire.out" || { echo "051 C $mode ws$ws: rows differ"; exit 1; }
    done
    for board in x86 msp430 x86w4 x86ab; do
        for gflags in "" "-gnata"; do
            sflags=
            incs=
            case $board in
                msp430) sflags="-t msp430 -wordSize 4 -fpWordSize 4"; incs="-Isrc -Iasn1rtl -Iboards/msp430" ;;
                x86w4) sflags="-wordSize 4 -fpWordSize 4" ;;
                x86ab) sflags="-t allboards"; incs="-Isrc -Iasn1rtl -Iboards/x86" ;;
            esac
            outa=$work/acn051${mode}ada$board$gflags
            mkdir "$outa"
            # shellcheck disable=SC2086
            run_compiler -Ada -ACN $flag $sflags -o "$outa" "$root/test-cases/acn-wire/051.asn1" \
                "$root/test-cases/acn-wire/051.acn" >"$outa/stderr.txt" 2>&1 || { cat "$outa/stderr.txt"; exit 1; }
            cp "$root/test-cases/acn-wire/051_wire_test.adb" "$outa/wire_test.adb"
            cp "$root/test-cases/acn-wire/051.helpers/ad1_mappers.ads" "$outa/"
            python3 -I "$root/test-cases/acn-wire/051_model.py" input >"$outa/input.txt"
            # shellcheck disable=SC2086
            (cd "$outa" && gnatmake -q -gnat2012 -gnatwae $gflags $incs wire_test.adb && ./wire_test <input.txt >wire.out 2>&1) \
                || { grep FAILED "$outa/wire.out" | head -20; exit 1; }
            python3 -I "$root/test-cases/acn-wire/051_model.py" expect ada >"$outa/model.txt"
            diff "$outa/model.txt" "$outa/wire.out" | head -40
            cmp -s "$outa/model.txt" "$outa/wire.out" || { echo "051 Ada $mode $board $gflags: rows differ"; exit 1; }
        done
    done
    echo "acn-wire 051 $mode OK"
done
# The literals (Issue 460): Ada --acn-v2 case labels / decode copy / patch values / present-when on a parameter /
# fallbacks as Asn1UInt'Last - k, the uPER offset of a negative minimum added (Issue 311); C --acn-v2 compares a
# parameter with (asn1SccUint)(-3) and keeps the other literals; the digit read bounds of Ada (Issue 472): the BCD 8 size
# field 0 .. 99, the one-character ASCII field 0 .. 9, null-terminated BCD up to the largest integer of the board.
# No ASN1SCC-COV-009 region: the classifiers do not
# prove a negative label (the decode contract has none either).
for lit in "when adaasn1rtl.Asn1UInt'Last - 1 =>" "when adaasn1rtl.Asn1UInt'Last =>" "when adaasn1rtl.Asn1UInt'Last - 299 =>" \
    "when adaasn1rtl.Asn1UInt'Last - 2 =>" "=> adaasn1rtl.Asn1UInt(adaasn1rtl.Asn1UInt'Last - 3)," \
    "Acn_PatchDet_I8(adaasn1rtl.Asn1UInt(adaasn1rtl.Asn1UInt'Last - 1), bs, k, result);" \
    "Acn_PatchDet_I8(adaasn1rtl.Asn1UInt(adaasn1rtl.Asn1UInt'Last), bs, v, result);" \
    "(SP_ch_v.Value = adaasn1rtl.Asn1UInt'Last - 2)" "(SB_ch_v.Value = adaasn1rtl.Asn1UInt'Last - 2147483646)" \
    "adaasn1rtl.Asn1UInt((patchDetVal + 10))" "Acn_PatchDet_ConstSize((acn_nCount + 5), bs, NC_c_n, 3, result);" \
    "ad1_mappers.dec1_encode(adaasn1rtl.Asn1Int'Base(adaasn1rtl.encoding.To_Int(patchDetVal)))"; do
    grep -qF "$lit" "$work/acn051v2adax86/acn_wire_051.adb" \
        || { echo "051 Ada --acn-v2: text not found: $lit"; exit 1; }
done
for lit in "(SP_ch_v->value == (asn1SccUint)(-3))" "(SB_ch_v->value == (asn1SccUint)(-2147483647))" \
    "case m2_PRESENT: _patchDetVal = -2; break;" "Acn_PatchDet_I8((asn1SccUint)-1, pBitStrm, &v, pErrCode);" \
    "(_patchDetVal - (-10))"; do
    grep -qF "$lit" "$work/acn051v28/051.c" || { echo "051 C --acn-v2: text not found: $lit"; exit 1; }
done
for lit in "Acn_Dec_Int_BCD_ConstSize(bs, NB_n, 0, 99, 2, result);" "Acn_Dec_UInt_ASCII_ConstSize(bs, val, 0, 9, 1, result);" \
    "Acn_Dec_Int_BCD_VarSize_NullTerminated(bs, mapFuncIntVal, 0, 18446744073709551615, result);"; do
    grep -qF "$lit" "$work/acn051legacyadax86/acn_wire_051.adb" \
        || { echo "051 Ada legacy x86: text not found: $lit"; exit 1; }
done
grep -qF "Acn_Dec_Int_BCD_VarSize_NullTerminated(bs, mapFuncIntVal, 0, 4294967295, result);" \
    "$work/acn051legacyadamsp430/src/acn_wire_051.adb" || { echo "051 Ada msp430: null-terminated BCD bound"; exit 1; }
grep -qF "Acn_Dec_Int_BCD_VarSize_NullTerminated(bs, mapFuncIntVal, 0, 18446744073709551615, result);" \
    "$work/acn051legacyadax86w4/acn_wire_051.adb" || { echo "051 Ada x86 -wordSize 4: null-terminated BCD bound"; exit 1; }
grep -qF "Acn_Dec_Int_BCD_VarSize_NullTerminated(bs, mapFuncIntVal, 0, 18446744073709551615, result);" \
    "$work/acn051legacyadax86ab/src/acn_wire_051.adb" || { echo "051 Ada -t allboards: null-terminated BCD bound"; exit 1; }
if grep -l "ASN1SCC-COV-009" "$work/acn051v28/051.c" "$work/acn051v2adax86/acn_wire_051.adb"; then
    echo "051: an ASN1SCC-COV-009 region with a negative label"; exit 1
fi
echo "acn-wire 051 texts OK"
}

part_acn_047() {
# Cycle if1 (047.asn1, 047b.asn1; q/issues.md Issue 457): an ACN-inserted INTEGER / IA5String / NumericString field
# without properties of its own is encoded as a component of its type, with the properties of the whole reference chain
# (before, those of the links above the last one: a uPER field where the component was pos-int / ASCII; 047b did not
# compile). The field and a component of the same chain type give the same hand-written bits; three links with the
# properties in the last or the middle link, a field passed to a parameter, a field with properties of its own (the
# alignment of its type is added: Issue 471), BOOLEAN / NULL chains (unchanged). C (ASan / UBSan)
# and Ada (with and without -gnata), legacy and --acn-v2.
for mode in legacy v2; do
    flag=
    [ "$mode" = v2 ] && flag=--acn-v2
    out=$work/acn047$mode
    mkdir "$out"
    # shellcheck disable=SC2086
    run_compiler -c -ACN $flag -equal -o "$out" "$root/test-cases/acn-wire/047.asn1" "$root/test-cases/acn-wire/047.acn" \
        "$root/test-cases/acn-wire/047b.asn1" "$root/test-cases/acn-wire/047b.acn" 2>"$out/stderr.txt" \
        || { cat "$out/stderr.txt"; exit 1; }
    cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$root/test-cases/acn-wire/047_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    for gnata in "" "-gnata"; do
        out=$work/acn047${mode}ada$gnata
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler -Ada -ACN $flag -equal -o "$out" "$root/test-cases/acn-wire/047.asn1" \
            "$root/test-cases/acn-wire/047.acn" "$root/test-cases/acn-wire/047b.asn1" \
            "$root/test-cases/acn-wire/047b.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
        cp "$root/test-cases/acn-wire/047_wire_test.adb" "$out/wire_test.adb"
        # shellcheck disable=SC2086
        (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test >wire.out) \
            || { grep FAILED "$out/wire.out" | head -20; exit 1; }
    done
    echo "acn-wire 047 $mode OK"
done
}

part_acn_052_053() {
# Cycle ch1 (052.asn1; q/issues.md Issues 190 / 356): an ACN-inserted field of a type defined through others is encoded
# with the constraints of its whole reference chain, as a component of its type (before, with the range / SIZE of the last
# type of the chain), and a NumericString field with the 4-bit characters of a NumericString component. In every SEQUENCE
# the field k and the component c have the same chain type; hand-written bits from bit 0 and bit 3, decoded back; received
# messages rejected with their code and position. D1 .. D7: the consumer in another function (--acn-v2: InitDet /
# PatchDet). C (ASan / UBSan) and Ada (with and without -gnata), legacy and --acn-v2, plain and -slim (the C / Ada type of
# the field's local is the one of the last type of the chain); Python legacy (the codec of a string field is the field's
# own, not the one of the class of its last type). The compiler warns, once per field, of every field whose bits differ from
# those of 4.9.248.0 and of no other one (warned_fields: the SEQUENCE names of the warned lines of the .acn file).
warned_fields() {
    for l in $(sed -n "s/^.*\.acn:\([0-9]*\):[0-9]*: warning: the encoding of ACN field '[^']*' changes: .*/\1/p" "$1"); do
        sed -n "${l}s/^ *\([A-Za-z0-9]*\) .*/\1/p" "$2"
    done | tr '\n' ' '
}
for mode in legacy v2; do
    flag=
    [ "$mode" = v2 ] && flag=--acn-v2
    for slim in "" -slim; do
        out=$work/acn052$mode$slim
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler -c -ACN $flag $slim -equal -o "$out" "$root/test-cases/acn-wire/052.asn1" \
            "$root/test-cases/acn-wire/052.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
        fields=$(warned_fields "$out/stderr.txt" "$root/test-cases/acn-wire/052.acn")
        [ "$fields" = "A1 A2 A3 A4 A5 A7 A8 AX A9 AA AB AC AG AI L1 L2 S1 S2 S3 S4 S6 D1 D2 D3 D4 D5 D6 D7 SH " ] \
            || { echo "acn-wire 052 $mode $slim FAILED: warnings for the fields of $fields"; cat "$out/stderr.txt"; exit 1; }
        for t in "field 'k' changes: the field is now encoded like a component of its type 'K'; asn1scc up to 4.9.248.0 ignored: the constraints of 'K' (it used those of 'Base'). To keep the earlier encoding, use the type 'Base' for the field." \
            "type 'NF'; asn1scc up to 4.9.248.0 ignored: the constraints of 'NF' (it used those of 'N'), the 4-bit characters of NumericString. To keep the earlier encoding, use a type without them." \
            "type 'ND'; asn1scc up to 4.9.248.0 ignored: the 4-bit characters of NumericString. To keep the earlier encoding, use an IA5String type."; do
            grep -qF "$t" "$out/stderr.txt" || { echo "acn-wire 052 $mode FAILED: warning not found: $t"; exit 1; }
        done
        cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
            -I "$out" "$out"/*.c "$root/test-cases/acn-wire/052_wire_test.c" -o "$out/wire_test"
        "$out/wire_test"
        for gnata in "" "-gnata"; do
            out=$work/acn052${mode}ada$slim$gnata
            mkdir "$out"
            # shellcheck disable=SC2086
            run_compiler -Ada -ACN $flag $slim -equal -o "$out" "$root/test-cases/acn-wire/052.asn1" \
                "$root/test-cases/acn-wire/052.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
            cp "$root/test-cases/acn-wire/052_wire_test.adb" "$out/wire_test.adb"
            # shellcheck disable=SC2086
            (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test >wire.out) \
                || { grep FAILED "$out/wire.out" | head -20; exit 1; }
        done
    done
    echo "acn-wire 052 $mode OK"
done
out=$work/acn052python
mkdir "$out"
run_compiler -python -ACN -typePrefix ASN1SCC_ -renamePolicy 3 -fp AUTO -equal -o "$out" \
    "$root/test-cases/acn-wire/052.asn1" "$root/test-cases/acn-wire/052.acn" 2>"$out/stderr.txt" \
    || { cat "$out/stderr.txt"; exit 1; }
python3 -I "$root/test-cases/acn-wire/052_wire_test.py" "$out"
# The ICD row of such a field: the constraints of the chain and the size on the wire
out=$work/acn052icd
mkdir "$out"
run_compiler -c -ACN -icdAcn "$out/icd.html" -o "$out" "$root/test-cases/acn-wire/052.asn1" \
    "$root/test-cases/acn-wire/052.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
python3 -I - "$out/icd.html" <<'EOF'
import re, sys
rows = re.findall(r"<tr.*?</tr>", open(sys.argv[1]).read(), re.S)
rows = [re.sub(r"(\| *)+", "|", re.sub(r"\s+", " ", re.sub("<[^>]*>", "|", r))) for r in rows]
for want in ("|1|k|always|Base|(0 .. 10)(0 .. 3)|2|2|", "|2|c|always|K|(0 .. 10)(0 .. 3)|2|2|"):
    if want not in rows:
        sys.exit("acn-wire 052 FAILED: ICD row not found: " + want)
EOF
echo "acn-wire 052 ICD OK"

# Cycle ch1 (052b.asn1; q/issues.md Issue 471): an ACN-inserted field with properties of its own takes the others from its
# type (item numbers included), as a component of the type at a site with the same properties: hand-written bits, field =
# component. C (ASan / UBSan) and Ada (with and without -gnata), legacy and --acn-v2. The compiler warns, once per field
# (not per use of its SEQUENCE: Rep), of the fields whose encoding differs from the one of earlier versions, and of no
# other field: the fields marked W in 052b.asn1.
for mode in legacy v2; do
    flag=
    [ "$mode" = v2 ] && flag=--acn-v2
    out=$work/acn052b$mode
    mkdir "$out"
    # shellcheck disable=SC2086
    run_compiler -c -ACN $flag -equal -o "$out" "$root/test-cases/acn-wire/052b.asn1" \
        "$root/test-cases/acn-wire/052b.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
    cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" -I "$root/test-cases/acn-wire/052b.helpers" "$out"/*.c "$root/test-cases/acn-wire/052b_wire_test.c" \
        -o "$out/wire_test"
    "$out/wire_test"
    fields=$(warned_fields "$out/stderr.txt" "$root/test-cases/acn-wire/052b.acn")
    [ "$fields" = "O1 O6 O7 O8 O9 O11 O13 O14 O16 O17 O19 O23 O24 " ] \
        || { echo "acn-wire 052b $mode FAILED: warnings for the fields of $fields"; cat "$out/stderr.txt"; exit 1; }
    # the older warning about O24's endianness: once (the form of the field in 4.9.248.0 is built without output)
    [ "$(grep -c "endianness property has no effect here" "$out/stderr.txt")" -eq 1 ] || { cat "$out/stderr.txt"; exit 1; }
    for t in "type 'E'; asn1scc up to 4.9.248.0 ignored: encode-values, encoding, size, the item numbers. To keep the earlier encoding, use a type without them." \
        "type 'L'; asn1scc up to 4.9.248.0 ignored: endianness. To keep the earlier encoding, write 'endianness big' at the field."; do
        grep -qF "$t" "$out/stderr.txt" || { echo "acn-wire 052b $mode FAILED: warning not found: $t"; exit 1; }
    done
    for gnata in "" "-gnata"; do
        out=$work/acn052b${mode}ada$gnata
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler -Ada -ACN $flag -equal -o "$out" "$root/test-cases/acn-wire/052b.asn1" \
            "$root/test-cases/acn-wire/052b.acn" 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
        cp "$root/test-cases/acn-wire/052b_wire_test.adb" "$out/wire_test.adb"
        cp "$root/test-cases/acn-wire/052b.helpers/ch1_mappers.ads" "$out/"
        # shellcheck disable=SC2086
        (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test >wire.out) \
            || { grep FAILED "$out/wire.out" | head -20; exit 1; }
    done
    echo "acn-wire 052b $mode OK"
done

# Cycle ch1 (053.asn1 with 053_types.asn1; code review r1, R1): an ACN-inserted field whose type is imported from another module
# is encoded like a component of the type, with the ACN of the type in the other module's ACN file (before, that ACN was not
# found, and an imported ENUMERATED was rejected). Field = component, hand-written bits; the warnings; C (ASan / UBSan) and
# Ada (with and without -gnata), legacy and --acn-v2, plain and -slim; Python legacy.
in053="$root/test-cases/acn-wire/053.asn1 $root/test-cases/acn-wire/053_types.asn1 $root/test-cases/acn-wire/053.acn $root/test-cases/acn-wire/053_types.acn"
for mode in legacy v2; do
    flag=
    [ "$mode" = v2 ] && flag=--acn-v2
    for slim in "" -slim; do
        out=$work/acn053$mode$slim
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler -c -ACN $flag $slim -equal -o "$out" $in053 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
        fields=$(warned_fields "$out/stderr.txt" "$root/test-cases/acn-wire/053.acn")
        [ "$fields" = "U V Y Y3 KA EM EP SA NA BA ZA PA " ] && [ "$(wc -l <"$out/stderr.txt")" -eq 12 ] \
            || { echo "acn-wire 053 $mode $slim FAILED: warnings for the fields of $fields"; cat "$out/stderr.txt"; exit 1; }
        cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
            -I "$out" "$out"/*.c "$root/test-cases/acn-wire/053_wire_test.c" -o "$out/wire_test"
        "$out/wire_test"
        for gnata in "" "-gnata"; do
            out=$work/acn053${mode}ada$slim$gnata
            mkdir "$out"
            # shellcheck disable=SC2086
            run_compiler -Ada -ACN $flag $slim -equal -o "$out" $in053 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
            cp "$root/test-cases/acn-wire/053_wire_test.adb" "$out/wire_test.adb"
            # shellcheck disable=SC2086
            (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test >wire.out) \
                || { grep FAILED "$out/wire.out" | head -20; exit 1; }
        done
    done
    echo "acn-wire 053 $mode OK"
done
out=$work/acn053python
mkdir "$out"
# shellcheck disable=SC2086
run_compiler -python -ACN -typePrefix ASN1SCC_ -renamePolicy 3 -fp AUTO -equal -o "$out" $in053 2>"$out/stderr.txt" \
    || { cat "$out/stderr.txt"; exit 1; }
python3 -I "$root/test-cases/acn-wire/053_wire_test.py" "$out"
}

part_acn_054_056() {
# Cycle fe1 (054.asn1; q/issues.md Issue 476): a mapping-function at a type assignment without an encoding, called by the fields
# of the type, which add one (a mapping-function that no codec calls is an error: 00-ExpectToFail/061). Bytes by hand,
# C (ASan / UBSan) and Ada (with and without -gnata), legacy and --acn-v2.
for mode in legacy v2; do
    flag=
    [ "$mode" = v2 ] && flag=--acn-v2
    out=$work/acn054$mode
    mkdir "$out"
    # shellcheck disable=SC2086
    run_compiler -c -ACN $flag -equal -o "$out" "$root/test-cases/acn-wire/054.asn1" "$root/test-cases/acn-wire/054.acn" 2>"$out/stderr.txt" \
        || { cat "$out/stderr.txt"; exit 1; }
    cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" -I "$root/test-cases/acn-wire/054.helpers" "$out"/*.c "$root/test-cases/acn-wire/054.helpers/plus_mapping.c" \
        "$root/test-cases/acn-wire/054_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    for gnata in "" "-gnata"; do
        out=$work/acn054${mode}ada$gnata
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler -Ada -ACN $flag -equal -o "$out" "$root/test-cases/acn-wire/054.asn1" "$root/test-cases/acn-wire/054.acn" 2>"$out/stderr.txt" \
            || { cat "$out/stderr.txt"; exit 1; }
        cp "$root/test-cases/acn-wire/054_wire_test.adb" "$out/wire_test.adb"
        cp "$root/test-cases/acn-wire/054.helpers/test_mappers.ads" "$out/"
        # shellcheck disable=SC2086
        (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
    done
    echo "acn-wire 054 $mode OK"
done

# One mapping-function for a signed and an unsigned encoding: an error for C (00-ExpectToFail/060), right in Ada (overloading).
out=$work/acn054sign
mkdir "$out"
cat >"$out/sign.asn1" <<'EOF'
SIGN-TEST DEFINITIONS AUTOMATIC TAGS ::= BEGIN
    S ::= SEQUENCE { a INTEGER (0..10), b INTEGER (-5..10) }
END
EOF
cat >"$out/sign.acn" <<'EOF'
SIGN-TEST DEFINITIONS ::= BEGIN
    S [] { a [encoding pos-int, size 8, mapping-function sign-maps.f], b [encoding twos-complement, size 8, mapping-function sign-maps.f] }
END
EOF
cat >"$out/sign_maps.ads" <<'EOF'
with adaasn1rtl;
package Sign_Maps is
   function f_encode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (V);
   function f_decode (V : adaasn1rtl.Asn1UInt) return adaasn1rtl.Asn1UInt is (V);
   function f_encode (V : adaasn1rtl.Asn1Int) return adaasn1rtl.Asn1Int is (V);
   function f_decode (V : adaasn1rtl.Asn1Int) return adaasn1rtl.Asn1Int is (V);
end Sign_Maps;
EOF
run_compiler -Ada -ACN -o "$out" "$out/sign.asn1" "$out/sign.acn"
(cd "$out" && gnatmake -q -c -gnat2012 -gnatwa -gnatwe sign_test.adb)
echo "acn-wire 054 (Ada, one function for both signs) OK"

# Cycle fe1 (055.asn1; q/issues.md Issue 481): ENUMERATED with encode-values, no encoding and a negative number (the C did not
# compile without -Wno-pointer-sign, the Ada not at all). Bits by hand, codes without an item rejected; C (ASan / UBSan)
# and Ada (with and without -gnata), legacy and --acn-v2, plain and -slim.
for mode in "" --acn-v2; do
    for slim in "" -slim; do
        out=$work/acn055$mode$slim
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler -c -ACN $mode $slim -equal -o "$out" "$root/test-cases/acn-wire/055.asn1" "$root/test-cases/acn-wire/055.acn"
        cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
            -I "$out" "$out"/*.c "$root/test-cases/acn-wire/055_wire_test.c" -o "$out/wire_test"
        "$out/wire_test"
        for gnata in "" "-gnata"; do
            out=$work/acn055ada$mode$slim$gnata
            mkdir "$out"
            # shellcheck disable=SC2086
            run_compiler -Ada -ACN $mode $slim -equal -o "$out" "$root/test-cases/acn-wire/055.asn1" "$root/test-cases/acn-wire/055.acn"
            cp "$root/test-cases/acn-wire/055_wire_test.adb" "$out/wire_test.adb"
            # shellcheck disable=SC2086
            (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test)
        done
        echo "acn-wire 055 $mode $slim OK"
    done
done

# Cycle fe1 (056.asn1; q/issues.md Issue 473): present-when expressions that compare an INTEGER with a REAL. 056_model.py prints
# the rows (values and the presence the encoder must accept; every single flip rejected), also INTEGERs beyond the 24
# bits of a 32-bit REAL field: the same presence in C (ASan / UBSan) and Ada (with and without -gnata), plain and -slim,
# legacy and --acn-v2.
python3 "$root/test-cases/acn-wire/056_model.py" >"$work/056.rows"
for mode in "" --acn-v2; do
    for slim in "" -slim; do
        out=$work/acn056$mode$slim
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler -c -ACN $mode $slim -equal -o "$out" "$root/test-cases/acn-wire/056.asn1" "$root/test-cases/acn-wire/056.acn"
        cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
            -I "$out" "$out"/*.c "$root/test-cases/acn-wire/056_wire_test.c" -lm -o "$out/wire_test"
        "$out/wire_test" <"$work/056.rows"
        for gnata in "" "-gnata"; do
            out=$work/acn056ada$mode$slim$gnata
            mkdir "$out"
            # shellcheck disable=SC2086
            run_compiler -Ada -ACN $mode $slim -equal -o "$out" "$root/test-cases/acn-wire/056.asn1" "$root/test-cases/acn-wire/056.acn"
            cp "$root/test-cases/acn-wire/056_wire_test.adb" "$out/wire_test.adb"
            # shellcheck disable=SC2086
            (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test <"$work/056.rows")
        done
        echo "acn-wire 056 $mode $slim OK"
    done
done
}

part_acn_057() {
# Cycle cv1 (057.asn1, 057s.asn1; Issue 497): the predefined mapping function milbus (32 <-> 0) on an unsigned field (C did not
# compile), on a signed one (057s) and on fields passed as arguments; Ada compiled none of them. Bits by hand, decoded
# back. C (ASan / UBSan) at word size 8 and 4, Ada x86 (-gnata) and msp430; legacy and --acn-v2, plain
# and -slim. No declaration of the function in the generated C: the runtime header has it, also when the ACN names a module.
for g in 057 057s; do
    for mode in "" --acn-v2; do
        for slim in "" -slim; do
            for ws in 8 4; do
                out=$work/acn$g$mode$slim$ws
                mkdir "$out"
                # shellcheck disable=SC2086
                run_compiler -c -ACN $mode $slim -wordSize $ws -fpWordSize $ws -equal -o "$out" \
                    "$root/test-cases/acn-wire/$g.asn1" "$root/test-cases/acn-wire/$g.acn"
                if grep -n "extern.*milbus" "$out"/*.c; then
                    echo "acn-wire $g: the generated C declares milbus"; exit 1
                fi
                cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined -I "$out" \
                    -I "$root/test-cases/acn-wire/057.helpers" "$out"/*.c "$root/test-cases/acn-wire/${g}_wire_test.c" -o "$out/wire_test"
                "$out/wire_test"
            done
            for leg in x86 msp430; do
                sflags=
                gflags=
                case $leg in
                    x86) gflags=-gnata ;;
                    msp430) sflags="-t msp430 -wordSize 4 -fpWordSize 4"; gflags="-Isrc -Iasn1rtl -Iboards/msp430" ;;
                esac
                out=$work/acn${g}ada$mode$slim$leg
                mkdir "$out"
                # shellcheck disable=SC2086
                run_compiler -Ada -ACN $mode $slim $sflags -equal -o "$out" "$root/test-cases/acn-wire/$g.asn1" \
                    "$root/test-cases/acn-wire/$g.acn"
                cp "$root/test-cases/acn-wire/${g}_wire_test.adb" "$out/wire_test.adb"
                cp "$root/test-cases/acn-wire/057.helpers/milbus_maps.ads" "$out/"
                # shellcheck disable=SC2086
                (cd "$out" && gnatmake -q -gnat2012 -gnatwae $gflags wire_test.adb && ./wire_test)
            done
            echo "acn-wire $g $mode $slim OK"
        done
    done
done
}

part_acn_058_059() {
# Cycle cv1 (058.asn1; Issue 482): the value 0 of a null-terminated BCD INTEGER / ENUMERATED / size field is written as the digit 0
# and the terminator (the C runtime wrote the terminator alone; Ada and Python the digit); both forms are read. Exact
# bits, also of the ASCII 0. C (ASan / UBSan) at word size 8 and 4, Ada x86 (-gnata) and msp430, legacy and --acn-v2;
# Python. The Rust runtime has its rows in asn1rust/src/acn_tests.rs.
for mode in "" --acn-v2; do
    for ws in 8 4; do
        out=$work/acn058$mode$ws
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler -c -ACN $mode -wordSize $ws -fpWordSize $ws -equal -o "$out" "$root/test-cases/acn-wire/058.asn1" \
            "$root/test-cases/acn-wire/058.acn"
        cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
            -I "$out" "$out"/*.c "$root/test-cases/acn-wire/058_wire_test.c" -o "$out/wire_test"
        "$out/wire_test"
    done
    for leg in x86 msp430; do
        sflags=
        case $leg in
            x86) gflags=-gnata ;;
            msp430) sflags="-t msp430 -wordSize 4 -fpWordSize 4"; gflags="-Isrc -Iasn1rtl -Iboards/msp430" ;;
        esac
        out=$work/acn058ada$mode$leg
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler -Ada -ACN $mode $sflags -equal -o "$out" "$root/test-cases/acn-wire/058.asn1" "$root/test-cases/acn-wire/058.acn"
        cp "$root/test-cases/acn-wire/058_wire_test.adb" "$out/wire_test.adb"
        # shellcheck disable=SC2086
        (cd "$out" && gnatmake -q -gnat2012 -gnatwae $gflags wire_test.adb && ./wire_test)
    done
    echo "acn-wire 058 $mode OK"
done
out=$work/acn058python
mkdir "$out"
run_compiler -python -ACN -typePrefix ASN1SCC_ -renamePolicy 3 -fp AUTO -equal -o "$out" \
    "$root/test-cases/acn-wire/058.asn1" "$root/test-cases/acn-wire/058.acn"
python3 -I "$root/test-cases/acn-wire/058_wire_test.py" "$out"

# Cycle ta1 (059.asn1 with 059b, 059c, 059_types, 059_enums; Issue 506): the ACN specification of a parameterised type applies to its
# instances inside other types (component, element, alternative, argument, body of another one), and the sizes of a type that contains
# `Top ::= P{7}` count it. Hand-written bits, largest sizes and exactly these warnings: a type assignment that is an instance
# (Top) and a reference that calls its functions (A1, F5) give none. C (ASan / UBSan) and Ada (with and without -gnata) in buffers of
# the generated size, legacy and --acn-v2, plain and -slim; Python legacy.
in059=
for f in 059 059b 059c 059_types 059_enums; do in059="$in059 $root/test-cases/acn-wire/$f.asn1 $root/test-cases/acn-wire/$f.acn"; done
LC_ALL=C sort >"$work/059.expected" <<'EOF'
059.asn1:8:22 P
059.asn1:9:23 P
059.asn1:10:40 P
059.asn1:11:38 P
059.asn1:12:44 P
059.asn1:19:22 Pp
059.asn1:21:39 Pp
059.asn1:40:24 P
059.asn1:41:33 P
059.asn1:42:22 P
059.asn1:42:30 P
059.asn1:43:24 Rec
059.asn1:46:15 P
059.asn1:47:24 Boxed
059.asn1:49:24 P
059.asn1:51:24 E
059.asn1:52:24 G
059.asn1:72:24 Al2
059.asn1:75:24 P
059.asn1:77:33 P
059.asn1:78:22 P
059.asn1:78:30 P
059.asn1:90:34 Rl
059.asn1:97:24 Sel
059b.asn1:5:25 Sel
059b.asn1:6:36 SelQ
059b.asn1:7:25 Cl
059b.asn1:15:23 SelS
059_types.asn1:12:27 Inner
059.acn:22:14 through Top
059.acn:24:14 through Link
059.acn:25:14 through LTop
059.asn1:37:14 through TopB
059.asn1:54:24 through Top
059.asn1:58:24 through Top
059.asn1:59:11 through Top
059.asn1:60:24 through C2
059.asn1:61:24 through Link
059.asn1:62:24 through LTop
059.asn1:67:24 through TopB
059.asn1:68:24 through LinkB
059.asn1:84:49 through Top
059.asn1:85:49 through A1
059.asn1:87:49 through F3
059.asn1:91:35 through TopPq
EOF
earlier="(asn1scc up to 4.9.252.0 ignored it): the encoding can differ from messages of earlier versions"
for mode in "" --acn-v2; do
    for slim in "" -slim; do
        out=$work/acn059$mode$slim
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler_60s -c -ACN $mode $slim -equal -o "$out" $in059 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
        # the lines as <place> <type>; a line with another text stays as it is and differs
        sed -e "s#^[^:]*/##" \
            -e "s#: warning: The ACN specification of the parameterised type '\([A-Za-z0-9]*\)' applies here $earlier\. A type assignment \`X ::= \1{\.\.\.}\` used here avoids this warning\$# \1#" \
            -e "s#: warning: The ACN specification of a parameterised type applies here through '\([A-Za-z0-9]*\)' $earlier\$# through \1#" \
            "$out/stderr.txt" | LC_ALL=C sort >"$out/warnings.txt"
        diff "$work/059.expected" "$out/warnings.txt" || { echo "acn-wire 059 $mode $slim FAILED: warnings"; exit 1; }
        cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
            -I "$out" "$out"/*.c "$root/test-cases/acn-wire/059_wire_test.c" -lm -o "$out/wire_test"
        "$out/wire_test"
        for gnata in "" "-gnata"; do
            out=$work/acn059ada$mode$slim$gnata
            mkdir "$out"
            # shellcheck disable=SC2086
            run_compiler_60s -Ada -ACN $mode $slim -equal -o "$out" $in059 2>"$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
            cp "$root/test-cases/acn-wire/059_wire_test.adb" "$out/wire_test.adb"
            # shellcheck disable=SC2086
            (cd "$out" && gnatmake -q -gnat2012 $gnata wire_test.adb && ./wire_test \
                && gnatmake -q -c -gnat2012 $gnata acn_wire_params_b*.adb)
            if grep -n "with ACN_WIRE_PARAMS_E" "$out/acn_wire_params_b6.ads"; then
                echo "acn-wire 059 $mode $slim FAILED: a unit that is not needed"; exit 1
            fi
        done
        echo "acn-wire 059 $mode $slim OK"
    done
done
out=$work/acn059python
mkdir "$out"
# shellcheck disable=SC2086
run_compiler_60s -python -ACN -typePrefix ASN1SCC_ -renamePolicy 3 -fp AUTO -equal -o "$out" $in059 2>/dev/null
python3 -I "$root/test-cases/acn-wire/059_wire_test.py" "$out"
}

part_acn_060_061() {
# Issue 510 (060.asn1 with 060_lib, 060_mid): an ACN-inserted field, or the contents of a CONTAINING, whose type has a namesake in
# another module (Ada also: a type named like a reserved word). Both orders of the modules on the command line, which decide the
# generated names in C; with and without -typePrefix; legacy and --acn-v2; hand-written messages.
wire060=$root/test-cases/acn-wire/060
app060="$wire060.asn1 $wire060.acn"
mid060="${wire060}_mid.asn1 ${wire060}_mid.acn"
lib060="${wire060}_lib.asn1 ${wire060}_lib.acn"
for mode in "" --acn-v2; do
    for prefix in "" T_; do
        opts=
        [ -n "$prefix" ] && opts="-typePrefix $prefix -renamePolicy 3"
        for order in lib-first app-first; do
            in060="$lib060 $mid060 $app060"
            [ "$order" = app-first ] && in060="$app060 $mid060 $lib060"
            out=$work/acn060$mode$prefix$order
            mkdir "$out" "$out/ada"
            # shellcheck disable=SC2086
            run_compiler_60s -c -ACN $mode $opts -equal -o "$out" $in060
            cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
                -DPREFIX=$prefix -I "$out" "$out"/*.c "${wire060}_wire_test.c" -lm -o "$out/wire_test"
            "$out/wire_test"
            # shellcheck disable=SC2086
            run_compiler_60s -Ada -ACN $mode $opts -equal -o "$out/ada" $in060
            sed "s/\bT_/$prefix/g" "${wire060}_wire_test.adb" >"$out/ada/wire_test.adb"
            (cd "$out/ada" && gnatmake -q -c -gnat2012 -gnatwae acn_wire_names*.adb && gnatmake -q -gnat2012 wire_test.adb && ./wire_test)
        done
        echo "acn-wire 060 $mode $prefix OK"
    done
done

# Cycle py1 (061.asn1 with 061_types, 061_values): components whose encoding is the one of the site, not the one of their type's class
# (Python; q/issues.md Issues 429, 453, 455, 463, 488 - 490, 493, 494, 503, 512). C (ASan / UBSan), Ada and Python, uPER and legacy
# ACN: the same table.
in061=
for f in 061.asn1 061_types.asn1 061_values.asn1 061.acn 061_types.acn; do in061="$in061 $root/test-cases/acn-wire/$f"; done
out=$work/acn061
mkdir "$out" "$out/c" "$out/ada" "$out/python"
for lang in c Ada python; do
    dir=$out/$(echo $lang | tr A a)
    # shellcheck disable=SC2086
    run_compiler_60s -$lang -uPER -ACN -typePrefix ASN1SCC_ -renamePolicy 3 -fp AUTO -equal -o "$dir" $in061 \
        2>"$dir/stderr.txt" || { cat "$dir/stderr.txt"; exit 1; }
done
cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
    -I "$out/c" "$out/c"/*.c "$root/test-cases/acn-wire/061_wire_test.c" -lm -o "$out/c/wire_test"
"$out/c/wire_test" >"$out/c/wire.out" || { grep FAILED "$out/c/wire.out"; exit 1; }
diff "$root/test-cases/acn-wire/061_expected.txt" "$out/c/wire.out"
cp "$root/test-cases/acn-wire/061_wire_test.adb" "$out/ada/wire_test.adb"
(cd "$out/ada" && gnatmake -q -gnat2012 wire_test.adb && ./wire_test >wire.out) || { grep FAILED "$out/ada/wire.out"; exit 1; }
diff "$root/test-cases/acn-wire/061_expected.txt" "$out/ada/wire.out"
python3 -I "$root/test-cases/acn-wire/061_wire_test.py" "$out/python" "$root/test-cases/acn-wire/061_expected.txt"
python3 -I "$root/scripts/pyNameClosure.py" "$out/python"
}

part_acn_065() {
# Cycle py2 (065.asn1 with 065_lib, 065_values; q/issues.md Issues 418, 421, 426, 525, 527, 531, 533): ACN fields whose readers are absent,
# in an alternative, behind an argument or more than one, fields of an absent component, termination patterns. C (ASan / UBSan) and
# Python, uPER and legacy ACN: the same table, the same refused values and messages.
w=$root/test-cases/acn-wire
in065=
for f in 065.asn1 065_lib.asn1 065_values.asn1 065.acn 065_lib.acn; do in065="$in065 $w/$f"; done
# is_constraint_valid (065_valid.asn1; Issues 527, 541): the answers of C
valid065="$w/065_valid.asn1 $w/065_valid_lib.asn1"
out=$work/acn065
mkdir "$out" "$out/c" "$out/python" "$out/valid_c" "$out/valid_python" "$out/post"
opts="-uPER -ACN -typePrefix ASN1SCC_ -renamePolicy 3 -fp AUTO -equal"
for lang in c python; do
    # shellcheck disable=SC2086
    run_compiler_60s -$lang $opts -o "$out/$lang" $in065
    # shellcheck disable=SC2086
    run_compiler_60s -$lang $opts -o "$out/valid_$lang" $valid065
done
cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
    -I "$out/c" "$out/c"/*.c "$w/065_wire_test.c" -lm -o "$out/c/wire_test"
"$out/c/wire_test" >"$out/c/wire.out" || { grep FAILED "$out/c/wire.out"; exit 1; }
diff "$w/065_expected.txt" "$out/c/wire.out"
cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
    -I "$out/valid_c" "$out/valid_c"/*.c "$w/065_valid_test.c" -lm -o "$out/valid_c/valid_test"
"$out/valid_c/valid_test" >"$out/valid_c/valid.out" || { grep FAILED "$out/valid_c/valid.out"; exit 1; }
diff "$w/065_valid_expected.txt" "$out/valid_c/valid.out"
python3 -I "$w/065_wire_test.py" "$out/python" "$w/065_expected.txt" "$w/065_values.asn1"
python3 -I "$w/065_valid_test.py" "$out/valid_python" "$w/065_valid_expected.txt"
python3 -I "$root/scripts/pyNameClosure.py" "$out/valid_python"

# post-encoding-function / post-decoding-validator (Issue 532): a located error for Python
for acn in 065_post 065_post_dec; do
    # shellcheck disable=SC2086
    run_compiler_60s -python $opts -o "$out/post" "$w/065_post.asn1" "$w/$acn.acn" >"$out/post/log" 2>&1 && rc=0 || rc=$?
    if [ $rc != 3 ] || ! grep -q "$acn.acn:2:.*error: Acn properties 'post-encoding-function' and 'post-decoding-validator' are not supported for Python" "$out/post/log"; then
        echo "acn-wire $acn (Python) FAILED: rc $rc"; head -5 "$out/post/log"; exit 1
    fi
done
echo "acn-wire 065 OK"
}

part_acn_063() {
# Cycle dp1 (063.asn1, 063w.asn1; q/issues.md Issue 470): determinants encoded with BCD, ASCII or two's complement
# little-endian, of every width, that --acn-v2 patches with the field's own encoder (an INTEGER one was an error before).
# 063_model.py prints the rows and checks the bytes of every value (from bits 0 and 3; sizes up to what the encoding holds,
# negative present-when values, fallbacks of ranges without 0, a field shared by two references that disagree, absent
# holders, SEQUENCE OF elements, mapped values that do not fit, ENUMERATEDs of one negative item) and that hostile sizes
# (a negative number) are refused. The bytes and their decodes, also of about 500 corrupted streams per value, are the same as
# legacy per word size (C) and board (Ada: a value outside the field's type under an absent consumer is refused there and
# not in C, Issue 484). C also: short buffers, streaming (063_wire_test.c). C 5 legs (ASan / UBSan), Ada 8 legs (-gnatp =
# no checks, -gnata = the RTL contracts).
t=$root/test-cases/acn-wire
wide="$t/063w.asn1 $t/063w.acn"
for leg in legacy:8 v2:8 v2:8:-slim legacy:4 v2:4; do
    mode=${leg%%:*}
    ws=${leg#*:}
    slim=
    case $ws in *:*) slim=${ws#*:}; ws=${ws%%:*} ;; esac
    flag=
    [ "$mode" = v2 ] && flag=--acn-v2
    files=$wide
    wsFlags=
    def=
    [ "$ws" = 4 ] && { files=; wsFlags="-wordSize 4 -fpWordSize 4"; def=-DNO_W; }
    out=$work/acn063$mode$ws$slim
    mkdir "$out"
    # shellcheck disable=SC2086
    run_compiler -c -ACN $flag $wsFlags $slim -equal -o "$out" "$t/063.asn1" "$t/063.acn" $files \
        >"$out/stderr.txt" 2>&1 || { cat "$out/stderr.txt"; exit 1; }
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        $def -I "$out" -I "$t/063.helpers" "$out"/*.c "$t/063.helpers/mappers.c" "$t/063_wire_test.c" -o "$out/wire_test"
    python3 -I "$t/063_model.py" input "ws$ws" >"$out/input.txt"
    "$out/wire_test" <"$out/input.txt" >"$out/wire.out" 2>&1 \
        || { grep -E 'octets|chunks|no type|runtime error|ERROR' "$out/wire.out" | head -20; echo "063 C $leg FAILED"; exit 1; }
    python3 -I "$t/063_model.py" check "ws$ws" <"$out/wire.out" || { echo "063 C $leg: rows differ"; exit 1; }
    cmp "$work/acn063legacy$ws/wire.out" "$out/wire.out" || { echo "063 C $leg: not as legacy"; exit 1; }
    echo "acn-wire 063 C $leg OK"
done
for leg in legacy:x86:-gnatp v2:x86:-gnatp legacy:x86:-gnata v2:x86:-gnata v2:x86:-gnata:-slim legacy:msp430:-gnatp \
    v2:msp430:-gnatp v2:msp430:-gnata; do
    mode=${leg%%:*}
    rest=${leg#*:}
    board=${rest%%:*}
    rest=${rest#*:}
    gflag=${rest%%:*}
    slim=
    case $rest in *:*) slim=${rest#*:} ;; esac
    flag=
    [ "$mode" = v2 ] && flag=--acn-v2
    ws=8
    files=$wide
    wsFlags=
    incs=
    drop='s/^//'
    if [ "$board" = msp430 ]; then
        ws=4; files=; wsFlags="-t msp430 -wordSize 4 -fpWordSize 4"; incs="-Isrc -Iasn1rtl -Iboards/msp430"; drop='/--  W$/d'
    fi
    out=$work/acn063ada$mode$board$gflag$slim
    mkdir "$out"
    # shellcheck disable=SC2086
    run_compiler -Ada -ACN $flag $wsFlags $slim -equal -o "$out" "$t/063.asn1" "$t/063.acn" $files \
        >"$out/stderr.txt" 2>&1 || { cat "$out/stderr.txt"; exit 1; }
    sed "$drop" "$t/063_wire_test.adb" >"$out/wire_test.adb"
    cp "$t/063.helpers/dp1_mappers.ads" "$out/"
    python3 -I "$t/063_model.py" input "ws$ws" >"$out/input.txt"
    # shellcheck disable=SC2086
    (cd "$out" && gnatmake -q -gnat2012 -gnatwae "$gflag" $incs wire_test.adb && ./wire_test <input.txt >wire.out 2>&1) \
        || { tail -3 "$out/wire.out"; echo "063 Ada $leg FAILED"; exit 1; }
    python3 -I "$t/063_model.py" check "ws$ws" <"$out/wire.out" || { echo "063 Ada $leg: rows differ"; exit 1; }
    ref=$work/acn063adalegacy$board-gnatp/wire.out
    cmp "$ref" "$out/wire.out" || { echo "063 Ada $leg: not as legacy"; exit 1; }
    echo "acn-wire 063 Ada $leg OK"
done
# The contract of the specialised encoder of a one-item ENUMERATED field with a negative number states its value, so that
# the proof has it and the patch is an assertion (Issue 460; lost while the value was the number itself).
for lit in "(not NL16_p_k.Is_Set or else NL16_p_k.Value = adaasn1rtl.Asn1UInt'Last - 4)" \
    "(not NS3_p_k.Is_Set or else NS3_p_k.Value = adaasn1rtl.Asn1UInt'Last - 36)"; do
    grep -qF "$lit" "$work/acn063adav2x86-gnatp/acn_wire_063.adb" \
        || { echo "063 Ada --acn-v2: text not found: $lit"; exit 1; }
done
}

part_acn_066() {
# The ACN `size` of an OCTET / BIT STRING (CONTAINING X) belongs to that OCTET / BIT STRING and not to X; the other properties and the child specifications
# there are those of X (066.asn1; q/issues.md Issues 209, 264, 136, 320, 438, 513, 137). Every value byte for byte, the forms that the error of
# 00-ExpectToFail/100 advises, and messages whose region is longer or shorter than its contents. One warning for each site whose encoding
# changed after 4.9.264.0, none for the others.
acn=$root/test-cases/acn-wire/066.acn
for mode in "" --acn-v2; do
    for prefix in "" T_; do
        out=$work/066$mode$prefix
        run_066_driver "$out" 066 ACN_WIRE_066 "$mode" "$prefix" "$root/test-cases/acn-wire/066.asn1" "$acn"
        sites=$(sed -n 's/.*066.acn:\([0-9]*\):[0-9]*: warning: .n. is the number of .* elements of .*/\1p/p' "$out/stderr.txt" | sed -n -f - "$acn" | awk '{ printf "%s ", $1 }')
        if [ "$sites" != "LstOct LstMin LstBit LstAlias LstVar LstPar StrBit StrUper StrNull Lst7 LstAlign " ] \
            || [ "$(grep -c 'is the number of .* elements of' "$out/stderr.txt")" != 11 ]; then
            echo "acn-wire 066 $mode $prefix FAILED: warnings at $sites"; exit 1
        fi
    done
done
}

part_acn_067() {
# INTEGER fields in BCD / ASCII with as many digits as the largest integer of the runtime, or more (067.asn1, GitHub
# #444): a received number above it is refused (Ada fixed size: it was reduced modulo 2^64 / 2^32), every number of the
# type is written and read (Ada null-terminated BCD: the last digit was missing), -gnata within the contracts of the
# runtime. 067_model.py prints the rows and the expected output. C (ASan / UBSan) and Ada (plain, -gnata, -gnatp; x86 and
# msp430), legacy and --acn-v2; the decoders get streams exactly as long as the type needs.
t=$root/test-cases/acn-wire
for mode in "" --acn-v2; do
    for ws in 8 4; do
        acn=$t/067.acn
        cflags=
        aflags=
        incs=
        if [ "$ws" = 4 ]; then
            acn=$t/067w4.acn
            cflags="-wordSize 4 -fpWordSize 4"
            aflags="$cflags -t msp430"
            incs="-Isrc -Iasn1rtl -Iboards/msp430"
        fi
        out=$work/acn067$mode$ws
        mkdir "$out"
        python3 -I "$t/067_model.py" input "ws$ws" >"$out/input.txt"
        python3 -I "$t/067_model.py" expect "ws$ws" >"$out/model.txt"
        # shellcheck disable=SC2086
        run_compiler -c -ACN $mode $cflags -o "$out" "$t/067.asn1" "$acn" >"$out/stderr.txt" 2>&1 \
            || { cat "$out/stderr.txt"; exit 1; }
        cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
            -I "$out" "$out"/*.c "$t/067_wire_test.c" -o "$out/wire_test"
        "$out/wire_test" <"$out/input.txt" >"$out/wire.out"
        cmp "$out/model.txt" "$out/wire.out" || { diff "$out/model.txt" "$out/wire.out" | head -20; exit 1; }
        for gflag in "" -gnata -gnatp; do
            outa=$work/acn067ada$mode$ws$gflag
            mkdir "$outa"
            # shellcheck disable=SC2086
            run_compiler -Ada -ACN $mode $aflags -o "$outa" "$t/067.asn1" "$acn" >"$outa/stderr.txt" 2>&1 \
                || { cat "$outa/stderr.txt"; exit 1; }
            cp "$t/067_wire_test.adb" "$outa/wire_test.adb"
            # shellcheck disable=SC2086
            (cd "$outa" && gnatmake -q -gnat2012 -gnatwae $gflag $incs wire_test.adb && ./wire_test) \
                <"$out/input.txt" >"$outa/wire.out"
            cmp "$out/model.txt" "$outa/wire.out" || { diff "$out/model.txt" "$outa/wire.out" | head -20; exit 1; }
        done
        echo "acn-wire 067 $mode word size $ws (C, Ada) OK"
    done
done
}

part_uper_022() {
# Issues 169, 515, 516, 523, 300 (022.asn1 with 022b.asn1): a permitted alphabet at every place where a string type is used, every
# character of every place; types of the same name in two modules, called like component paths, or that differ in case only. Both
# orders of the modules, with and without -typePrefix, legacy and --acn-v2; uPER bytes.
wire022=$root/test-cases/uper-wire/022
for mode in "" --acn-v2; do
    for prefix in "" T_; do
        opts=
        [ -n "$prefix" ] && opts="-typePrefix $prefix -renamePolicy 3"
        for order in own-first lib-first; do
            in022="$wire022.asn1 ${wire022}b.asn1"
            names="-DOWN= -DLIB=UPER_WIRE_FROM_LIB_"
            [ "$order" = lib-first ] && in022="${wire022}b.asn1 $wire022.asn1" && names="-DOWN=UPER_WIRE_FROM_ -DLIB="
            out=$work/uper022$mode$prefix$order
            mkdir "$out" "$out/ada"
            # shellcheck disable=SC2086
            run_compiler_60s -c -uPER -ACN $mode $opts -equal -o "$out" $in022
            # shellcheck disable=SC2086
            cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
                -DPREFIX=$prefix $names -I "$out" "$out"/*.c "${wire022}_wire_test.c" -lm -o "$out/wire_test"
            "$out/wire_test"
            # shellcheck disable=SC2086
            run_compiler_60s -Ada -uPER -ACN $mode $opts -equal -o "$out/ada" $in022
            sed "s/\bT_/$prefix/g" "${wire022}_wire_test.adb" >"$out/ada/wire_test.adb"
            (cd "$out/ada" && gnatmake -q -c -gnat2012 -gnatwae uper_wire_from*.adb && gnatmake -q -gnat2012 wire_test.adb && ./wire_test)
        done
        echo "uper-wire 022 $mode $prefix OK"
    done
done
}

part_uper_022_values() {
# Issues 524, 528 (022_values.asn1): constants whose type narrows the SIZE of its base type. C also without warnings: there a constant
# with the wrong layout is a wrong value.
out=$work/uper022v
mkdir "$out" "$out/ada"
run_compiler_60s -c -uPER -equal -o "$out" "$root/test-cases/uper-wire/022_values.asn1"
for flags in "-std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined" -w; do
    # shellcheck disable=SC2086
    cc $flags -I "$out" "$out"/*.c "$root/test-cases/uper-wire/022_values_test.c" -o "$out/values_test"
    "$out/values_test"
done
run_compiler_60s -Ada -uPER -equal -o "$out/ada" "$root/test-cases/uper-wire/022_values.asn1"
cp "$root/test-cases/uper-wire/022_values_test.adb" "$out/ada/wire_test.adb"
(cd "$out/ada" && gnatmake -q -c -gnat2012 -gnatwae uper_wire_values.adb && gnatmake -q -gnat2012 -gnata wire_test.adb && ./wire_test)
echo "uper-wire 022_values OK"
}

part_uper_023() {
# Issues 539, 540 (023.asn1): hstrings with an odd number of digits, a CHOICE in an alternative of the same name with the default
# -renamePolicy. Policy 2 cannot name the three levels: a located error (before, the compiler did not terminate).
out=$work/uper023
mkdir "$out" "$out/ada" "$out/p2"
run_compiler_60s -c -uPER -equal -o "$out" "$root/test-cases/uper-wire/023.asn1"
cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
    -I "$out" "$out"/*.c "$root/test-cases/uper-wire/023_wire_test.c" -lm -o "$out/wire_test"
"$out/wire_test"
run_compiler_60s -Ada -uPER -equal -o "$out/ada" "$root/test-cases/uper-wire/023.asn1"
cp "$root/test-cases/uper-wire/023_wire_test.adb" "$out/ada/wire_test.adb"
(cd "$out/ada" && gnatmake -q -c -gnat2012 -gnatwae uper_wire_hstring.adb && gnatmake -q -gnat2012 -gnata wire_test.adb && ./wire_test)
if run_compiler_60s -c -uPER -renamePolicy 2 -o "$out/p2" "$root/test-cases/uper-wire/023.asn1" 2>"$out/p2.err"; then
    echo "uper-wire 023 FAILED: -renamePolicy 2 accepted"; exit 1
fi
grep -q "is not unique and -renamePolicy 2 cannot change it" "$out/p2.err"
echo "uper-wire 023 OK"
}

part_uper_024() {
# Issue 544 (024.asn1 + 024b.asn1): the name of a named number of an imported INTEGER type is the number, not the value of that name
# of the using module; a warning where the two differ.
out=$work/uper024
mkdir "$out" "$out/ada"
run_compiler_60s -c -uPER -equal -o "$out" "$root/test-cases/uper-wire/024.asn1" "$root/test-cases/uper-wire/024b.asn1" 2>"$out/stderr.txt" \
    || { echo "uper-wire 024 FAILED: compiler"; cat "$out/stderr.txt"; exit 1; }
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
    -I "$out" "$out"/*.c "$root/test-cases/uper-wire/024_wire_test.c" -o "$out/wire_test"
"$out/wire_test"
sed "s#^.*/##" "$out/stderr.txt" >"$out/warnings.txt"
while read -r name number version old module at; do
    echo "$at: warning: '$name' is the named number ($number) of the INTEGER type of module 'NUMS-B' here (X.680); asn1scc up to $version took the value '$name' ($old) of module '$module': the encoding can differ from messages of earlier versions"
done <<'EOF_024' | sort >"$out/expected.txt"
ten 10 4.9.261.0 7 NUMS-A 024.asn1:10:13
ten 10 4.9.261.0 7 NUMS-A 024.asn1:11:32
ten 10 4.9.261.0 7 NUMS-A 024.asn1:12:36
ten 10 4.9.261.0 7 NUMS-A 024.asn1:15:33
six 14 4.9.261.0 6 NUMS-A 024.asn1:16:32
ten 10 4.9.261.0 7 NUMS-A 024.asn1:19:33
ten 10 4.9.268.0 7 NUMS-A 024.asn1:23:17
ten 10 4.9.268.0 7 NUMS-A 024.asn1:24:17
six 14 4.9.268.0 6 NUMS-A 024.asn1:25:17
ten 10 4.9.268.0 7 NUMS-A 024.asn1:26:18
ten 10 4.9.268.0 7 NUMS-A 024.asn1:29:19
ten 10 4.9.268.0 7 NUMS-A 024.asn1:31:21
ten 10 4.9.268.0 7 NUMS-A 024.asn1:33:25
ten 10 4.9.268.0 7 NUMS-A 024.asn1:33:37
ten 10 4.9.268.0 7 NUMS-A 024.asn1:34:26
nn 13 4.9.261.0 12 NUMS-A 024.asn1:41:32
ten 10 4.9.261.0 7 NUMS-C 024b.asn1:32:31
EOF_024
sort "$out/warnings.txt" | diff "$out/expected.txt" - || { echo "uper-wire 024 FAILED: warnings"; exit 1; }
run_compiler_60s -Ada -uPER -equal -o "$out/ada" "$root/test-cases/uper-wire/024.asn1" "$root/test-cases/uper-wire/024b.asn1" 2>/dev/null
cp "$root/test-cases/uper-wire/024_wire_test.adb" "$out/ada/wire_test.adb"
(cd "$out/ada" && gnatmake -q -gnat2012 -gnata wire_test.adb && ./wire_test)
echo "uper-wire 024 OK"
}

part_uper_027() {
# Issue 556 (027.asn1 + 027b.asn1): a name in an argument of a parameterised type has the meaning of the type of the parameter, also when
# it is passed on: exact bytes, values of absent DEFAULT components, a warning at each name whose number changed. C and Ada.
out=$work/uper027
mkdir "$out" "$out/ada"
run_compiler_60s -c -uPER -equal -o "$out" "$root/test-cases/uper-wire/027.asn1" "$root/test-cases/uper-wire/027b.asn1" 2>"$out/stderr.txt" \
    || { echo "uper-wire 027 FAILED: compiler"; cat "$out/stderr.txt"; exit 1; }
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
    -I "$out" "$out"/*.c "$root/test-cases/uper-wire/027_wire_test.c" -o "$out/wire_test"
"$out/wire_test"
sed "s#^.*/##" "$out/stderr.txt" | sort -u >"$out/warnings.txt"
{
    while read -r at name number old module; do
        echo "027.asn1:$at: warning: '$name' is the named number ($number) of the INTEGER type of module 'VARG-B' here (X.680); asn1scc up to 4.9.268.0 took the value '$name' ($old) of module '$module': the encoding can differ from messages of earlier versions"
    done <<'EOF_027'
10:16 ten 10 7 VARG-A
11:16 ten 10 7 VARG-A
21:24 ten 10 7 VARG-A
23:16 six 6 3 VARG-B
EOF_027
    for at in 15:16 17:19 17:29 17:38; do
        echo "027.asn1:$at: warning: The names in this list are the named bits of the type of the parameter (X.683), the value is '00100000'B; asn1scc up to 4.9.268.0 took those of the type where the parameter is used, '01000000'B: the encoding can differ from messages of earlier versions"
    done
    echo "027b.asn1:28:50: warning: The constraint of this type uses the name 'lim' of the place where it is written (X.683), not the parameter 'lim' (line 28) that asn1scc up to 4.9.250.0 took: the encoding can differ from messages of earlier versions. Rename the parameter to avoid this warning"
} | sort | diff - "$out/warnings.txt" || { echo "uper-wire 027 FAILED: warnings"; exit 1; }
run_compiler_60s -Ada -uPER -equal -o "$out/ada" "$root/test-cases/uper-wire/027.asn1" "$root/test-cases/uper-wire/027b.asn1" 2>/dev/null
cp "$root/test-cases/uper-wire/027_wire_test.adb" "$out/ada/wire_test.adb"
(cd "$out/ada" && gnatmake -q -gnat2012 -gnata wire_test.adb && ./wire_test)
echo "uper-wire 027 OK"
}

part_acn_062() {
# Issues 514, 517, 519, 522 (062.asn1 with 062_lib; 062_spec.asn1): items that two ENUMERATED types of one name share, functions that ACN specialises per use in types that two modules define,
# ACN parameters whose type is defined in another module, a field called like the Ada name of a reserved word. Both orders of the
# modules on the command line, which decide the generated names in C; with and without -typePrefix; legacy and --acn-v2.
wire062=$root/test-cases/acn-wire/062
app062="$wire062.asn1 $wire062.acn"
lib062="${wire062}_lib.asn1 ${wire062}_lib.acn"
spec062="${wire062}_spec.asn1 ${wire062}_spec.acn"
for mode in "" --acn-v2; do
    for prefix in "" T_; do
        opts=
        [ -n "$prefix" ] && opts="-typePrefix $prefix -renamePolicy 3"
        for order in lib-first app-first; do
            in062="$lib062 $app062"
            names="-DOWN=ACN_WIRE_MODULES_ -DLIB="
            [ "$order" = app-first ] && in062="$app062 $lib062" && names="-DOWN= -DLIB=ACN_WIRE_MODULES_LIB_"
            out=$work/acn062$mode$prefix$order
            mkdir "$out" "$out/ada"
            # shellcheck disable=SC2086
            run_compiler_60s -c -ACN $mode $opts -equal -o "$out" $in062
            # shellcheck disable=SC2086
            cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
                -DPREFIX=$prefix $names -I "$out" "$out"/*.c "${wire062}_wire_test.c" -lm -o "$out/wire_test"
            "$out/wire_test"
            # shellcheck disable=SC2086
            run_compiler_60s -Ada -ACN $mode $opts -equal -o "$out/ada" $in062
            # shellcheck disable=SC2086
            run_compiler_60s -Ada -ACN $mode $opts -equal -o "$out/ada" $spec062
            sed -e "s/\bT_/$prefix/g" "${wire062}_wire_test.adb" >"$out/ada/wire_test.adb"
            (cd "$out/ada" && gnatmake -q -c -gnat2012 -gnatwae acn_wire_*.adb && gnatmake -q -gnat2012 wire_test.adb && ./wire_test)
        done
        out=$work/acn062spec$mode$prefix
        mkdir "$out"
        # shellcheck disable=SC2086
        run_compiler_60s -c -ACN $mode $opts -equal -o "$out" $spec062
        cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
            -DSPEC -DPREFIX=$prefix -I "$out" "$out"/*.c "${wire062}_wire_test.c" -lm -o "$out/wire_test"
        "$out/wire_test"
        echo "acn-wire 062 $mode $prefix OK"
    done
done
}

part_uper_028() {
# Issues 585, 588: a FROM with a union or a type; every character against the validator, sizes and bits.
out=$work/uper028
mkdir "$out"
run_compiler_60s -c -uPER -o "$out" "$root/test-cases/uper-wire/028.asn1"
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
    -I "$out" "$out"/*.c "$root/test-cases/uper-wire/028_wire_test.c" -lm -o "$out/wire_test"
"$out/wire_test"
}

part_uper_029() {
# Issues 602, 606: REAL near zero and near the largest number against fixed bytes, the forms of other encoders, streams that are refused.
# C (ASan / UBSan) with "word size, REAL size", Ada (-gnata) where REAL is Long_Float (x86) and Float (msp430, built natively).
t=$root/test-cases/uper-wire
for sizes in "8 8" "8 4" "4 4" "4 8"; do
    out=$work/uper029c${sizes% *}${sizes#* }
    mkdir "$out"
    run_compiler -c -uPER -equal -wordSize "${sizes% *}" -fpWordSize "${sizes#* }" -o "$out" "$t/029.asn1"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$t/029_wire_test.c" -lm -o "$out/wire_test"
    "$out/wire_test"
done
for board in x86 msp430; do
    out=$work/uper029$board
    mkdir "$out"
    if [ $board = x86 ]; then
        run_compiler -Ada -uPER -equal -o "$out" "$t/029.asn1"
        incs=
    else
        run_compiler -Ada -uPER -equal -t msp430 -wordSize 4 -fpWordSize 4 -o "$out" "$t/029.asn1"
        incs="-Isrc -Iasn1rtl -Iboards/msp430"
    fi
    cp "$t/029_wire_test.adb" "$out/wire_test.adb"
    # shellcheck disable=SC2086
    (cd "$out" && gnatmake -q -gnat2012 -gnata $incs wire_test.adb && ./wire_test)
done
# Issue 608: the sizes of C do not change those of the x86 board
out=$work/uper029x86w4
mkdir "$out"
run_compiler -Ada -uPER -equal -wordSize 4 -fpWordSize 4 -o "$out" "$t/029.asn1"
cp "$t/029_wire_test.adb" "$out/wire_test.adb"
for checks in "" -gnata -gnatp; do
    # shellcheck disable=SC2086
    (cd "$out" && gnatmake -q -f -gnat2012 $checks wire_test.adb && ./wire_test)
done
}

part_uper_030() {
# Issue 594: a value as a constraint does not limit the size in PER. C (ASan / UBSan) and Ada (-gnata, and -gnatp), legacy and --acn-v2; the messages:
# one warning at each value with another size than before, with the sizes of the values, also when another type inherits them.
t=$root/test-cases/uper-wire
for mode in "" --acn-v2; do
    out=$work/uper030c$mode
    mkdir "$out"
    # shellcheck disable=SC2086
    run_compiler -c -uPER -ACN -equal $mode -o "$out" "$t/030.asn1" "$t/030.acn" 2>"$out/stderr.txt"
    grep -c "030.asn1:.*: warning: In PER a value does not limit the size" "$out/stderr.txt" | grep -qx 10 || { cat "$out/stderr.txt"; exit 1; }
    for message in "5:16: .* add (SIZE (2))" "19:38: .* add (SIZE (2..3))"; do
        grep -q "030.asn1:$message\$" "$out/stderr.txt" || { cat "$out/stderr.txt"; exit 1; }
    done
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$t/030_wire_test.c" -lm -o "$out/wire_test"
    "$out/wire_test"
    out=$work/uper030ada$mode
    mkdir "$out"
    # shellcheck disable=SC2086
    run_compiler -Ada -uPER -ACN -equal $mode -o "$out" "$t/030.asn1" "$t/030.acn" 2>/dev/null
    cp "$t/030_wire_test.adb" "$out/wire_test.adb"
    for checks in -gnata -gnatp; do
        (cd "$out" && gnatmake -q -f -gnat2012 $checks wire_test.adb && ./wire_test)
    done
done
}

part_uper_025() {
# Subtypes of a signed INTEGER with a range a..MAX, a >= 0 (Issue 258): the bytes of the same types on an unsigned base (025b.asn1),
# decoded back, shorter streams refused; numbers above 2^63 - 1 refused. C (ASan / UBSan) and Ada (-gnata), uPER and ACN, both modes.
t=$root/test-cases/uper-wire
for mode in "" --acn-v2; do
    for g in 025 025b; do
        out=$work/uper$g$mode
        mkdir "$out" "$out/ada"
        def=
        [ $g = 025 ] && def=-DSIGNED_BASE
        # shellcheck disable=SC2086
        run_compiler -c -uPER -ACN $mode -equal -typePrefix T_ -o "$out" "$t/$g.asn1" "$t/$g.acn"
        cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined $def \
            -DHEADER="\"$g.h\"" -I "$out" "$out"/*.c "$t/025_wire_test.c" -o "$out/wire_test"
        "$out/wire_test" >"$out/c.txt" || { cat "$out/c.txt"; exit 1; }
        # shellcheck disable=SC2086
        run_compiler -Ada -uPER -ACN $mode -equal -typePrefix T_ -o "$out/ada" "$t/$g.asn1" "$t/$g.acn"
        if [ $g = 025 ]; then
            cp "$t/025_wire_test.adb" "$out/ada/wire_test.adb"
        else
            sed -e '/--  SIGNED$/d' -e 's/Asn1Int/Asn1UInt/g' -e 's/ALIAS/PLAIN/g' "$t/025_wire_test.adb" >"$out/ada/wire_test.adb"
        fi
        (cd "$out/ada" && gnatmake -q -gnat2012 -gnata wire_test.adb && ./wire_test) >"$out/ada.txt" || { cat "$out/ada.txt"; exit 1; }
        grep -v '^Rec' "$out/c.txt" | diff - "$out/ada.txt"
    done
    diff "$work/uper025b$mode/c.txt" "$work/uper025$mode/c.txt"
    echo "uper-wire 025 $mode (C, Ada): $(wc -l <"$work/uper025$mode/c.txt") rows OK"
done
}

part_c_standard() {
# GitHub issue 449: the constants of -ig (026.asn1, with their values) and empty values (corpus 06-OCTET-STRING/015) are standard C.
t=$root/test-cases
for ig in "" -ig; do
    out=$work/uper026$ig
    mkdir "$out" "$out/empty"
    def=
    [ -n "$ig" ] && def=-DIG
    # shellcheck disable=SC2086
    run_compiler -c $ig -uPER -ACN -equal -o "$out" "$t/uper-wire/026.asn1"
    cc -std=c11 -pedantic-errors $def -Wall -Wextra -Wshadow -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$t/uper-wire/026_init_test.c" -o "$out/init_test" -lm
    "$out/init_test"
    # shellcheck disable=SC2086
    run_compiler -c $ig -uPER -ACN -XER -equal -o "$out/empty" "$t/acn/06-OCTET-STRING/015.asn1"
    (cd "$out/empty" && cc -std=c11 -pedantic-errors -Wall -Wextra -Wshadow -Werror -c ./*.c)
    echo "constants and empty values $ig: standard C OK"
done

# GitHub issue 282: a C++ program can include the headers behind "using namespace std;" (std::byte of C++17)
out=$work/cpp
mkdir "$out"
run_compiler -c -uPER -ACN -XER --acn-v2 -atc -o "$out" "$t/acn-wire/073.asn1" "$t/acn-wire/073.acn"
cat >"$out/user.cpp" <<'EOF'
#include <cstddef>
#include <iostream>
using namespace std;
#include "073.h"
#include "asn1crt_encoding_acn.h"
#include "asn1crt_encoding_xer.h"
int main()
{
    ::byte buffer[All_Types_REQUIRED_BYTES_FOR_ENCODING];
    static All_Types in, out;
    BitStream s;
    int err;
    All_Types_Initialize(&in);
    BitStream_Init(&s, buffer, sizeof(buffer));
    if (!All_Types_Encode(&in, &s, &err, TRUE)) return 1;
    BitStream_AttachBuffer(&s, buffer, sizeof(buffer));
    return All_Types_Decode(&out, &s, &err) && All_Types_Equal(&in, &out) ? 0 : 1;
}
EOF
(cd "$out" && rm -f mainprogram.c && cc -std=c11 -c ./*.c)
for std in c++14 c++17 c++20; do
    g++ -std=$std -Wall -Wextra -Werror -I "$out" "$out/user.cpp" "$out"/*.o -o "$out/user" -lm
    "$out/user"
    echo "headers in a C++ program, $std OK"
done
g++ -std=c++17 -Wall -Wextra -Werror -DASN1SCC_STREAMING -fsyntax-only -I "$out" "$out/user.cpp"
}

part_c_no_real() {
# GitHub issue 447: -noReal, C code without REAL. The option only takes lines away, the code compiles, links without
# libm and passes its automatic tests; a grammar that needs REAL is rejected; without the option nothing is missing.
t=$root/test-cases/acn-wire
words='float|double|asn1Real[0-9]*|_float|_double|INFINITY|NAN|DBL_[A-Z_]*|(math|float)\.h|ASN1SCC_REAL_[A-Z]*|[0-9]+\.[0-9]+E[-+][0-9]+'
no_real_run() {
    out=$work/$1
    shift
    mkdir "$out" "$out/with" "$out/without"
    run_compiler -c "$@" -atc -o "$out/with" "$t/073.asn1" "$t/073.acn"
    run_compiler -c "$@" -atc -noReal -o "$out/without" "$t/073.asn1" "$t/073.acn"
    if grep -nwE "$words" "$out"/without/*.[ch]; then echo "-noReal $*: REAL is still there"; exit 1; fi
    if grep -l ASN1SCC_REAL "$out"/with/*; then echo "$*: a marker of the runtime is in the output"; exit 1; fi
    if diff -r "$out/with" "$out/without" | grep -E '^(>|Only)'; then echo "-noReal $*: not only lines taken away"; exit 1; fi
    if LC_ALL=C grep -n '[^ -~[:space:]]' "$out"/with/*.[ch]; then echo "$*: characters outside ASCII"; exit 1; fi
    # with -sm the application writes fetchData and pushData
    [ "$1" = -sm ] && printf '#include "asn1crt.h"\nvoid fetchData(BitStream* s, void* p) { (void)s; (void)p; }\nvoid pushData(BitStream* s, void* p) { (void)s; (void)p; }\n' >>"$out/without/mainprogram.c"
    (cd "$out/without" && make coverage >make.log 2>&1) || { tail -20 "$out/without/make.log"; echo "-noReal $*: tests FAILED"; exit 1; }
    echo "-noReal $* OK"
}
no_real_run legacy -uPER -ACN -XER &
p1=$!
no_real_run slim -slim -uPER -ACN --acn-v2 &
p2=$!
no_real_run ws4 -wordSize 4 -fpWordSize 4 -uPER -ACN -XER -ig &
p3=$!
no_real_run streaming -sm -uPER -ACN --acn-v2 -icdPdus With-Acn -if BitStream_EncodeOctetString &
p4=$!
wait $p1; wait $p2; wait $p3; wait $p4

# without the option an application can use the REAL functions of the runtime, also when the grammar has no REAL
out=$work/user
mkdir "$out"
run_compiler -c -ACN -if BitStream_EncodeReal -if BitStream_DecodeReal -if Asn1Real_Equal \
    -if Acn_Enc_Real_IEEE754_64_big_endian -if Acn_Dec_Real_IEEE754_64_big_endian -o "$out" "$t/073.asn1" "$t/073.acn"
cat >"$out/user.c" <<'EOF'
#include "073.h"
#include "asn1crt_encoding_acn.h"
int main(void)
{
    byte buf[32];
    BitStream s;
    asn1Real x = 0, y = 0;
    asn1Real32 f = 1.5f;
    asn1Real64 d = 100.25;
    BitStream_Init(&s, buf, sizeof(buf));
    BitStream_EncodeReal(&s, f);
    Acn_Enc_Real_IEEE754_64_big_endian(&s, d);
    BitStream_AttachBuffer(&s, buf, sizeof(buf));
    return BitStream_DecodeReal(&s, &x) && Acn_Dec_Real_IEEE754_64_big_endian(&s, &y) && Asn1Real_Equal(x, 1.5) && Asn1Real_Equal(y, d) ? 0 : 1;
}
EOF
cc -std=c11 -Wall -Wextra -Werror -I "$out" "$out"/*.c -o "$out/user" -lm
"$out/user"
echo "without -noReal: REAL functions for an application OK"

out=$work/reject
mkdir "$out"
# no_real_reject NAME EXPECTED FLAGS...: the .asn1 text from stdin, an .acn beside it when there is one
no_real_reject() {
    name=$1; expected=$2
    shift 2
    cat >"$out/$name.asn1"
    acn=
    [ -f "$out/$name.acn" ] && acn=$name.acn
    rc=0
    # shellcheck disable=SC2086
    (cd "$out" && run_compiler_60s "$@" -o . "$name.asn1" $acn) >"$out/$name.txt" 2>&1 || rc=$?
    if [ $rc = 0 ] || ! grep -qF "$expected" "$out/$name.txt"; then cat "$out/$name.txt"; echo "-noReal $name FAILED (rc $rc)"; exit 1; fi
}
no_real_reject component 'component.asn1:3:19: error: The type REAL cannot be used with the option -noReal' -c -uPER -noReal <<'EOF'
M DEFINITIONS AUTOMATIC TAGS ::= BEGIN
T ::= SEQUENCE (SIZE (1..2)) OF CHOICE { x NULL,
                 y REAL (0.0 .. 1.0) }
END
EOF
no_real_reject value 'value.asn1:3:3: error: The type REAL cannot be used with the option -noReal' -c -uPER -noReal <<'EOF'
M DEFINITIONS AUTOMATIC TAGS ::= BEGIN
T ::= INTEGER (0..3)
pi REAL ::= 3.14
END
EOF
printf 'M DEFINITIONS ::= BEGIN\nT [] { a [], b [present-when a > 10.5] }\nEND\n' >"$out/expression.acn"
no_real_reject expression 'expression.acn:2:33: error: A number with a decimal point cannot be used in a present-when expression' -c -ACN -noReal <<'EOF'
M DEFINITIONS AUTOMATIC TAGS ::= BEGIN
T ::= SEQUENCE { a INTEGER (0..255), b INTEGER (0..10) OPTIONAL }
END
EOF
printf 'M DEFINITIONS ::= BEGIN\nInner [] { a [], b [] }\nT [] { item [] { a [], b [present-when a > 10.5] } }\nEND\n' >"$out/at-use.acn"
no_real_reject at-use 'at-use.acn:3:43: error: A number with a decimal point cannot be used in a present-when expression' -c -ACN -noReal <<'EOF'
M DEFINITIONS AUTOMATIC TAGS ::= BEGIN
Inner ::= SEQUENCE { a INTEGER (0..255), b INTEGER (0..10) OPTIONAL }
T ::= SEQUENCE { item Inner }
END
EOF
no_real_reject include "Function 'BitStream_DecodeReal' (option -if) works with REAL" -c -uPER -noReal -if BitStream_DecodeReal <<'EOF'
M DEFINITIONS AUTOMATIC TAGS ::= BEGIN
T ::= INTEGER (0..3)
END
EOF
echo "-noReal rejections OK"
# another language: a warning, no error
run_compiler -Ada -uPER -noReal -o "$out" "$out/component.asn1" 2>"$out/ada.txt"
grep -qF 'warning: -noReal (C code without REAL) is implemented for C only: ignored for Ada' "$out/ada.txt"
echo "-noReal with -Ada: warning OK"
}

part_c_runtime_optimised() {
# GitHub issue 448: every file of the C runtime compiles without warnings when optimised, also without the assertions
out=$work/rtlopt
mkdir "$out"
cp "$root"/../asn1crt/*.[ch] "$out"
for opt in -Os "-O3 -DNDEBUG"; do
    # shellcheck disable=SC2086
    (cd "$out" && cc -std=c11 -pedantic-errors $opt -Wall -Wextra -Wuninitialized -Wmaybe-uninitialized -Wshadow -Werror -c ./*.c)
    echo "C runtime $opt OK"
done
}

part_acn_068() {
# GitHub issue 264: the accepted form of post-encoding-function / post-decoding-validator / save-position, with the functions of a user.
t=$root/test-cases/acn-wire
for mode in "" --acn-v2; do
    out=$work/acn068$mode
    mkdir "$out" "$out/ada"
    # shellcheck disable=SC2086
    run_compiler -c -ACN $mode -equal -o "$out" "$t/068.asn1" "$t/068.acn"
    # the header of the user's functions, which the generated code includes and declares itself
    : >"$out/functions068.h"
    cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
        -I "$out" "$out"/*.c "$t/068_wire_test.c" -o "$out/wire_test"
    "$out/wire_test"
    # shellcheck disable=SC2086
    run_compiler -Ada -ACN $mode -equal -o "$out/ada" "$t/068.asn1" "$t/068.acn"
    cp "$t/068_functions.ads" "$out/ada/functions068.ads"
    cp "$t/068_functions.adb" "$out/ada/functions068.adb"
    cp "$t/068_wire_test.adb" "$out/ada/wire_test.adb"
    (cd "$out/ada" && gnatmake -q -gnat2012 -gnata wire_test.adb && ./wire_test)
    echo "acn-wire 068 $mode (C, Ada) OK"
done
# A save-position field without the functions is an error only where the position would be saved: not without an ACN codec,
# nor in Python.
out=$work/acn068field
mkdir "$out" "$out/py"
echo "Mdl DEFINITIONS AUTOMATIC TAGS ::= BEGIN T ::= SEQUENCE { a BOOLEAN } END" >"$out/f.asn1"
echo "Mdl DEFINITIONS ::= BEGIN T [] { a [], mark NULL [save-position, pattern '00'H] } END" >"$out/f.acn"
run_compiler -c -uPER -o "$out" "$out/f.asn1" "$out/f.acn"
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -I "$out" -c "$out/f.c" -o "$out/f.o"
run_compiler -python -ACN -o "$out/py" "$out/f.asn1" "$out/f.acn"
echo "acn-wire 068 field alone OK"
}

part_acn_069() {
# GitHub PR 455 (C only): a negative INTEGER that does not fit its field is refused without the constraint check, and a
# push callback may leave old octets in the chunk (streaming). Legacy and --acn-v2, ASan / UBSan.
t=$root/test-cases/acn-wire
for mode in "" --acn-v2; do
    out=$work/acn069$mode
    mkdir "$out"
    # shellcheck disable=SC2086
    run_compiler -c -ACN $mode -equal -o "$out" "$t/069.asn1" "$t/069.acn"
    for def in "" -DASN1SCC_STREAMING; do
        # shellcheck disable=SC2086
        cc -std=c11 -pedantic-errors -Wall -Wextra -Werror $def -fsanitize=address,undefined \
            -fno-sanitize-recover=undefined -I "$out" "$out"/*.c "$t/069_wire_test.c" -o "$out/wire_test"
        "$out/wire_test"
    done
    echo "acn-wire 069 $mode OK"
done
}

part_acn_070() {
# GitHub PR 456, PR 453: the decoders of the Python and Rust runtimes accept and refuse what those of C do, with the same value and
# the same number of bits read. 070_messages.txt holds the messages (ACN, uPER, XER) and the results; C (ASan / UBSan), Python and
# Rust (not XER: Rust XER does not compile yet) must print them.
t=$root/test-cases/acn-wire
out=$work/acn070
mkdir "$out" "$out/c" "$out/python" "$out/rust"
for lang in c python; do
    run_compiler -$lang -uPER -ACN -XER -equal -o "$out/$lang" "$t/070.asn1" "$t/070.acn"
done
run_compiler -Rust -uPER -ACN -equal -o "$out/rust" "$t/070.asn1" "$t/070.acn"
cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
    -I "$out/c" "$out/c"/*.c "$t/070_wire_test.c" -lm -o "$out/c/wire_test"
"$out/c/wire_test" "$t/070_messages.txt" >"$out/c/wire.out"
diff "$t/070_messages.txt" "$out/c/wire.out" || { echo "acn-wire 070 C FAILED"; exit 1; }
python3 -I "$t/070_wire_test.py" "$out/python" "$t/070_messages.txt" >"$out/python/wire.out"
diff "$t/070_messages.txt" "$out/python/wire.out" || { echo "acn-wire 070 Python FAILED"; exit 1; }
run_rust_test "$out/rust" "$t/070_wire_test.rs" "$t/070_messages.txt" >"$out/rust.out"
diff "$t/070_messages.txt" "$out/rust.out" || { echo "acn-wire 070 Rust FAILED"; exit 1; }
echo "acn-wire 070 OK"
}

part_acn_071() {
# The Rust encoders into buffers that are too short, like 022 for C: every value of 071_messages.txt (uPER, ACN) into buffers of 0
# octets up to its length. FALSE with the code -1 and the start of the encoding in the buffer, the whole encoding in the full one;
# result, code, position and octets as in C (ASan / UBSan). The decoders of the message cut at each octet accept what C accepts.
t=$root/test-cases/acn-wire
out=$work/acn071
mkdir "$out" "$out/c" "$out/rust"
run_compiler -c -uPER -ACN -equal -o "$out/c" "$t/071.asn1" "$t/071.acn"
run_compiler -Rust -uPER -ACN -equal -o "$out/rust" "$t/071.asn1" "$t/071.acn"
cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
    -I "$out/c" "$out/c"/*.c "$t/071_wire_test.c" -lm -o "$out/c/wire_test"
# 65539 elements of 0..2: the first fragment (C4) or the last one (03) holds the value 3 and valid elements follow it, or the length
# of the last one is wrong
{ cat "$t/071_messages.txt"
  python3 -c 'z = "00"
print("Big|U|C4C0" + z * 16383 + "0300|REFUSED\nBig|U|C4" + z * 16384 + "03C0|REFUSED\nBig|U|C4" + z * 16384 + "0400|REFUSED")'
} >"$out/messages.txt"
"$out/c/wire_test" "$out/messages.txt" >"$out/c.out" || { cat "$out/c.out"; echo "acn-wire 071 C FAILED"; exit 1; }
run_rust_test "$out/rust" "$t/071_wire_test.rs" "$out/messages.txt" >"$out/rust.out"
diff "$out/c.out" "$out/rust.out" || { echo "acn-wire 071 Rust FAILED"; exit 1; }
echo "acn-wire 071 OK"
}

part_acn_074() {
# Scala (GitHub issue 451, Issue 607): the same right, wrong and incomplete messages in C (ASan / UBSan) and in Scala give the same
# value and position, or are refused; an exception of the Scala decoder ends the test. Needs sbt.
command -v sbt >/dev/null || { echo "this part needs sbt (Scala)" >&2; exit 1; }
t=$root/test-cases/acn-wire
out=$work/acn074
mkdir "$out" "$out/c" "$out/acn" "$out/uper"
run_compiler -c -ACN -uPER -renamePolicy 3 -o "$out/c" "$t/074.asn1" "$t/074_uper.asn1" "$t/074.acn"
cc -std=c11 -Wall -Wextra -Werror -fsanitize=address,undefined -fno-sanitize-recover=undefined \
    -I "$out/c" "$out"/c/*.c "$t/074_wire_test.c" -lm -o "$out/c/wire_test"
"$out/c/wire_test" "$t/074_messages.txt" >"$out/c.out"
diff "$t/074_messages.txt" "$out/c.out" || { echo "acn-wire 074 C FAILED"; exit 1; }
echo "acn-wire 074 C OK"
# one sbt project for both: some types of the uPER file do not compile for ACN
run_compiler -Scala -ACN -renamePolicy 3 -o "$out/acn" "$t/074.asn1" "$t/074.acn"
run_compiler -Scala -uPER -renamePolicy 3 -o "$out/uper" "$t/074_uper.asn1"
cp "$out"/uper/src/main/scala/asn1src/*.scala "$out/acn/src/main/scala/asn1src/"
cp "$t/074_wire_test.scala" "$out/acn/src/main/scala/"
(cd "$out/acn" && sbt -batch -no-colors "run $t/074_messages.txt $out/scala.out" >sbt.log 2>&1 </dev/null) || { grep -v '\[warn\]' "$out/acn/sbt.log" | tail -30; echo "acn-wire 074 Scala FAILED"; exit 1; }
diff "$t/074_messages.txt" "$out/scala.out" || { echo "acn-wire 074 Scala FAILED"; exit 1; }
echo "acn-wire 074 Scala OK"
}

part_acn_072() {
# Issues 477, 608: Ada takes the sizes of INTEGER and REAL from the board (-t). -wordSize / -fpWordSize change no generated file
# and get a warning when they say something else; with C in the same run they are an error. The programs use streams of exactly
# the declared size, the first and the last value of the types, and mapping functions that leave the range of the field.
t=$root/test-cases/acn-wire
warning="is ignored: the Ada board (option -t) has"
for mode in "" --acn-v2; do
    # board, target option, options, the number of ignored ones
    while IFS='|' read -r board target options ignored; do
        out=$work/acn072$mode$board$(echo "$options" | tr -d ' ')
        mkdir "$out"
        [ -d "$work/acn072$mode$board" ] || {
            mkdir "$work/acn072$mode$board"
            # shellcheck disable=SC2086
            run_compiler -Ada -ACN $mode -equal $target -o "$work/acn072$mode$board" "$t/072.asn1" "$t/072.acn" \
                2>"$work/072.txt" >"$work/072.out"
            ! grep -F "$warning" "$work/072.txt" || { echo "acn-wire 072 $mode $board: warning without an option"; exit 1; }
        }
        # shellcheck disable=SC2086
        run_compiler -Ada -ACN $mode -equal $target $options -o "$out" "$t/072.asn1" "$t/072.acn" \
            2>"$work/072.txt" >"$work/072.out"
        [ "$(grep -cF "$warning" "$work/072.txt")" = "$ignored" ] \
            || { cat "$work/072.txt"; echo "acn-wire 072 $mode $board $options: not $ignored warnings"; exit 1; }
        diff -r "$work/acn072$mode$board" "$out" || { echo "acn-wire 072 $mode $board $options: other files"; exit 1; }
    done <<EOF
x86||-wordSize 4 -fpWordSize 4|2
x86||-wordSize 8 -fpWordSize 8|0
stm32|-t stm32|-wordSize 4|1
msp430|-t msp430|-wordSize 4|0
msp430|-t msp430|-wordSize 8|1
allboards|-t allboards|-wordSize 4 -fpWordSize 4|2
EOF
    for board in x86 stm32 msp430; do
        out=$work/acn072$mode$board
        incs=
        [ $board = x86 ] || incs="-Isrc -Iasn1rtl -Iboards/$board"
        cp "$t/072_functions.ads" "$out/functions072.ads"
        cp "$t/072_wire_test.adb" "$out/wire_test.adb"
        for checks in "" -gnata -gnatp; do
            # shellcheck disable=SC2086
            (cd "$out" && gnatmake -q -f -gnat2012 $checks $incs wire_test.adb && ./wire_test)
        done
    done
    echo "acn-wire 072 $mode OK"
done
# -fpWordSize 4 keeps its effect where REAL is a Float: a shorter REAL with msp430, no IEEE754-1985-64 with stm32
out=$work/acn072fp4
mkdir "$out" "$out/stm32"
run_compiler -Ada -ACN -t msp430 -fpWordSize 4 -o "$out" "$t/072.asn1" "$t/072.acn" >"$work/072.out"
grep -F "R_REQUIRED_BYTES_FOR_ACN_ENCODING:constant Integer := 9;" "$out/src/acn_wire_board.ads" || { echo "acn-wire 072 msp430 -fpWordSize 4: size of R"; exit 1; }
printf 'M DEFINITIONS ::= BEGIN\nR ::= REAL\nEND\n' >"$out/r.asn1"
printf 'M DEFINITIONS ::= BEGIN\nR [encoding IEEE754-1985-64]\nEND\n' >"$out/r.acn"
run_compiler -Ada -ACN -t stm32 -o "$out/stm32" "$out/r.asn1" "$out/r.acn" >"$work/072.out"
! run_compiler -Ada -ACN -t stm32 -fpWordSize 4 -o "$out/stm32" "$out/r.asn1" "$out/r.acn" 2>"$work/072.txt" >"$work/072.out" \
    || { echo "acn-wire 072 stm32 -fpWordSize 4: IEEE754-1985-64 accepted"; exit 1; }
grep -F "r.acn:" "$work/072.txt"
out=$work/acn072c
mkdir "$out"
run_compiler -c -Ada -renamePolicy 1 -ACN -t msp430 -wordSize 4 -o "$out" "$t/072.asn1" "$t/072.acn" >"$work/072.out"
! run_compiler -c -Ada -renamePolicy 1 -ACN -wordSize 4 -o "$out" "$t/072.asn1" "$t/072.acn" 2>"$work/072.txt" >"$work/072.out" \
    || { echo "acn-wire 072: C and Ada with -wordSize 4 on x86 accepted"; exit 1; }
grep -F -- "-wordSize 4 does not fit the Ada board (option -t), which has 8" "$work/072.txt"
echo "acn-wire 072 C and Ada in one run OK"
}

# --part NAME: one part, in this process (used by the call below)
if [ "${1:-}" = --part ]; then
    start=$(date +%s)
    "part_$2"
    echo "part $2 OK ($(($(date +%s) - start)) s)"
    exit 0
fi

all=$(sed -n 's/^part_\([a-z0-9_]*\)() {$/\1/p' "$0")
jobs=4
if [ "${1:-}" = --list ]; then
    echo "$all"
    exit 0
elif [ "${1:-}" = -j ]; then
    jobs=$2
    shift 2
fi
for part in "$@"; do
    echo "$all" | grep -qxF -- "$part" || { echo "no part '$part' (--list prints the names)"; exit 2; }
done
[ $# -gt 0 ] || set -- $all

# every part runs, also after a failure; a part prints its output when it ends, one part at a time
if ! printf '%s\n' "$@" | TMPDIR=$work xargs -P "$jobs" -n 1 sh -c '
    rc=0
    sh "$0" --part "$2" >"$1/$2.log" 2>&1 || { rc=1; echo "part $2 FAILED" | tee -a "$1/failed" >>"$1/$2.log"; }
    flock "$1/print" cat "$1/$2.log"
    exit $rc' "$0" "$work"; then
    cat "$work/failed"
    exit 1
fi
echo "acn-v2 wire checks passed ($# parts)"
