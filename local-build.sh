#!/bin/bash
echo "****"
echo "$1"
echo "****"
source "$HOME/.sdkman/bin/sdkman-init.sh"
echo "git config --global --add safe.directory /app/.git"

cd /workdir/ || exit
git config --global --add safe.directory /app/.git || exit
git config --global --add safe.directory /app//.git || exit
git config --global --add safe.directory /app/asn1scc/.git || exit
echo "git clone /app/ asn1scc"
git clone /app/ asn1scc || exit
cd asn1scc || exit
echo "git checkout $1"
git checkout "$1" || exit
echo "git config --global --add safe.directory /app/.git"
git config --global --add safe.directory /app/.git || exit
echo "git pull"
git pull || exit
echo "git rev-parse --abbrev-ref HEAD"
git rev-parse --abbrev-ref HEAD || exit
echo "dotnet build"
dotnet build Antlr/ || exit 1
dotnet build parseStg2/ || exit 1
dotnet build "asn1scc.sln" || exit 1
echo "=== Toolchain ==="
for t in gcc gcov gnatmake gprbuild gnatprove; do printf '%-10s ' "$t"; ("$t" --version 2>&1 || true) | head -1; done
cd v4Tests || exit 1
echo "run local tests"

# --- Ada RTL proof (gnatprove on the SPARK units of the runtime) ---------
echo "prove the Ada RTL (gnatprove, boards x86 and msp430)"
./scripts/proveAdaRtl.sh || exit 1


# --- Ada+acnv2 (run first: newest path, fail-fast) -----------------------
echo "run Ada tests, with word-size=4, slim-mode=false, acnv2"
../regression/bin/Debug/net10.0/regression -l Ada -ws 4 -s false -p 48 -acnv2 || exit 1

echo "run Ada tests, with word-size=8, slim-mode=false, acnv2"
../regression/bin/Debug/net10.0/regression -l Ada -ws 8 -s false -p 48 -acnv2 || exit 1


echo "run c tests, with word-size=4, slim-mode=false, acnv2"
../regression/bin/Debug/net10.0/regression -l c -ws 4 -s false -p 48 -acnv2 || exit 1


echo "run c tests, with word-size=8, slim-mode=true, acnv2"
../regression/bin/Debug/net10.0/regression -l c -ws 8 -s true -p 48 -acnv2 || exit 1


echo "run c tests, with word-size=8, slim-mode=false, acnv2"
../regression/bin/Debug/net10.0/regression -l c -ws 8 -s false -p 48 -acnv2 || exit 1

echo "run acn-v2 wire checks (C)"
./scripts/runWireTests.sh || exit 1

echo "run the range algebra property test"
./scripts/checkRangeAlgebra.sh || exit 1

echo "run -icdPdus checks (C)"
./scripts/runIcdPdusTests.sh || exit 1

echo "run ICD tests (-icdAcn)"
python3 ./scripts/runIcdTests.py --require-excel || exit 1

echo "run c tests, with word-size=4, slim-mode=false"
../regression/bin/Debug/net10.0/regression -l c -ws 4 -s false -p 48 || exit 1

echo "run Ada tests, with word-size=4, slim-mode=false"
../regression/bin/Debug/net10.0/regression -l Ada -ws 4 -s false -p 48 || exit 1

echo "run c tests, with word-size=8, slim-mode=true, -ig"
../regression/bin/Debug/net10.0/regression -l c -ws 8 -s true -p 48 -ig || exit 1

echo "run c tests, with word-size=8, slim-mode=true"
../regression/bin/Debug/net10.0/regression -l c -ws 8 -s true -p 48 || exit 1

echo "run Ada tests, with word-size=8, slim-mode=false"
../regression/bin/Debug/net10.0/regression -l Ada -ws 8 -s false -p 48 || exit 1

echo "run Ada tests, with word-size=8, slim-mode=true"
../regression/bin/Debug/net10.0/regression -l Ada -ws 8 -s true -p 48 || exit 1

echo "run python tests, with word-size=4, slim-mode=false"
../regression/bin/Debug/net10.0/regression -l python -ws 4 -s false -p 48 || exit 1

echo "run python tests, with word-size=8, slim-mode=false"
../regression/bin/Debug/net10.0/regression -l python -ws 8 -s false -p 48 || exit 1

# Rust tests (non-slim only; slim mode is C and Ada only in the regression tool)
echo "run Rust tests, with word-size=4"
../regression/bin/Debug/net10.0/regression -l Rust -ws 4 -s false -p 12 || exit 1

echo "run Rust tests, with word-size=8"
../regression/bin/Debug/net10.0/regression -l Rust -ws 8 -s false -p 12 || exit 1

# Scala & Interop tests
echo "run scala tests"
cd ../PUSCInteropTest || exit 1
dotnet test || exit 1

# Python runtime unit tests
echo "run python runtime unit tests"
cd ../asn1python || exit 1
uvx --python=3.11 pytest tests -v || exit 1

# Python code readability and type-hint checks
echo "run python readability checks"
./tools/check_generated_code.sh || exit 1

# Python backend on the Asn1AcnTestLib corpus (CI workflow "Python Unit Tests")
echo "run python testlib tests"
../v4Tests/scripts/runPythonTestlib.sh || exit 1
