#!/bin/sh
# Build the compilers that the tests of a CI master run build from vlib/v/v.v, next to the
# run's compiler: a plain one and one with the ownership checker. The `v` launcher serves those
# builds with copies of them (cmd/v/shared_test_compiler.v), so the test sessions do not build V.
# usage: build_test_compilers.sh FOLDER ASSET [V FLAGS...]
# Run it in the checkout, with the optimized compiler installed as ./v. It writes
# FOLDER/ASSET-shared-v3 and FOLDER/ASSET-shared-v3-ownership with their .sha256 checksums.
set -eu

folder=$1
asset=$2
shift 2
vlib="$PWD/vlib"
# The same build as the V3 unit tests of compiler_ci had: optimized, and with the C of the
# compiler split into units, so that the job that builds them is not held up for long.
(
  unset VFLAGS VEXE
  ./v -gc none -path "$vlib" -prod -cc clang -parallel-cc "$@" \
    -o "$folder/$asset-shared-v3" vlib/v/v.v &
  plain=$!
  ./v -gc none -d ownership -path "$vlib" -prod -cc clang -parallel-cc "$@" \
    -o "$folder/$asset-shared-v3-ownership" vlib/v/v.v &
  ownership=$!
  status=0
  wait "$plain" || status=$?
  wait "$ownership" || status=$?
  exit "$status"
)
cd "$folder"
for variant in shared-v3 shared-v3-ownership; do
  shasum -a 256 "$asset-$variant" > "$asset-$variant.sha256"
done
