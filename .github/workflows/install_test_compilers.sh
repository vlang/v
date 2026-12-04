#!/usr/bin/env bash
# Install the compilers that the first job of a CI master run built from vlib/v/v.v for the tests
# (build_test_compilers.sh), and name them in the variables that the test runner and the `v`
# launcher read. Test sessions then copy them instead of building V.
# usage: install_test_compilers.sh FOLDER ASSET
# Run it in the checkout of the run's commit. It fails if a compiler or its checksum is missing.
set -euo pipefail

folder=$1
asset=$2
target="${RUNNER_TEMP:?}/v-test-compilers"
mkdir -p "$target"
for variant in shared-v3 shared-v3-ownership; do
  file="$asset-$variant"
  if [ ! -f "$folder/$file" ] || [ ! -f "$folder/$file.sha256" ]; then
    echo "The compiler artifact has no $variant test compiler with its checksum" >&2
    exit 1
  fi
  if command -v sha256sum >/dev/null 2>&1; then
    (cd "$folder" && sha256sum --check "$file.sha256")
  else
    (cd "$folder" && shasum -a 256 --check "$file.sha256")
  fi
  install -m 755 "$folder/$file" "$target/$variant"
done
{
  echo "V3_TEST_UNIT_SHARED_V3=$target/shared-v3"
  echo "V3_TEST_UNIT_SHARED_V3_OWNERSHIP=$target/shared-v3-ownership"
  echo "V3_TEST_UNIT_V3_SRC=$PWD/vlib/v/v.v"
} >> "${GITHUB_ENV:?}"
