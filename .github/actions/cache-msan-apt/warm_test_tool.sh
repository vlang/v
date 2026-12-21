#!/usr/bin/env bash
set -euo pipefail

directory=$(mktemp -d)
trap 'rm -rf -- "$directory"' EXIT
# Warm the launcher with an empty selection. Resolve the real inputs after APT installs.
export GITHUB_JOB="$SANITIZER_GITHUB_JOB" VTEST_LIST_UNITS="$directory/units"
export VTEST_ONLY="$directory/no-tests"
case "$1" in
  test-self) ./v -cc tcc -silent test-self -msan-compiler .github ;;
  build-examples) VJOBS=4 ./v -silent build-examples ;;
  *) exit 1 ;;
esac
