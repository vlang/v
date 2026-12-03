#!/usr/bin/env bash
set -euo pipefail

build_root=$(mktemp -d "$RUNNER_TEMP/v-msan-build.XXXXXX")
trap 'rm -rf -- "$build_root"' EXIT

tcc_pid=
if [ ! -d thirdparty/tcc ]; then
  # Select and probe TCC on this runner while Clang builds V. Keep the
  # incomplete checkout outside V's source tree.
  mkdir "$build_root/thirdparty"
  ln -s "$PWD/cmd" "$build_root/cmd"
  ln -s "$PWD/thirdparty/libgc" "$build_root/thirdparty/libgc"
  make "VROOT=$build_root" latest_tcc &
  tcc_pid=$!
fi

compiler_status=0
# Keep V's production mode and use Clang's faster -O2 optimization for this CI compiler.
GITHUB_JOB=sanitize-memory-clang ./v -prod -parallel-cc -no-prod-options \
  -cflags -O2 -cflags -fsanitize=memory \
  -o "$build_root/v" cmd/v || compiler_status=$?

if [ -n "$tcc_pid" ]; then
  wait "$tcc_pid"
fi
if [ "$compiler_status" -ne 0 ]; then
  exit "$compiler_status"
fi
if [ -n "$tcc_pid" ]; then
  mv "$build_root/thirdparty/tcc" thirdparty/
fi
mv "$build_root/v" v
