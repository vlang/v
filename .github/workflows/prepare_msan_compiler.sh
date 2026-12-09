#!/usr/bin/env bash
set -euo pipefail

build_root=$(mktemp -d "$RUNNER_TEMP/v-msan-build.XXXXXX")
trap 'rm -rf -- "$build_root"' EXIT

# Keep V's production mode and use Clang's faster -O2 optimization for this CI compiler.
# Include AMD64 for the freestanding probes that run with the instrumented compiler.
GITHUB_JOB=sanitize-memory-clang ./v -prod -parallel-cc -no-prod-options -compile-backend amd64 \
  -cflags -O2 -cflags -fsanitize=memory \
  -o "$build_root/v" cmd/v

mv "$build_root/v" v
