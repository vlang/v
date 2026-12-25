#!/bin/sh
# Prepare a compiler without changing the flags of its tests.
set -eu

platform() {
  arch=$(uname -m)
  host_os=$(uname -s)
  termux_prefix=
  case "${PREFIX:-}" in *com.termux*) termux_prefix=1 ;; esac
  if [ "$host_os" = Linux ] && [ -n "${TERMUX_VERSION:-}$termux_prefix" ]; then
    # Termux uses Android's bionic libc, so it cannot reuse glibc binaries.
    # A 64-bit kernel can host 32-bit Termux; require a known 64-bit userland.
    [ "$(getconf LONG_BIT 2>/dev/null)" = 64 ] || return 0
    case "$arch" in
      aarch64) echo termux-arm64 ;;
      x86_64) echo termux-x64 ;;
    esac
    return
  fi
  case "$host_os:$arch" in
    Linux:x86_64)
      # The shared Linux compiler is built on Ubuntu 22.04. musl, non-Termux
      # Android and older glibc installations must build their own compiler.
      if getconf GNU_LIBC_VERSION 2>/dev/null | awk '
        { split($2, v, "."); if ($1 == "glibc" && (v[1] > 2 || (v[1] == 2 && v[2] >= 35))) ok = 1 }
        END { exit !ok }'; then
        echo linux-x64
      fi
      ;;
    Darwin:arm64|Darwin:x86_64)
      major=$(sw_vers -productVersion | cut -d . -f 1)
      if [ "$major" -ge 15 ]; then
        case "$arch" in arm64) echo macos-arm64 ;; *) echo macos-x64 ;; esac
      fi
      ;;
    MINGW*:x86_64|MSYS*:x86_64) echo windows-x64 ;;
  esac
}

if [ "${1:-}" = --platform ]; then
  platform
  exit 0
fi
case "${V_CI_SOURCE_BUILD:-0}" in
  0|1) ;;
  *) echo 'V_CI_SOURCE_BUILD must be 0 or 1' >&2; exit 1 ;;
esac
case "${V_CI_BOOTSTRAP_FALLBACK:-0}" in
  0|1) ;;
  *) echo 'V_CI_BOOTSTRAP_FALLBACK must be 0 or 1' >&2; exit 1 ;;
esac
case "${V_CI_VPROD_PARALLEL_CC:-0}" in
  0|1) ;;
  *) echo 'V_CI_VPROD_PARALLEL_CC must be 0 or 1' >&2; exit 1 ;;
esac
tcc_only=${V_CI_PREBUILT_TCC_ONLY:-0}
case "$tcc_only" in
  0|1) ;;
  *) echo 'V_CI_PREBUILT_TCC_ONLY must be 0 or 1' >&2; exit 1 ;;
esac
compiler_only=${V_CI_PREBUILT_COMPILER_ONLY:-0}
case "$compiler_only" in
  0|1) ;;
  *) echo 'V_CI_PREBUILT_COMPILER_ONLY must be 0 or 1' >&2; exit 1 ;;
esac
bootstrap_sources=${V_CI_PREBUILT_BOOTSTRAP_SOURCES:-1}
case "$bootstrap_sources" in
  0|1) ;;
  *) echo 'V_CI_PREBUILT_BOOTSTRAP_SOURCES must be 0 or 1' >&2; exit 1 ;;
esac
cache_warmup=${V_CI_PREBUILT_CACHE_WARMUP:-1}
case "$cache_warmup" in
  0|1) ;;
  *) echo 'V_CI_PREBUILT_CACHE_WARMUP must be 0 or 1' >&2; exit 1 ;;
esac
report_tcc=${V_CI_REPORT_TCC:-1}
case "$report_tcc" in
  0|1) ;;
  *) echo 'V_CI_REPORT_TCC must be 0 or 1' >&2; exit 1 ;;
esac
# Emulated jobs split the source build: `generate` writes the optimized compiler's
# C project to vprod.project, the job's host compiles it with a cross compiler
# (`make -C vprod.project`), and `install` installs the result.
stage=${V_CI_VPROD_STAGE:-}
case "$stage" in
  ''|generate|install) ;;
  *) echo 'V_CI_VPROD_STAGE must be generate or install' >&2; exit 1 ;;
esac
if [ -n "$stage" ] && [ "${V_CI_SOURCE_BUILD:-0}" != 1 ]; then
  echo 'V_CI_VPROD_STAGE needs V_CI_SOURCE_BUILD=1' >&2
  exit 1
fi
vprod_project="$PWD/vprod.project"

sha=$(git rev-parse 'HEAD^{commit}')
host_platform=$(platform)
prebuilt=${V_CI_PREBUILT:-}

# Only reuse the verified artifact supplied by this workflow run. Standalone
# jobs and other commits build an optimized compiler from their own checkout.
if [ "${V_CI_SOURCE_BUILD:-0}" = 1 ]; then
  prebuilt=
fi

if [ "$#" -eq 0 ]; then
  set -- -j4
fi

reuse_prebuilt_tcc() (
  [ "$host_platform" = linux-x64 ] && [ -n "${V_CI_PREBUILT_TCC:-}" ] || exit 1
  [ ! -e thirdparty/tcc ] && [ ! -L thirdparty/tcc ] || exit 1
  archive="$V_CI_PREBUILT_TCC/tcc.tar"
  [ -f "$archive" ] && [ -f "$archive.sha256" ] || exit 1
  expected=$(awk 'NR == 1 {print $1}' "$archive.sha256") || exit 1
  actual=$(sha256sum "$archive") || exit 1
  if [ "${actual%% *}" != "$expected" ]; then
    echo 'Shared TCC checksum mismatch' >&2
    exit 1
  fi
  staging=$(mktemp -d thirdparty/.v-ci-tcc.XXXXXX) || exit 1
  trap 'rm -rf -- "$staging"' EXIT
  mkdir "$staging/thirdparty" || exit 1
  tar -xf "$archive" -C "$staging/thirdparty" || exit 1
  bundle="$staging/thirdparty/tcc"
  [ -x "$bundle/tcc.exe" ] && [ -s "$bundle/lib/libgc.a" ] || exit 1
  # TCC looks up its bundled resources relative to the checkout.
  # Invoke it directly so the Boehm probe cannot fall back to the system compiler.
  gc_include="$PWD/thirdparty/libgc/include"
  cat > "$staging/check.c" <<'C' || exit 1
#include <gc/gc.h>
int main(void) {
    GC_INIT();
    return GC_MALLOC(32) == 0;
}
C
  if ! (
    unset C_INCLUDE_PATH CPATH
    cd "$staging" || exit 1
    thirdparty/tcc/tcc.exe -I"$gc_include" \
      -DGC_THREADS=1 -DTHREAD_LOCAL_ALLOC=1 -DGC_BUILTIN_ATOMIC=1 \
      -o check check.c thirdparty/tcc/lib/libgc.a -ldl -lpthread &&
      ./check
  ); then
    echo 'Shared TCC did not pass the host compatibility check' >&2
    exit 1
  fi
  mv "$bundle" thirdparty/tcc || exit 1
  echo 'Using the shared TCC after checking host compatibility'
)

# The first stage only compiles cmd/v once, so compiling it with GCC takes longer than
# running it. bootstrapping_ci.yml covers `make` without these settings.
# If the TCC build of the first stage fails or hangs, the bootstrap starts again without it.
bootstrap_v() {
  if [ "$host_platform" = linux-x64 ] && [ -z "${CC:-}" ]; then
    limit=
    if command -v timeout >/dev/null 2>&1; then limit='timeout 600'; fi
    if $limit make "$@" BOOTSTRAP_VC_FAST_CC=./thirdparty/tcc/tcc.exe; then return; fi
    echo 'The bootstrap with TCC failed; compiling the first stage with the C compiler'
  fi
  make "$@"
}

if [ -n "$prebuilt" ]; then
  asset="$sha-$host_platform"
  if [ -z "$host_platform" ] || [ "$(basename "$prebuilt")" != "$asset" ]; then
    echo 'Prebuilt compiler does not match this checkout and platform' >&2
    exit 1
  fi
  # Check the digest directly, rather than trusting paths in a checksum file.
  expected=$(awk 'NR == 1 {print $1}' "$prebuilt.sha256")
  case "$expected" in ''|*[!0-9a-f]*) echo 'Invalid compiler checksum' >&2; exit 1 ;; esac
  if [ "${#expected}" -ne 64 ]; then
    echo 'Invalid compiler checksum length' >&2
    exit 1
  fi
  if command -v sha256sum >/dev/null 2>&1; then
    actual=$(sha256sum "$prebuilt" | cut -d ' ' -f 1)
  else
    actual=$(shasum -a 256 "$prebuilt" | cut -d ' ' -f 1)
  fi
  if [ "$actual" != "$expected" ]; then
    echo 'Prebuilt compiler checksum mismatch' >&2
    exit 1
  fi
  if [ "$compiler_only" = 0 ]; then
    if [ "$tcc_only" = 1 ] || [ "$bootstrap_sources" = 0 ]; then
      reuse_prebuilt_tcc || make "$@" latest_tcc
    else
      # Tests also need the bootstrap sources and (on older macOS) legacy support.
      make "$@" latest_vc latest_tcc latest_legacy
    fi
  fi
  cp "$prebuilt" ./vprod
  chmod 755 ./vprod
  echo "Using optimized compiler $asset"
elif [ "$stage" = install ]; then
  if [ ! -f "$vprod_project/v" ]; then
    echo "No compiled compiler in $vprod_project; run the generate stage and make -C first" >&2
    exit 1
  fi
  cp "$vprod_project/v" ./vprod
  chmod 755 ./vprod
  rm -rf "$vprod_project"
  echo 'Using optimized compiler compiled from vprod.project'
elif [ -z "$stage" ] && [ "${V_CI_BOOTSTRAP_FALLBACK:-0}" = 1 ]; then
  export VFLAGS=
  bootstrap_v "$@" BOOTSTRAP_STAGES=2
  exit 0
else
  if [ ! -x ./v ]; then
    bootstrap_v "$@"
  fi
  compiler=${V_CI_CC:-}
  if [ -z "$compiler" ]; then
    if command -v clang >/dev/null 2>&1; then
      compiler=clang
    elif command -v gcc >/dev/null 2>&1; then
      compiler=gcc
    else
      compiler=cc
    fi
  fi
  case "$compiler" in *tcc*) echo 'A production compiler needs an optimizing C compiler' >&2; exit 1 ;; esac
  # Export the C project before native optimization to keep peak memory down.
  # Clear inherited test/backend flags and recursive make settings only here.
  if [ "$stage" = generate ]; then
    (
      unset VFLAGS VEXE VPROD MAKEFLAGS MFLAGS
      sh cmd/tools/build_vprod.sh ./v ./vprod "$compiler" "$vprod_project"
    )
    echo "Generated the optimized compiler's C project in $vprod_project"
    exit 0
  fi
  (
    unset VFLAGS VEXE VPROD MAKEFLAGS MFLAGS
    if [ "${V_CI_VPROD_PARALLEL_CC:-0}" = 1 ]; then
      if ./v self -prod -cc "$compiler" -parallel-cc -o ./vprod; then
        exit 0
      fi
      rm -f ./vprod
      echo 'Parallel C build failed, retrying with the exported C project' >&2
    fi
    sh cmd/tools/build_vprod.sh ./v ./vprod "$compiler"
  )
fi

(
  unset VFLAGS VEXE
  ./vprod -version
)
mv -f ./vprod ./v
if [ -n "$prebuilt" ] && { [ "$tcc_only" = 1 ] || [ "$compiler_only" = 1 ]; }; then
  exit 0
fi
if [ "$report_tcc" = 1 ]; then
  ./v -gc none run cmd/tools/detect_tcc.v
fi
if [ -n "${GITHUB_JOB:-}" ]; then
  find "$(pwd -P)/.github/problem-matchers" -type f -name '*.json' -print |
    LC_ALL=C sort | while IFS= read -r matcher; do
      printf '::add-matcher::%s\n' "$matcher"
    done
fi
if [ -z "$prebuilt" ] || [ "$cache_warmup" = 1 ]; then
  make "$@" cache-basic-modules
fi
