#!/bin/sh
# Keep V's bootstrap source processing on the target, and compile its C on the host.
set -eu

if [ "$#" -ne 2 ]; then
  echo 'Usage: bootstrap_emulated.sh snapshot|generate|install s390x|riscv64' >&2
  exit 1
fi
stage=$1
arch=$2
case "$arch" in
  s390x|riscv64) ;;
  *) echo "Unsupported bootstrap architecture: $arch" >&2; exit 1 ;;
esac
case "$stage" in
  snapshot) ;;
  generate|install)
    if [ "$(uname -m)" != "$arch" ]; then
      echo "The $stage stage must run in the $arch container" >&2
      exit 1
    fi
    ;;
  *) echo "Unknown bootstrap stage: $stage" >&2; exit 1 ;;
esac

project="$PWD/vbootstrap.project"
case "$stage" in
  snapshot)
    cc="$arch-linux-gnu-gcc"
    if [ "$("$cc" -dumpmachine)" != "$arch-linux-gnu" ]; then
      echo "The cross compiler must target $arch-linux-gnu" >&2
      exit 1
    fi
    make --no-print-directory latest_vc
    git -C vc rev-parse HEAD
    # Match GNUmakefile's Linux snapshot flags and compatibility filter. This
    # binary is only executed by the following step in the target container.
    if [ "$arch" = riscv64 ]; then
      # Linker relaxation shortens calls one by one. For the single C file of a
      # compiler that takes minutes, while linking without it takes a second.
      sh cmd/tools/vc_compat.sh vc/v.c "$cc" -DCUSTOM_DEFINE_v1_fallback \
        -std=c99 -w -mno-relax -o v1 -- -lm -lpthread -latomic
    else
      sh cmd/tools/vc_compat.sh vc/v.c "$cc" -DCUSTOM_DEFINE_v1_fallback \
        -std=c99 -w -o v1 -- -lm -lpthread
    fi
    ;;
  generate)
    make --no-print-directory latest_tcc
    ./v1 -version
    set --
    if [ "$arch" = riscv64 ]; then
      set -- -no-retry-compilation -ldflags -latomic
    fi
    # Export the same unoptimized, GC-free cmd/v build as the v1 -> v2 make
    # stage, including native support files and link flags. An exported project
    # does not infer the host libc, so select these Ubuntu containers' glibc.
    # Architecture decisions still come from V running in the target container.
    # QEMU runs each guest thread on its own host thread, so let V use every core.
    (
      unset VFLAGS VEXE
      ./v1 -gc none -cc gcc -glibc "$@" \
        -generate-c-project "$project" -o ./v cmd/v
    )
    ;;
  install)
    test -f "$project/v"
    cp "$project/v" ./v
    chmod 755 ./v
    ./v -version
    rm -rf "$project" ./v1
    ;;
esac
