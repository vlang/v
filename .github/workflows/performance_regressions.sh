#!/bin/sh
# Fail when the compiler became more than 10% slower than the one of a day ago.
# Both compilers are built the same way, each by itself, and each compiles its own tree.
# Usage: performance_regressions.sh [BASE_COMMIT]
#
# The base is a day old, not the previous commit: most CI runs of master are cancelled by
# a newer push, and a day leaves enough finished runs to measure every commit.
set -eu

root=$(git rev-parse --show-toplevel)
cd "$root"
base=${1:-$(git rev-list -1 --before='24 hours ago' HEAD)}
if [ -z "$base" ]; then
  echo 'The checkout has no commit that is a day old; fetch more history' >&2
  exit 1
fi
base_date=$(git show -s --format=%cI "$base")
work=$(mktemp -d "${TMPDIR:-/tmp}/v-performance.XXXXXX")
cleanup() {
  git worktree remove --force "$work/base" >/dev/null 2>&1 || true
  rm -rf "$work"
}
trap cleanup EXIT

echo "Comparing $(git rev-parse --short HEAD) with $(git rev-parse --short "$base") of $base_date"
git worktree add --quiet --detach "$work/base" "$base"

# A newer compiler may need library code that the base does not have yet, so the base
# starts from the last C snapshot that was published before it.
./v retry -- git clone --quiet --filter=blob:none --no-checkout https://github.com/vlang/vc "$work/vc"
snapshot=$(git -C "$work/vc" rev-list -1 --before="$base_date" HEAD)
git -C "$work/vc" show "$snapshot:v.c" > "$work/v.c"
(
  cd "$work/base"
  "${CC:-cc}" -std=gnu11 -w -o v1 "$work/v.c" -lm -lpthread
  ./v1 -gc none -o v2 cmd/v
  ./v2 -gc none -o v_measured cmd/v
)
./v -gc none -o v2 cmd/v
./v2 -gc none -o v_measured cmd/v
rm -f v2

# `v repeat` compares the first command with the others.
./v repeat -S --series 2 --runs 10 --nmaxs 3 --warmup 1 --fail_percent 10 \
  -t 'cd {T} ; ./v_measured -o hw.c examples/hello_world.v' "$root" "$work/base"
./v repeat -S --series 2 --runs 3 --nmaxs 2 --warmup 1 --fail_percent 10 \
  -t 'cd {T} ; ./v_measured -o v.c cmd/v' "$root" "$work/base"
rm -f v_measured hw.c v.c

# Absolute limits for the optimized compiler that every job of this run uses.
./v repeat -S --max_time 400 --runs 10 --nmaxs 3 './v -o hw.c examples/hello_world.v'
./v repeat -S --max_time 12000 --runs 3 --nmaxs 1 --warmup 1 './v -o v.c cmd/v'
rm -f hw.c v.c
