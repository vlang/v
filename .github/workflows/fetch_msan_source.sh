#!/usr/bin/env bash
set -euo pipefail

name=$1
checksum=$2
url=$3
output=$4
shift 4

check_archive() {
  printf '%s  %s\n' "$checksum" "$output" | sha256sum -c -
}

cache_dir=${MSAN_SOURCE_CACHE:-}
if [[ -n "$cache_dir" ]]; then
  cached="$cache_dir/$name"
  if [[ -f "$cached" && ! -L "$cached" ]] &&
    cp -- "$cached" "$output" && check_archive >/dev/null 2>&1; then
    echo "Using cached source archive for $name"
    exit 0
  fi
fi

# Bound the whole download, including retries. Callers can supply curl options
# for archives that need a different per-attempt limit.
timeout --kill-after=5s 3m curl --fail --location \
  --retry 3 --retry-all-errors --retry-delay 1 --connect-timeout 15 --max-time 90 \
  "$@" --output "$output" "$url"
check_archive

# Publish only a complete archive. The cache is optional if it cannot be written.
if [[ -n "$cache_dir" && ! -d "$cached" ]] &&
  mkdir -p -- "$cache_dir" && staged=$(mktemp "$cache_dir/$name.XXXXXX"); then
  if ! cp -- "$output" "$staged" || ! mv -f -- "$staged" "$cached"; then
    rm -f -- "$staged" || true
  fi
fi
