#!/usr/bin/env bash
set -euo pipefail

check_archive() {
  [[ -f "$2" && ! -L "$2" ]] &&
    printf '%s  %s\n' "$1" "$2" | sha256sum -c -
}

download_archive() {
  local checksum=$1 output=$2 url=$3 alternate= retry_url attempt offset status speed_limit
  shift 3
  if [[ "${1:-}" = --fallback-url ]]; then
    alternate=${2:?Missing fallback URL}
    shift 2
  fi
  # Start from scratch if the output contains a rejected cache entry.
  : > "$output"
  for attempt in 1 2 3 4; do
    retry_url=$alternate
    offset=0
    if [[ -s "$output" ]]; then
      offset=-
    fi
    speed_limit=1
    # Give an alternate mirror an earlier chance when the primary trickles.
    if [[ "$attempt" = 1 && -n "$alternate" ]]; then
      speed_limit=16384
    fi
    # A new curl process computes the resume offset from the bytes already on disk.
    if curl -q --fail --location --connect-timeout 15 --max-time 90 \
      --speed-limit "$speed_limit" --speed-time 15 \
      "$@" --continue-at "$offset" --output "$output" "$url"; then
      if check_archive "$checksum" "$output"; then
        return 0
      fi
      status=1
      if [[ "$offset" = 0 && -z "$alternate" ]]; then
        return "$status"
      fi
      : > "$output"
      if [[ "$offset" != 0 ]]; then
        # Retry the same mirror without bytes from the failed resume.
        retry_url=
      fi
    else
      status=$?
      # An interrupted response may have already written the complete archive.
      if [[ -s "$output" ]] && check_archive "$checksum" "$output" >/dev/null 2>&1; then
        echo "Source archive checksum matches after curl exited with status $status"
        return 0
      fi
      if [[ "$status" -eq 33 ]]; then
        # Retry from scratch on the mirror that rejected the resume offset.
        : > "$output"
        retry_url=
      fi
    fi
    if [[ "$attempt" -lt 4 ]]; then
      if [[ -n "$retry_url" ]]; then
        alternate=$url
        url=$retry_url
        echo "Retrying source archive from $url"
      fi
      sleep 1
    fi
  done
  return "$status"
}

if [[ "$1" = --check ]]; then
  check_archive "$2" "$3"
  exit
fi

if [[ "$1" = --download ]]; then
  shift
  download_archive "$@"
  exit
fi

name=$1
checksum=$2
url=$3
output=$4
shift 4

cache_dir=${MSAN_SOURCE_CACHE:-}
if [[ -n "$cache_dir" ]]; then
  cached="$cache_dir/$name"
  if [[ -f "$cached" && ! -L "$cached" ]] &&
    cp -- "$cached" "$output" && check_archive "$checksum" "$output" >/dev/null 2>&1; then
    echo "Using cached source archive for $name"
    exit 0
  fi
fi

# Bound all attempts and verify the full archive before exposing it to the build.
timeout --kill-after=5s 3m bash "$0" --download \
  "$checksum" "$output" "$url" "$@"

# Publish only a complete archive. The cache is optional if it cannot be written.
if [[ -n "$cache_dir" && ! -d "$cached" ]] &&
  mkdir -p -- "$cache_dir" && staged=$(mktemp "$cache_dir/$name.XXXXXX"); then
  if ! cp -- "$output" "$staged" || ! mv -f -- "$staged" "$cached"; then
    rm -f -- "$staged" || true
  fi
fi
