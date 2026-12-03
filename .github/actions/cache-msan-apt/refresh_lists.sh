#!/usr/bin/env bash
set -euo pipefail

refresh_lists() {
  bash .github/workflows/disable_azure_mirror.sh --skip-microsoft-prod &&
    bash .github/workflows/refresh_apt_package_lists.sh --try-regional -o Acquire::Languages=none
}

if [ "${1:-}" = --start ]; then
  directory=$(mktemp -d "$RUNNER_TEMP/msan-apt-refresh.XXXXXX")
  # Take the lock before this step exits. The background refresh inherits it.
  exec 9>"$directory/lock"
  flock 9
  : > "$directory/log"
  printf 'directory=%s\n' "$directory" >> "$GITHUB_OUTPUT"
  (
    status=0
    refresh_lists || status=$?
    printf '%s\n' "$status" > "$directory/status"
  ) </dev/null >"$directory/log" 2>&1 &
  exit 0
fi

if [ -n "${1:-}" ]; then
  directory=$1
  flock "$directory/lock" true
  cat "$directory/log"
  if [ -s "$directory/status" ]; then
    exit "$(cat "$directory/status")"
  fi
  echo 'The early APT refresh was interrupted. Refreshing during package setup.'
fi

refresh_lists
