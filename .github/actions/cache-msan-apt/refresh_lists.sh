#!/usr/bin/env bash
set -euo pipefail

refresh_lists() {
  bash .github/workflows/disable_azure_mirror.sh --skip-microsoft-prod &&
    bash .github/workflows/refresh_apt_package_lists.sh --try-regional -o Acquire::Languages=none
}

if [ "${1:-}" = --start ]; then
  directory=$(bash "$(dirname "$0")/background_task.sh" --start bash "$0")
  printf 'directory=%s\n' "$directory" >> "$GITHUB_OUTPUT"
  exit 0
fi

if [ -n "${1:-}" ]; then
  directory=$1
  bash "$(dirname "$0")/background_task.sh" --wait "$directory"
  if [ -s "$directory/status" ]; then
    status=$(cat "$directory/status")
    if [ "$status" = 0 ]; then
      exit 0
    fi
    echo "The early APT refresh failed with status $status. Refreshing during package setup."
  else
    echo 'The early APT refresh was interrupted. Refreshing during package setup.'
  fi
fi

refresh_lists
