#!/usr/bin/env bash
set -euo pipefail

case "$1" in
  --start)
    shift
    directory=$(mktemp -d "$RUNNER_TEMP/msan-apt-task.XXXXXX")
    # The background task inherits the lock before the launching step exits.
    exec 9>"$directory/lock"
    flock 9
    : > "$directory/log"
    (
      status=0
      "$@" || status=$?
      printf '%s\n' "$status" > "$directory/status"
    ) </dev/null >"$directory/log" 2>&1 &
    printf '%s\n' "$directory"
    ;;
  --wait)
    flock "$2/lock" true
    cat "$2/log"
    ;;
  *) exit 2 ;;
esac
