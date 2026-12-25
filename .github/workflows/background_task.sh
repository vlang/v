#!/bin/sh
# Run a long single-core task next to the later steps of a job, and report it in its own step.
#   background_task.sh start NAME COMMAND [ARGUMENT...]
#   background_task.sh wait NAME    prints the task's output and exits with its status
set -eu

usage() {
  echo 'Usage: background_task.sh start NAME COMMAND [ARGUMENT...] | wait NAME' >&2
  exit 2
}
[ "$#" -ge 2 ] || usage
action=$1
case "$2" in ''|*[!A-Za-z0-9_-]*) usage ;; esac
dir="${RUNNER_TEMP:-${TMPDIR:-/tmp}}/background-task-$2"
shift 2

case "$action" in
  start)
    [ "$#" -ge 1 ] || usage
    # A second task with the same name would mix up the results.
    mkdir "$dir"
    # The step must not keep the task's output open. The status appears only when complete.
    nohup sh -c '
      dir=$1
      shift
      "$@" > "$dir/log" 2>&1
      echo "$?" > "$dir/status.new"
      mv "$dir/status.new" "$dir/status"
    ' background-task "$dir" "$@" < /dev/null > /dev/null 2>&1 &
    echo "$!" > "$dir/pid"
    echo "Started in the background: $*"
    ;;
  wait)
    [ "$#" -eq 0 ] || usage
    pid=$(cat "$dir/pid")
    while [ ! -f "$dir/status" ]; do
      if ! kill -0 "$pid" 2>/dev/null; then
        # It may have finished between the two checks.
        [ ! -f "$dir/status" ] || break
        cat "$dir/log" || :
        echo 'The background task ended without a status' >&2
        exit 1
      fi
      sleep 1
    done
    cat "$dir/log"
    exit "$(cat "$dir/status")"
    ;;
  *) usage ;;
esac
