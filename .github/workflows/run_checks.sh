# shellcheck shell=bash
# Source this file to run every check of a step, also after one of them failed:
#   check env VFLAGS='-cc gcc' ./v -silent some_test.v
# The step then fails when it ends, and lists the commands that failed.
# With RUN_CHECKS_JOBS above 1, that many checks run at once, and their output is printed
# in the order of the script. `wait_checks` waits for the checks before it, and
# `RUN_CHECKS_JOBS=1 check ...` runs one check in the foreground.
failed_checks=()
background_checks=()
printed_checks=0
checks_directory=
run_check() {
  local start=$SECONDS status=0
  echo "::group::$*"
  "$@" || status=$?
  echo '::endgroup::'
  if [ "$status" -eq 0 ]; then
    echo "ok   $((SECONDS - start)) s  $*"
  else
    echo "FAIL $((SECONDS - start)) s  exit code $status  $*"
  fi
  return "$status"
}
check() {
  if [ "${RUN_CHECKS_JOBS:-1}" -le 1 ]; then
    run_check "$@" || failed_checks+=("$*")
    return 0
  fi
  if [ -z "$checks_directory" ]; then
    checks_directory=$(mktemp -d "${RUNNER_TEMP:-${TMPDIR:-/tmp}}/checks.XXXXXX")
  fi
  while [ "$(jobs -rp | wc -l)" -ge "$RUN_CHECKS_JOBS" ]; do
    sleep 0.1
  done
  print_finished_checks
  local result="$checks_directory/${#background_checks[@]}"
  background_checks+=("$*")
  {
    status=0
    run_check "$@" > "$result.log" 2>&1 < /dev/null || status=$?
    echo "$status" > "$result.status.tmp"
    mv "$result.status.tmp" "$result.status"
  } &
}
print_finished_checks() {
  local result
  while [ "$printed_checks" -lt "${#background_checks[@]}" ]; do
    result="$checks_directory/$printed_checks"
    [ -f "$result.status" ] || return 0
    cat "$result.log"
    if [ "$(cat "$result.status")" != 0 ]; then
      failed_checks+=("${background_checks[$printed_checks]}")
    fi
    printed_checks=$((printed_checks + 1))
  done
}
wait_checks() {
  wait
  print_finished_checks
  # A check that was killed leaves no status, and it has not passed.
  while [ "$printed_checks" -lt "${#background_checks[@]}" ]; do
    echo "FAIL no result  ${background_checks[$printed_checks]}"
    failed_checks+=("${background_checks[$printed_checks]}")
    printed_checks=$((printed_checks + 1))
    print_finished_checks
  done
}
report_checks() {
  local status=$?
  wait_checks
  if [ -n "$checks_directory" ]; then
    rm -rf "$checks_directory"
  fi
  if [ "${#failed_checks[@]}" -gt 0 ]; then
    printf '::error::Failed check: %s\n' "${failed_checks[@]}"
    exit 1
  fi
  exit "$status"
}
trap report_checks EXIT
