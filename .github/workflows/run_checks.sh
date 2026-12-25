# shellcheck shell=bash
# Source this file to run every check of a step, also after one of them failed:
#   check env VFLAGS='-cc gcc' ./v -silent some_test.v
# The step then fails when it ends, and lists the commands that failed.
failed_checks=()
check() {
  local start=$SECONDS status=0
  echo "::group::$*"
  "$@" || status=$?
  echo '::endgroup::'
  if [ "$status" -eq 0 ]; then
    echo "ok   $((SECONDS - start)) s  $*"
  else
    echo "FAIL $((SECONDS - start)) s  exit code $status  $*"
    failed_checks+=("$*")
  fi
}
report_checks() {
  local status=$?
  if [ "${#failed_checks[@]}" -gt 0 ]; then
    printf '::error::Failed check: %s\n' "${failed_checks[@]}"
    exit 1
  fi
  exit "$status"
}
trap report_checks EXIT
