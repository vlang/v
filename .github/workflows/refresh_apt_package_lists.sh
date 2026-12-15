#!/bin/bash
set -euo pipefail

script_dir="$(cd "$(dirname "$0")" && pwd)"
log="$(mktemp)"
trap 'rm -f "$log"' EXIT

try_regional=false
if [ "${1:-}" = --try-regional ]; then
    try_regional=true
    shift
fi
apt_update=(apt-get update -q "$@")
# Some CI containers already run as root.
if command -v sudo >/dev/null 2>&1; then
    apt_update=(sudo LC_ALL=C "${apt_update[@]}")
else
    export LC_ALL=C
fi

# APT already retries individual requests. Switch mirrors before retrying an
# update that still reports a mirror failure.
archive_mirror_failure() {
    awk -v url_pattern="$1" -v include_ignored="${2:-false}" -v include_http="$try_regional" '
        /^Ign:[0-9]+ / && include_ignored == "true" && $0 ~ url_pattern {
            tried[substr($1, 5)] = 1
        }
        /^Err:[0-9]+ / {
            archive = ($0 ~ url_pattern || substr($1, 5) in tried)
            next
        }
        archive && /^[[:space:]]+.*(Could not wait for server fd|Could not connect to|Unable to connect to|Connection failed|[Cc]onnection timed out)/ { failed = 1 }
        archive && include_http == "true" && /^[[:space:]]+(404|408|429|500|502|503|504)([[:space:]]|$)/ { failed = 1 }
        !/^[[:space:]]/ { archive = 0 }
        END { exit !failed }
    ' "$log"
}

fallback_used=false
for attempt in 1 2 3; do
    update=("${apt_update[@]}")
    if "$try_regional" && [ "$attempt" -eq 1 ]; then
        update=(bash "$script_dir/disable_azure_mirror.sh" --try-regional-update "${update[@]}")
    fi
    if "${update[@]}" 2>&1 | tee "$log"; then
        exit 0
    else
        status=${PIPESTATUS[0]}
    fi
    echo "apt-get update failed (attempt $attempt)" >&2
    if "$try_regional" && [ "$attempt" -eq 1 ] &&
       { [ "$status" -eq 124 ] || [ "$status" -eq 137 ]; }; then
        # Retry immediately after the bounded regional attempt.
        continue
    fi
    if [ "$attempt" -lt 3 ]; then
        changed_mirrors=false
        # APT can report the final error under a different mirror for the same request.
        if "$try_regional" &&
           archive_mirror_failure 'https?://[^ /]+[.]ec2[.]archive[.]ubuntu[.]com/ubuntu([ /]|$)' true &&
           bash "$script_dir/disable_azure_mirror.sh" --defer-regional; then
            changed_mirrors=true
        fi
        if ! "$fallback_used" &&
           archive_mirror_failure 'https?://(archive|security)[.]ubuntu[.]com/ubuntu([ /]|$)'; then
            bash "$script_dir/disable_azure_mirror.sh" --fallback
            fallback_used=true
            changed_mirrors=true
        fi
        if ! "$changed_mirrors"; then
            sleep $((attempt * 10))
        fi
    fi
done
exit 1
