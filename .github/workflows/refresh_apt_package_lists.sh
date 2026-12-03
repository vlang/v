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
    apt_update=(sudo "${apt_update[@]}")
fi

# APT already retries the individual requests. Switch mirrors before the
# next update when a canonical archive still reports a transport failure.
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
    if [ "$attempt" -lt 3 ] && [ "$fallback_used" = false ] && awk '
        /^Err:[0-9]+ / {
            ubuntu = ($0 ~ /https?:\/\/(archive|security)\.ubuntu\.com\/ubuntu([ /]|$)/)
            next
        }
        ubuntu && /^[[:space:]]+.*(Could not wait for server fd|Could not connect to|Unable to connect to|Connection failed|[Cc]onnection timed out)/ { failed = 1 }
        !/^[[:space:]]/ { ubuntu = 0 }
        END { exit !failed }
    ' "$log"; then
        bash "$script_dir/disable_azure_mirror.sh" --fallback
        fallback_used=true
        continue
    fi
    if [ "$attempt" -lt 3 ]; then
        sleep $((attempt * 10))
    fi
done
exit 1
