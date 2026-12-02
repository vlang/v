#!/bin/bash
set -euo pipefail

script_dir="$(cd "$(dirname "$0")" && pwd)"
log="$(mktemp)"
trap 'rm -f "$log"' EXIT

# The containers of some jobs run as root and have no sudo.
as_root() {
    if command -v sudo >/dev/null 2>&1; then
        sudo "$@"
    else
        "$@"
    fi
}

# A successful DNS lookup does not imply that the HTTPS archive is reachable.
# Use the existing signed Ubuntu fallback mirror for the last attempt only
# when a canonical archive actually reports a transport failure.
for attempt in 1 2 3; do
    if as_root apt-get update -q "$@" 2>&1 | tee "$log"; then
        exit 0
    fi
    echo "apt-get update failed (attempt $attempt)" >&2
    if [ "$attempt" -eq 2 ] && awk '
        /^Err:[0-9]+ / {
            ubuntu = ($0 ~ /https?:\/\/(archive|security)\.ubuntu\.com\/ubuntu([ /]|$)/)
            next
        }
        ubuntu && /^[[:space:]]+.*(Could not wait for server fd|Could not connect to|Unable to connect to|Connection failed|[Cc]onnection timed out)/ { failed = 1 }
        !/^[[:space:]]/ { ubuntu = 0 }
        END { exit !failed }
    ' "$log"; then
        bash "$script_dir/disable_azure_mirror.sh" --fallback
    fi
    if [ "$attempt" -lt 3 ]; then
        sleep $((attempt * 10))
    fi
done
exit 1
