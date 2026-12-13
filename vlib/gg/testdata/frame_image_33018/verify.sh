#!/usr/bin/env bash
set -euo pipefail

if [[ $# -gt 1 || ( $# -eq 1 && $1 != --memory ) ]]; then
    printf 'Usage: bash %s [--memory]\n' "$0" >&2
    exit 2
fi

here=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
root=$(cd -- "$here/../../../.." && pwd)
if [[ ! -x "$root/v" ]]; then
    printf 'Build the repository compiler first: %s/v is missing.\n' "$root" >&2
    exit 2
fi

launcher=()
if command -v xvfb-run >/dev/null; then
    launcher=(xvfb-run -a -s '-screen 0 1280x1024x24' env LIBGL_ALWAYS_SOFTWARE=1)
elif [[ -z ${DISPLAY:-} ]]; then
    printf 'Install xvfb-run or run with a working X11 DISPLAY.\n' >&2
    exit 2
fi

out=$(mktemp -d "${TMPDIR:-/tmp}/gg-33018.XXXXXX")
printf 'Probe and screenshots: %s\n' "$out"
cd -- "$root"
./v -o "$out/gg_33018" "$here/probe.vv"

"${launcher[@]}" env -u WAYLAND_DISPLAY -u XDG_SESSION_TYPE \
    timeout 15s "$out/gg_33018" "$out" "$@"
"$out/gg_33018" --verify "$out/frame_1.png" "$out/frame_2.png"
