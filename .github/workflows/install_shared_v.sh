#!/usr/bin/env bash
# Install a compiler that another job of this run built and shared as `v` with its `v.sha256`.
# usage: install_shared_v.sh FOLDER OUTPUT
# It fails, and leaves OUTPUT alone, if FOLDER does not have that compiler, or has one that does
# not match its checksum. CI master jobs do not build V instead: they fail.
set -euo pipefail

folder=$1
output=$2
if [ ! -f "$folder/v" ] || [ ! -f "$folder/v.sha256" ]; then
  echo "There is no shared compiler in $folder" >&2
  exit 1
fi
(cd "$folder" && sha256sum --check v.sha256)
install -m 755 "$folder/v" "$output"
