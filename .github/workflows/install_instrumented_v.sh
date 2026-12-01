#!/usr/bin/env bash
# Install the instrumented compiler that another job of this run built and shared.
# usage: install_instrumented_v.sh FOLDER OUTPUT
# It fails, and leaves OUTPUT alone, if FOLDER does not have that compiler, or has one that does
# not match its checksum: the job builds its own compiler then.
set -euo pipefail

folder=$1
output=$2
if [ ! -f "$folder/v" ] || [ ! -f "$folder/v.sha256" ]; then
  echo "There is no shared instrumented compiler in $folder" >&2
  exit 1
fi
(cd "$folder" && sha256sum --check v.sha256)
install -m 755 "$folder/v" "$output"
