#!/usr/bin/env bash
set -euo pipefail

native_objects="${V3CACHE:?}/v3_thirdparty_objs"
# An attempted restore with no matched key may have left incomplete objects.
if [[ ${NATIVE_OBJECT_CACHE_MATCHED_KEY+x} && -z ${NATIVE_OBJECT_CACHE_MATCHED_KEY:-} ]]; then
  rm -rf -- "$native_objects"
fi
mkdir -p "$native_objects"
object_list_digest() {
  find "$native_objects" -maxdepth 1 -type f -name '*_o_*.o' -print0 | LC_ALL=C sort -z | sha256sum
}

previous=$(object_list_digest)
"$@"
if [ "$previous" != "$(object_list_digest)" ]; then
  echo 'native-objects-changed=true' >> "$GITHUB_OUTPUT"
fi
