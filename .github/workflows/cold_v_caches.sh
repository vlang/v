# shellcheck shell=sh
# Source this file to give the following V commands of a step empty caches of their own.
# RUNNER_TEMP belongs to another user in container jobs, and V does not cache tools below such folders.
cold_v_caches=$(mktemp -d "${TMPDIR:-/tmp}/cold-v-caches.XXXXXX")
export VCACHE="$cold_v_caches/vcache" V3CACHE="$cold_v_caches/v3cache"
export VTMP="$cold_v_caches/vtmp" VTOOLS_CACHE_DIR="$cold_v_caches/tools"
mkdir "$VCACHE" "$V3CACHE" "$VTMP" "$VTOOLS_CACHE_DIR"
chmod 700 "$VTOOLS_CACHE_DIR"
