#!/usr/bin/env bash
set -euo pipefail

mode=${1:-}
case "$mode" in
  ''|--plan) ;;
  *) echo "usage: $0 [--plan]" >&2; exit 2 ;;
esac

case "${RUNNER_TEMP:-}" in
  /*) ;;
  *) echo 'RUNNER_TEMP must be an absolute path' >&2; exit 1 ;;
esac

recipe_hash() {
  sha256sum ".github/workflows/build_msan_$1.sh" | cut -d ' ' -f 1
}

verify_library() {
  local prefix="$RUNNER_TEMP/v-msan-$1/lib" pc library
  case "$1" in
    sqlite) pc=sqlite3; library=libsqlite3 ;;
    libpq) pc=libpq; library=libpq ;;
    freetype) pc=freetype2; library=libfreetype ;;
  esac
  test -s "$prefix/pkgconfig/$pc.pc" &&
    nm -D "$prefix/$library.so" | grep '__msan_' >/dev/null
}

missing=()
for library in sqlite libpq freetype; do
  prefix="$RUNNER_TEMP/v-msan-$library"
  stamp="$prefix/.recipe.sha256"
  hash=$(recipe_hash "$library")
  if [ -f "$stamp" ] && [ "$(cat "$stamp")" = "$hash" ] && verify_library "$library"; then
    if [ "$mode" != --plan ]; then
      echo "Using cached instrumented $library"
    fi
    continue
  fi
  missing+=("$library")
done

if [ "${#missing[@]}" -eq 0 ]; then
  exit 0
fi

if [ "$mode" = --plan ]; then
  printf '%s=true\n' "${missing[@]}" >> "$GITHUB_OUTPUT"
  exit 0
fi

for library in "${missing[@]}"; do
  rm -rf -- "$RUNNER_TEMP/v-msan-$library"
done
make -j4 -f .github/workflows/build_msan_libraries.mk "${missing[@]}"
for library in "${missing[@]}"; do
  verify_library "$library"
  recipe_hash "$library" > "$RUNNER_TEMP/v-msan-$library/.recipe.sha256"
done
