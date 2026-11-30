#!/bin/bash
set -euo pipefail

script_dir="$(cd "$(dirname "$0")" && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
mkdir -p "$work/bin"
cat >"$work/bin/sudo" <<'MOCK'
#!/bin/bash
exec "$@"
MOCK
cat >"$work/bin/getent" <<'MOCK'
#!/bin/bash
exit 0
MOCK
cat >"$work/bin/sleep" <<'MOCK'
#!/bin/bash
exit 0
MOCK
cat >"$work/bin/apt-get" <<'MOCK'
#!/bin/bash
set -euo pipefail
[ "$*" = 'update -q' ]
printf 'attempt\n' >> "$V_CI_APT_ROOT/attempts"
if [ "$V_CI_TEST_MODE" = success ]; then exit 0; fi
if [ "$V_CI_TEST_MODE" = signature ]; then
    echo 'Err:2 https://archive.ubuntu.com/ubuntu noble InRelease'
    echo '  The following signatures were invalid'
    exit 100
fi
if [ "$V_CI_TEST_MODE" = unrelated ]; then
    echo 'Err:2 https://custom.example/ubuntu noble InRelease'
    echo '  Could not wait for server fd - select (11: Resource temporarily unavailable)'
    exit 100
fi
if grep -q 'mirror.umd.edu' "$V_CI_APT_ROOT/sources.list"; then
    if [ "$V_CI_TEST_MODE" = recover ]; then exit 0; fi
    echo 'Err:2 https://mirror.umd.edu/ubuntu noble InRelease'
else
    echo 'Err:2 https://archive.ubuntu.com/ubuntu noble InRelease'
fi
echo '  Could not wait for server fd - select (11: Resource temporarily unavailable)'
exit 100
MOCK
chmod +x "$work/bin/"*
export PATH="$work/bin:$PATH"
for mode in success recover failure signature unrelated; do
    export V_CI_TEST_MODE="$mode" V_CI_APT_ROOT="$work/$mode"
    mkdir -p "$V_CI_APT_ROOT"
    printf '%s\n' 'deb [signed-by=/usr/share/keyrings/ubuntu-archive-keyring.gpg] https://archive.ubuntu.com/ubuntu noble main' > "$V_CI_APT_ROOT/sources.list"
    cp "$V_CI_APT_ROOT/sources.list" "$work/original"
    status=0
    bash "$script_dir/refresh_apt_package_lists.sh" >"$work/$mode.log" 2>&1 || status=$?
    if [ "$mode" = success ]; then
        test "$status" -eq 0
        test "$(wc -l < "$V_CI_APT_ROOT/attempts")" -eq 1
    elif [ "$mode" = recover ]; then
        test "$status" -eq 0
    else
        test "$status" -eq 1
    fi
    if [ "$mode" != success ]; then
        test "$(wc -l < "$V_CI_APT_ROOT/attempts")" -eq 3
    fi
    if [ "$mode" = recover ] || [ "$mode" = failure ]; then
        sed 's@archive.ubuntu.com@mirror.umd.edu@' "$work/original" > "$work/expected"
        cmp "$work/expected" "$V_CI_APT_ROOT/sources.list"
        grep -Fq 'APT TRANSPORT FALLBACK:' "$work/$mode.log"
        grep -Fq 'APT::Update::Error-Mode "any";' "$V_CI_APT_ROOT/apt.conf.d/80-v-ci-network"
    else
        cmp "$work/original" "$V_CI_APT_ROOT/sources.list"
    fi
    echo "$mode passed"
done
