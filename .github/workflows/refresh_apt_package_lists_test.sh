#!/bin/bash
set -euo pipefail

script_dir="$(cd "$(dirname "$0")" && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
mkdir -p "$work/bin"
cat >"$work/bin/sudo" <<'MOCK'
#!/bin/bash
echo "sudo $*" >> "$V_CI_APT_ROOT/sudo"
if [ "$1" = LC_ALL=C ]; then
    export LC_ALL=C
    shift
fi
exec "$@"
MOCK
cat >"$work/bin/getent" <<'MOCK'
#!/bin/bash
exit 0
MOCK
cat >"$work/bin/sleep" <<'MOCK'
#!/bin/bash
printf '%s\n' "$*" >> "$V_CI_APT_ROOT/sleeps"
MOCK
cat >"$work/bin/timeout" <<'MOCK'
#!/bin/bash
set -eu
case "$1 $2" in
    '--kill-after=5s 60s')
        printf 'regional timeout\n' >> "$V_CI_APT_ROOT/timeouts"
        export V_CI_TEST_REGIONAL_ATTEMPT=1
        ;;
    '--kill-after=1s 5s') ;;
    *) exit 99 ;;
esac
shift 2
exec "$@"
MOCK
cat >"$work/bin/apt-get" <<'MOCK'
#!/bin/bash
set -euo pipefail
test "$LC_ALL" = C
expected='update -q'
if [ "$V_CI_TEST_MODE" = recover ] || [ "$V_CI_TEST_MODE" = regional ]; then
    expected+=' -o Acquire::Languages=none'
fi
if [ "${V_CI_TEST_REGIONAL_ATTEMPT:-}" = 1 ]; then
    expected+=' -o Acquire::Retries=0 -o Acquire::http::Timeout=15 -o Acquire::https::Timeout=15'
fi
[ "$*" = "$expected" ]
printf 'attempt\n' >> "$V_CI_APT_ROOT/attempts"
case "$V_CI_TEST_MODE" in
    success|regional-no-alternate|regional-direct) exit 0 ;;
esac
if [ "$V_CI_TEST_MODE" = regional ]; then
    if grep -q 'priority:99' "$V_CI_APT_ROOT/apt-mirrors.txt"; then exit 0; fi
    exit 124
fi
case "$V_CI_TEST_MODE" in
    regional-connect|regional-connect-no-alternate|regional-http|regional-http-no-alternate)
        if grep -q 'priority:99' "$V_CI_APT_ROOT/apt-mirrors.txt"; then exit 0; fi
        echo 'Err:2 http://us-west-2.ec2.archive.ubuntu.com/ubuntu noble InRelease'
        if [[ "$V_CI_TEST_MODE" = regional-http* ]]; then
            echo '  503  Service Unavailable [IP: 91.189.92.22 80]'
        else
            echo '  Could not connect to us-west-2.ec2.archive.ubuntu.com:80'
        fi
        exit 100
        ;;
    regional-connect-fallback|regional-http-fallback)
        if grep -q 'priority:99' "$V_CI_APT_ROOT/apt-mirrors.txt" &&
           grep -q 'mirror.umd.edu' "$V_CI_APT_ROOT/apt-mirrors.txt"; then exit 0; fi
        echo 'Ign:2 http://us-west-2.ec2.archive.ubuntu.com/ubuntu noble InRelease'
        echo 'Err:2 http://archive.ubuntu.com/ubuntu noble InRelease'
        if [ "$V_CI_TEST_MODE" = regional-http-fallback ]; then
            echo '  429  Too Many Requests [IP: 91.189.92.22 80]'
        else
            echo '  Connection failed [IP: 91.189.92.22 80]'
        fi
        exit 100
        ;;
    regional-signature)
        echo 'Ign:2 http://us-west-2.ec2.archive.ubuntu.com/ubuntu noble InRelease'
        echo 'Err:2 http://archive.ubuntu.com/ubuntu noble InRelease'
        echo '  The following signatures were invalid'
        exit 100
        ;;
    regional-unrelated|regional-http-unrelated)
        echo 'Ign:2 http://us-west-2.ec2.archive.ubuntu.com/ubuntu noble InRelease'
        echo 'Err:3 https://custom.example/ubuntu noble InRelease'
        if [ "$V_CI_TEST_MODE" = regional-http-unrelated ]; then
            echo '  503  Service Unavailable [IP: 91.189.92.22 80]'
        else
            echo '  Connection failed [IP: 91.189.92.22 80]'
        fi
        exit 100
        ;;
    http-other-lane)
        echo 'Err:2 https://archive.ubuntu.com/ubuntu noble InRelease'
        echo '  404  Not Found [IP: 91.189.92.22 80]'
        exit 100
        ;;
esac
if [ "$V_CI_TEST_MODE" = signature ]; then
    echo 'Err:2 https://archive.ubuntu.com/ubuntu noble InRelease'
    echo '  The following signatures were invalid'
    exit 100
fi
if [ "$V_CI_TEST_MODE" = unrelated ] ||
    { [ "$V_CI_TEST_MODE" = delayed ] && [ "$(wc -l < "$V_CI_APT_ROOT/attempts")" -eq 1 ]; }; then
    echo 'Err:2 https://custom.example/ubuntu noble InRelease'
    echo '  Could not wait for server fd - select (11: Resource temporarily unavailable)'
    exit 100
fi
# The messages of an archive that does not answer.
if [ "$V_CI_TEST_MODE" = connect ]; then
    if grep -q 'mirror.umd.edu' "$V_CI_APT_ROOT/sources.list"; then exit 0; fi
    echo 'Err:5 http://security.ubuntu.com/ubuntu focal-security InRelease'
    echo '  Could not connect to security.ubuntu.com:80 (91.189.92.22), connection timed out'
    echo 'Err:7 http://archive.ubuntu.com/ubuntu focal InRelease'
    echo '  Connection failed [IP: 91.189.92.22 80]'
    exit 100
fi
if grep -q 'mirror.umd.edu' "$V_CI_APT_ROOT/sources.list"; then
    if [ "$V_CI_TEST_MODE" != failure ]; then exit 0; fi
    echo 'Err:2 https://mirror.umd.edu/ubuntu noble InRelease'
else
    echo 'Err:2 https://archive.ubuntu.com/ubuntu noble InRelease'
fi
echo '  Could not wait for server fd - select (11: Resource temporarily unavailable)'
exit 100
MOCK
chmod +x "$work/bin/"*
export PATH="$work/bin:$PATH" V_CI_OS_RELEASE=/dev/null
for mode in success recover connect delayed failure signature unrelated regional regional-no-alternate regional-direct \
    regional-connect regional-connect-fallback regional-connect-no-alternate regional-signature regional-unrelated \
    regional-http regional-http-fallback regional-http-no-alternate regional-http-unrelated http-other-lane; do
    export V_CI_TEST_MODE="$mode" V_CI_APT_ROOT="$work/$mode"
    mkdir -p "$V_CI_APT_ROOT"
    printf '%s\n' 'deb [signed-by=/usr/share/keyrings/ubuntu-archive-keyring.gpg] https://archive.ubuntu.com/ubuntu noble main' > "$V_CI_APT_ROOT/sources.list"
    touch "$V_CI_APT_ROOT/sleeps"
    touch "$V_CI_APT_ROOT/timeouts"
    options=()
    case "$mode" in
        recover) options=(-o Acquire::Languages=none) ;;
        regional) options=(--try-regional -o Acquire::Languages=none) ;;
        regional-*|signature) options=(--try-regional) ;;
    esac
    if [ "${options[0]:-}" = --try-regional ]; then
        printf '%s\n' 'http://us-west-2.ec2.archive.ubuntu.com/ubuntu/ priority:1' \
            > "$V_CI_APT_ROOT/apt-mirrors.txt"
        if [[ "$mode" != *-no-alternate ]]; then
            printf '%s\n' 'https://archive.ubuntu.com/ubuntu/ priority:2' >> "$V_CI_APT_ROOT/apt-mirrors.txt"
        fi
        if [ "$mode" != regional-direct ]; then
            printf '%s\n' 'deb mirror+file:/etc/apt/apt-mirrors.txt noble main' > "$V_CI_APT_ROOT/sources.list"
        fi
    fi
    cp "$V_CI_APT_ROOT/sources.list" "$work/original"
    status=0
    bash "$script_dir/refresh_apt_package_lists.sh" "${options[@]}" >"$work/$mode.log" 2>&1 || status=$?
    expected_status=0
    expected_attempts=3
    case "$mode" in
        success|regional-no-alternate|regional-direct) expected_attempts=1 ;;
        recover|connect|regional|regional-connect|regional-connect-fallback|regional-http|regional-http-fallback)
            expected_attempts=2 ;;
        failure|*signature|*unrelated|regional-connect-no-alternate|regional-http-no-alternate|http-other-lane)
            expected_status=1 ;;
    esac
    test "$status" -eq "$expected_status"
    test "$(wc -l < "$V_CI_APT_ROOT/attempts")" -eq "$expected_attempts"
    case "$mode" in
        delayed) printf '10\n' ;;
        failure) printf '20\n' ;;
        *signature|*unrelated|regional-connect-no-alternate|regional-http-no-alternate|http-other-lane) printf '10\n20\n' ;;
    esac > "$work/expected-sleeps"
    cmp "$work/expected-sleeps" "$V_CI_APT_ROOT/sleeps"
    test "$(grep -c '^sudo LC_ALL=C apt-get update -q' "$V_CI_APT_ROOT/sudo")" -eq "$expected_attempts"
    if [ "$mode" = recover ] || [ "$mode" = connect ] || [ "$mode" = delayed ] || [ "$mode" = failure ]; then
        sed 's@archive.ubuntu.com@mirror.umd.edu@' "$work/original" > "$work/expected"
        cmp "$work/expected" "$V_CI_APT_ROOT/sources.list"
        test "$(grep -Fc 'APT TRANSPORT FALLBACK:' "$work/$mode.log")" -eq 1
        grep -Fq 'APT::Update::Error-Mode "any";' "$V_CI_APT_ROOT/apt.conf.d/80-v-ci-network"
    else
        cmp "$work/original" "$V_CI_APT_ROOT/sources.list"
    fi
    case "$mode" in
        regional|regional-connect|regional-connect-fallback|regional-http|regional-http-fallback)
            grep -Fxq 'http://us-west-2.ec2.archive.ubuntu.com/ubuntu/ priority:99' \
                "$V_CI_APT_ROOT/apt-mirrors.txt"
            test "$(wc -l < "$V_CI_APT_ROOT/timeouts")" -eq 1
            if [[ "$mode" = *-fallback ]]; then
                grep -Fxq 'https://mirror.umd.edu/ubuntu/ priority:2' "$V_CI_APT_ROOT/apt-mirrors.txt"
                awk '
                    /^APT SLOW MIRROR:/ { deferred = 1 }
                    /^APT TRANSPORT FALLBACK:/ { deferred_before_fallback = deferred }
                    END { exit !deferred_before_fallback }
                ' "$work/$mode.log"
            fi
            ;;
        regional-no-alternate|regional-direct|*signature|regional-connect-no-alternate|regional-http-no-alternate|regional-*unrelated)
            grep -Fxq 'http://us-west-2.ec2.archive.ubuntu.com/ubuntu/ priority:1' \
                "$V_CI_APT_ROOT/apt-mirrors.txt"
            if [[ "$mode" = *signature || "$mode" = *unrelated ]]; then
                test "$(wc -l < "$V_CI_APT_ROOT/timeouts")" -eq 1
            else
                test ! -s "$V_CI_APT_ROOT/timeouts"
            fi
            ;;
    esac
    echo "$mode passed"
done

# Replay the Vinix dependency step using the mirror list and transport error from
# the Ubuntu 24.04 runner. The legacy retry keeps hitting the same failed mirrors.
# Exercise the workflow's actual commands, not a separately maintained copy.
export V_CI_APT_ROOT="$work/vinix"
mkdir -p "$V_CI_APT_ROOT"
printf '%s\n' 'https://archive.ubuntu.com/ubuntu/ priority:1' \
    'https://archive.ubuntu.com/ubuntu/ priority:2' \
    'https://security.ubuntu.com/ubuntu/ priority:3' > "$V_CI_APT_ROOT/apt-mirrors.txt"
printf '%s\n' 'deb [signed-by=/usr/share/keyrings/ubuntu-archive-keyring.gpg] mirror+file:/etc/apt/apt-mirrors.txt noble main' \
    > "$V_CI_APT_ROOT/sources.list"
cp "$V_CI_APT_ROOT/sources.list" "$work/vinix.sources"
cat > "$work/bin/apt-get" <<'MOCK'
#!/bin/bash
set -eu
case "$*" in
    'update -q'|'update')
        printf 'update\n' >> "$V_CI_APT_ROOT/attempts"
        if grep -q 'mirror.umd.edu' "$V_CI_APT_ROOT/apt-mirrors.txt"; then
            exit 0
        fi
        echo 'Ign:2 https://archive.ubuntu.com/ubuntu noble InRelease'
        echo 'Err:2 https://security.ubuntu.com/ubuntu noble InRelease'
        echo '  Connection failed [IP: 91.189.90.13 443]'
        echo 'E: Failed to fetch mirror+file:/etc/apt/apt-mirrors.txt/dists/noble/InRelease  Connection failed [IP: 91.189.90.13 443]'
        exit 100
        ;;
    'install build-essential libarchive-dev -y')
        grep -q 'mirror.umd.edu' "$V_CI_APT_ROOT/apt-mirrors.txt"
        printf 'install\n' >> "$V_CI_APT_ROOT/attempts"
        ;;
    *) exit 99 ;;
esac
MOCK
ln -s apt-get "$work/bin/apt"
# The shell contract tests can run before V has been built. Model the retry
# command by executing its argument vector, including retries on failure.
cat > "$work/bin/v" <<'MOCK'
#!/bin/bash
set -eu
[ "$1 $2" = 'retry --' ]
shift 2
for attempt in 1 2 3; do
    "$@" && exit 0
done
exit 1
MOCK
chmod +x "$work/bin/apt-get" "$work/bin/v"
awk '
    /^  inline_vinix_ci:$/ { job = 1; next }
    job && /^  [^ ]/ { exit }
    job && /^      - name: Install dependencies$/ { step = 1; next }
    step && /^      - / { exit }
    step && /^          / { print substr($0, 11) }
' "$script_dir/ci_master.yml" > "$work/vinix-install.sh"
test -s "$work/vinix-install.sh"
(cd "$script_dir/../.." && bash -e "$work/vinix-install.sh") > "$work/vinix.log" 2>&1 || {
    cat "$work/vinix.log" >&2
    exit 1
}
printf 'update\nupdate\ninstall\n' > "$work/expected-attempts"
cmp "$work/expected-attempts" "$V_CI_APT_ROOT/attempts"
cmp "$work/vinix.sources" "$V_CI_APT_ROOT/sources.list"
sed 's@\(archive\|security\).ubuntu.com@mirror.umd.edu@g' <<'MIRRORS' > "$work/expected-mirrors"
https://archive.ubuntu.com/ubuntu/ priority:1
https://archive.ubuntu.com/ubuntu/ priority:2
https://security.ubuntu.com/ubuntu/ priority:3
MIRRORS
cmp "$work/expected-mirrors" "$V_CI_APT_ROOT/apt-mirrors.txt"
grep -Fq 'APT::Update::Error-Mode "any";' "$V_CI_APT_ROOT/apt.conf.d/80-v-ci-network"
test "$(grep -Fc 'APT TRANSPORT FALLBACK:' "$work/vinix.log")" -eq 1
echo 'Vinix dependency transport fallback passed'
