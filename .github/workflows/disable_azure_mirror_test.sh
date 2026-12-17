#!/bin/bash
set -euo pipefail

repo_root="$(cd "$(dirname "$0")/../.." && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
mkdir -p "$work/bin" "$work/apt/sources.list.d"

# Exercise the real script without sudo privileges or system apt changes.
cat >"$work/bin/sudo" <<'EOF'
#!/bin/bash
set -euo pipefail
if [ "${V_CI_TEST_FAIL_COMMAND:-}" = "$1" ]; then
    exit 42
fi
exec "$@"
EOF
chmod +x "$work/bin/sudo"
# DNS behavior is deterministic and never depends on the test runner's network.
cat >"$work/bin/getent" <<'EOF'
#!/bin/bash
set -euo pipefail
[ "$#" -eq 2 ] && [ "$1" = ahosts ] || exit 99
printf '%s\n' "$2" >>"$V_CI_TEST_DNS_LOG"
if [ -n "${V_CI_TEST_DNS_SYNC:-}" ] && [ "$2" != mirror.umd.edu ]; then
    touch "$V_CI_TEST_DNS_SYNC/$2"
    for _ in {1..200}; do
        if [ -f "$V_CI_TEST_DNS_SYNC/archive.ubuntu.com" ] &&
           [ -f "$V_CI_TEST_DNS_SYNC/security.ubuntu.com" ]; then
            break
        fi
        sleep .01
    done
    [ -f "$V_CI_TEST_DNS_SYNC/archive.ubuntu.com" ] &&
        [ -f "$V_CI_TEST_DNS_SYNC/security.ubuntu.com" ] || exit 1
fi
case " ${V_CI_TEST_DNS_FAILURES:-} " in
    *" $2 "*) exit 2 ;;
esac
EOF
cat >"$work/bin/timeout" <<'EOF'
#!/bin/bash
set -euo pipefail
if [ "$1" = --kill-after=5s ] && [ "$2" = "${V_CI_TEST_REGIONAL_TIMEOUT:-60s}" ]; then
    shift 2
    exec "$@"
fi
[ "$#" -eq 5 ] && [ "$1" = --kill-after=1s ] && [ "$2" = 5s ] || exit 99
[ "$3" = getent ] && [ "$4" = ahosts ] || exit 99
if [ "${V_CI_TEST_DNS_TIMEOUT:-}" = "$5" ]; then
    printf 'timeout:%s\n' "$5" >>"$V_CI_TEST_DNS_LOG"
    exit 124
fi
shift 2
exec "$@"
EOF
chmod +x "$work/bin/getent" "$work/bin/timeout"
export PATH="$work/bin:$PATH"
export V_CI_TEST_DNS_LOG="$work/dns.log"
unset V_CI_TEST_DNS_FAILURES V_CI_TEST_DNS_TIMEOUT

cat >"$work/apt/apt-mirrors.txt" <<'EOF'
http://azure.archive.ubuntu.com/ubuntu/ priority:1
https://azure.archive.ubuntu.com/ubuntu/ priority:2
http://security.ubuntu.com/ubuntu/ priority:3
https://custom.example/ubuntu/ priority:4
EOF
cat >"$work/apt/sources.list" <<'EOF'
deb [signed-by=/usr/share/keyrings/ubuntu-archive-keyring.gpg] http://archive.ubuntu.com/ubuntu noble main
EOF
cat >"$work/apt/sources.list.d/ubuntu.sources" <<'EOF'
Types: deb
URIs: http://azure.archive.ubuntu.com/ubuntu/ http://security.ubuntu.com/ubuntu/
Suites: noble noble-updates noble-security
Components: main universe
Signed-By: /usr/share/keyrings/ubuntu-archive-keyring.gpg

Types: deb
URIs: mirror+file:/etc/apt/apt-mirrors.txt
Suites: noble-backports
Components: main
EOF
cat >"$work/apt/sources.list.d/custom.list" <<'EOF'
deb https://custom.example/ubuntu noble main
deb http://archive.ubuntu.com.example/ubuntu noble main
deb https://security.ubuntu.com.example/ubuntu noble main
EOF
cp "$work/apt/sources.list.d/custom.list" "$work/custom.expected"
printf '%s\n' 'deb https://packages.microsoft.com/repos/azure-cli noble main' \
    >"$work/apt/sources.list.d/azure-cli.list"
printf '%s\n' 'URIs: https://packages.microsoft.com/repos/azure-cli' \
    >"$work/apt/sources.list.d/azure-cli.sources"
cat >"$work/microsoft.expected" <<'EOF'
# Microsoft product packages
deb [arch=amd64,arm64,armhf signed-by=/usr/share/keyrings/microsoft-prod.gpg] https://packages.microsoft.com/ubuntu/24.04/prod noble main
EOF
cp "$work/microsoft.expected" "$work/apt/sources.list.d/microsoft-prod.list"

mkdir "$work/dns-ready"
V_CI_APT_ROOT="$work/apt" V_CI_TEST_DNS_SYNC="$work/dns-ready" \
    bash "$repo_root/.github/workflows/disable_azure_mirror.sh" >"$work/setup.log"

cat >"$work/mirrors.expected" <<'EOF'
https://archive.ubuntu.com/ubuntu/ priority:1
https://archive.ubuntu.com/ubuntu/ priority:2
https://security.ubuntu.com/ubuntu/ priority:3
https://custom.example/ubuntu/ priority:4
EOF
cmp "$work/mirrors.expected" "$work/apt/apt-mirrors.txt"
grep -Fxq 'deb [signed-by=/usr/share/keyrings/ubuntu-archive-keyring.gpg] https://archive.ubuntu.com/ubuntu noble main' \
    "$work/apt/sources.list"
grep -Fxq 'URIs: https://archive.ubuntu.com/ubuntu/ https://security.ubuntu.com/ubuntu/' \
    "$work/apt/sources.list.d/ubuntu.sources"
grep -Fxq 'Suites: noble noble-updates noble-security' "$work/apt/sources.list.d/ubuntu.sources"
grep -Fxq 'Components: main universe' "$work/apt/sources.list.d/ubuntu.sources"
grep -Fxq 'Signed-By: /usr/share/keyrings/ubuntu-archive-keyring.gpg' \
    "$work/apt/sources.list.d/ubuntu.sources"
grep -Fxq 'URIs: mirror+file:/etc/apt/apt-mirrors.txt' "$work/apt/sources.list.d/ubuntu.sources"
cmp "$work/custom.expected" "$work/apt/sources.list.d/custom.list"
test ! -e "$work/apt/sources.list.d/azure-cli.list"
test ! -e "$work/apt/sources.list.d/azure-cli.sources"
test -f "$work/apt/sources.list.d/azure-cli.list.disabled"
test -f "$work/apt/sources.list.d/azure-cli.sources.disabled"
cmp "$work/microsoft.expected" "$work/apt/sources.list.d/microsoft-prod.list"

# MSan skips the dedicated feed. Keep Ubuntu and sources that combine other feeds.
for scenario in dedicated mixed; do
    root="$work/microsoft-$scenario"
    cp -R "$work/apt" "$root"
    microsoft="$root/sources.list.d/microsoft-prod.list"
    if [ "$scenario" = mixed ]; then
        printf '%s\n' 'deb https://archive.ubuntu.com/ubuntu noble main' >>"$microsoft"
    fi
    cp "$microsoft" "$root.expected"
    V_CI_APT_ROOT="$root" bash "$repo_root/.github/workflows/disable_azure_mirror.sh" \
        --skip-microsoft-prod >"$root.log"
    cmp "$work/apt/sources.list.d/ubuntu.sources" "$root/sources.list.d/ubuntu.sources"
    if [ "$scenario" = dedicated ]; then
        test ! -e "$microsoft"
        cmp "$root.expected" "$microsoft.disabled"
    else
        cmp "$root.expected" "$microsoft"
        test ! -e "$microsoft.disabled"
    fi
done

apt-config -c "$work/apt/apt.conf.d/80-v-ci-network" dump >"$work/config.dump"
grep -Fxq 'Acquire::Retries "3";' "$work/config.dump"
grep -Fxq 'Acquire::http::Timeout "30";' "$work/config.dump"
grep -Fxq 'Acquire::https::Timeout "30";' "$work/config.dump"
grep -Fxq 'APT::Update::Error-Mode "any";' "$work/config.dump"

# An image without Ubuntu archive sources (ubuntu-26.04 20261207 shipped an empty
# ubuntu.sources) gets the usual deb822 sources back; other distributions do not.
printf '%s\n' 'ID=ubuntu' 'VERSION_CODENAME=resolute' >"$work/os-release-ubuntu"
printf '%s\n' 'ID=debian' 'VERSION_CODENAME=trixie' >"$work/os-release-debian"
cat >"$work/restored.expected" <<'EOF'
Types: deb
URIs: mirror+file:/etc/apt/apt-mirrors.txt
Suites: resolute resolute-updates resolute-backports
Components: main universe restricted multiverse
Signed-By: /usr/share/keyrings/ubuntu-archive-keyring.gpg

Types: deb
URIs: mirror+file:/etc/apt/apt-mirrors.txt
Suites: resolute-security
Components: main universe restricted multiverse
Signed-By: /usr/share/keyrings/ubuntu-archive-keyring.gpg
EOF
for distro in ubuntu debian; do
    root="$work/empty-sources-$distro"
    mkdir -p "$root/sources.list.d"
    printf '%s\n' 'https://archive.ubuntu.com/ubuntu/ priority:1' >"$root/apt-mirrors.txt"
    printf '%s\n' '# Ubuntu sources have moved to ubuntu.sources' >"$root/sources.list"
    : >"$root/sources.list.d/ubuntu.sources"
    V_CI_APT_ROOT="$root" V_CI_OS_RELEASE="$work/os-release-$distro" \
        bash "$repo_root/.github/workflows/disable_azure_mirror.sh" >"$root.log"
    if [ "$distro" = ubuntu ]; then
        cmp "$work/restored.expected" "$root/sources.list.d/ubuntu.sources"
        grep -Fxq "RESTORE APT SOURCE: $root/sources.list.d/ubuntu.sources" "$root.log"
        # A second run keeps the restored sources.
        V_CI_APT_ROOT="$root" V_CI_OS_RELEASE="$work/os-release-$distro" \
            bash "$repo_root/.github/workflows/disable_azure_mirror.sh" >"$root.again.log"
        cmp "$work/restored.expected" "$root/sources.list.d/ubuntu.sources"
        if grep -q 'RESTORE APT SOURCE' "$root.again.log"; then exit 1; fi
    else
        test ! -s "$root/sources.list.d/ubuntu.sources"
    fi
done

# Callers may run the helper again after the cache action has configured apt.
cp -R "$work/apt" "$work/once"
V_CI_APT_ROOT="$work/apt" bash "$repo_root/.github/workflows/disable_azure_mirror.sh" >"$work/again.log"
diff -ru "$work/once" "$work/apt"

# Either canonical hostname failing (including a bounded timeout) switches only
# Ubuntu URLs. Suites, components, signing keys and custom repositories stay put.
for scenario in archive security both timeout; do
    failures=
    timed_out=
    case "$scenario" in
        archive) failures=archive.ubuntu.com ;;
        security) failures=security.ubuntu.com ;;
        both) failures='archive.ubuntu.com security.ubuntu.com' ;;
        timeout) timed_out=archive.ubuntu.com ;;
    esac
    root="$work/fallback-$scenario"
    cp -R "$work/apt" "$root"
    cp -R "$root" "$root.expected"
    for source in "$root.expected/apt-mirrors.txt" "$root.expected/sources.list" \
        "$root.expected"/sources.list.d/*.list "$root.expected"/sources.list.d/*.sources; do
        [ -f "$source" ] || continue
        sed -i -E 's@https?://(archive|security)\.ubuntu\.com/@https://mirror.umd.edu/@g' "$source"
    done
    V_CI_APT_ROOT="$root" V_CI_TEST_DNS_FAILURES="$failures" V_CI_TEST_DNS_TIMEOUT="$timed_out" \
        bash "$repo_root/.github/workflows/disable_azure_mirror.sh" >"$root.log" 2>&1
    diff -ru "$root.expected" "$root"
    grep -Fxq 'APT DNS FALLBACK: https://mirror.umd.edu/ubuntu/' "$root.log"
    if [ "$scenario" = timeout ]; then
        grep -Fxq 'APT DNS FAILED: archive.ubuntu.com (status 124)' "$root.log"
    fi
    # The fallback configuration is idempotent and does not probe absent sources.
    : >"$V_CI_TEST_DNS_LOG"
    V_CI_APT_ROOT="$root" V_CI_TEST_DNS_FAILURES='archive.ubuntu.com security.ubuntu.com mirror.umd.edu' \
        bash "$repo_root/.github/workflows/disable_azure_mirror.sh" >"$root.again.log"
    diff -ru "$root.expected" "$root"
    test ! -s "$V_CI_TEST_DNS_LOG"
done

# A transport failure already selects the fallback mirror.
cp -R "$work/apt" "$work/transport"
: >"$V_CI_TEST_DNS_LOG"
V_CI_APT_ROOT="$work/transport" \
    bash "$repo_root/.github/workflows/disable_azure_mirror.sh" --fallback >"$work/transport.log"
grep -Fxq 'APT TRANSPORT FALLBACK: https://mirror.umd.edu/ubuntu/' "$work/transport.log"
printf '%s\n' mirror.umd.edu | cmp - "$V_CI_TEST_DNS_LOG"

# No reachable mirror must fail before modifying the existing configuration.
cp -R "$work/apt" "$work/all-dns-fail"
if V_CI_APT_ROOT="$work/all-dns-fail" \
    V_CI_TEST_DNS_FAILURES='archive.ubuntu.com security.ubuntu.com mirror.umd.edu' \
    bash "$repo_root/.github/workflows/disable_azure_mirror.sh" >"$work/all-dns-fail.log" 2>&1; then
    echo 'apt setup hid a complete DNS outage' >&2
    exit 1
fi
diff -ru "$work/apt" "$work/all-dns-fail"
grep -Fxq 'APT DNS FAILED: mirror.umd.edu (status 2)' "$work/all-dns-fail.log"

# Minimal images may omit either legacy file and the sources directory entirely.
mkdir "$work/empty"
: >"$V_CI_TEST_DNS_LOG"
V_CI_APT_ROOT="$work/empty" bash "$repo_root/.github/workflows/disable_azure_mirror.sh" >"$work/empty.log"
test -f "$work/empty/apt.conf.d/80-v-ci-network"
test ! -s "$V_CI_TEST_DNS_LOG"

# Commented Ubuntu examples and hostname lookalikes must not trigger DNS probes.
mkdir "$work/custom-only"
cp "$work/custom.expected" "$work/custom-only/sources.list"
printf '%s\n' '# deb http://archive.ubuntu.com/ubuntu noble main' >>"$work/custom-only/sources.list"
V_CI_APT_ROOT="$work/custom-only" \
    V_CI_TEST_DNS_FAILURES='archive.ubuntu.com security.ubuntu.com mirror.umd.edu' \
    bash "$repo_root/.github/workflows/disable_azure_mirror.sh" >"$work/custom-only.log"
test ! -s "$V_CI_TEST_DNS_LOG"

# Ubuntu's minimal containers run as root and do not ship sudo. Exercise that
# branch with an isolated PATH and writable fixtures, without host privileges.
mkdir "$work/no-sudo-bin" "$work/root-container"
for command in awk sed cat mkdir tee; do
    ln -s "$(command -v "$command")" "$work/no-sudo-bin/$command"
done
cp "$work/bin/getent" "$work/bin/timeout" "$work/no-sudo-bin/"
cat >"$work/no-sudo-bin/id" <<'EOF'
#!/bin/bash
printf '0\n'
EOF
chmod +x "$work/no-sudo-bin/id"
# Exercise the actual focal dependency step without sudo. Preserve the archive
# signing key, suites, components and unrelated NodeSource entry in both paths.
cat >"$work/root-container/sources.list" <<'EOF_SOURCES'
deb [signed-by=/usr/share/keyrings/ubuntu-archive-keyring.gpg] http://archive.ubuntu.com/ubuntu focal main universe
deb http://archive.ubuntu.com/ubuntu focal-updates main
deb http://security.ubuntu.com/ubuntu focal-security main
deb https://deb.nodesource.com/node_14.x focal main
EOF_SOURCES
sed -E 's@http://(archive|security)\.ubuntu\.com/@https://\1.ubuntu.com/@g' \
    "$work/root-container/sources.list" >"$work/root-container.expected"
sed -E 's@https://(archive|security)\.ubuntu\.com/@https://mirror.umd.edu/@g' \
    "$work/root-container.expected" >"$work/root-fallback.expected"
for command in dirname mktemp rm grep; do
    ln -s "$(command -v "$command")" "$work/no-sudo-bin/$command"
done
ln -s "$BASH" "$work/no-sudo-bin/bash"
cat >"$work/no-sudo-bin/sleep" <<'MOCK'
#!/bin/bash
exit 0
MOCK
cat >"$work/no-sudo-bin/apt-get" <<'MOCK'
#!/bin/bash
set -eu
case "$*" in
    update|'update -q')
        printf 'update\n' >>"$V_CI_APT_ROOT/commands"
        if grep -Eq 'http://(archive|security)\.ubuntu\.com/' "$V_CI_APT_ROOT/sources.list"; then
            exit 100
        fi
        test -f "$V_CI_APT_ROOT/apt.conf.d/80-v-ci-network"
        if [ "$V_CI_TEST_ROOT_MODE" != success ] && ! grep -q 'mirror.umd.edu' "$V_CI_APT_ROOT/sources.list"; then
            echo 'Err:5 https://security.ubuntu.com/ubuntu focal-security InRelease'
            echo '  Could not connect to security.ubuntu.com:443, connection timed out'
            exit 100
        fi
        if [ "$V_CI_TEST_ROOT_MODE" = failure ]; then
            echo 'Err:5 https://mirror.umd.edu/ubuntu focal-security InRelease'
            echo '  Connection failed'
            exit 100
        fi
        printf 'updated\n' >>"$V_CI_APT_ROOT/commands"
        ;;
    'install -y libsqlite3-dev pkgconf xz-utils linux-libc-dev')
        grep -Fxq updated "$V_CI_APT_ROOT/commands"
        printf 'install\n' >>"$V_CI_APT_ROOT/commands"
        ;;
    *) exit 99 ;;
esac
MOCK
chmod +x "$work/no-sudo-bin/apt-get" "$work/no-sudo-bin/sleep"
awk '
    /^  docker-ubuntu-musl:$/ { job = 1; next }
    job && /^  [^ ]/ { exit }
    job && /^      - name: Add dependencies$/ { step = 1; next }
    step && /^      - name:/ { exit }
    step && /^        run: [^|]/ { print substr($0, 14); exit }
    step && /^          / { print substr($0, 11) }
' "$repo_root/.github/workflows/docker_ci.yml" >"$work/root-container-step.sh"
test -s "$work/root-container-step.sh"
for mode in success recover failure; do
    root="$work/root-$mode"
    mkdir "$root"
    cp "$work/root-container/sources.list" "$root/sources.list"
    status=0
    (
        cd "$repo_root"
        V_CI_APT_ROOT="$root" V_CI_TEST_ROOT_MODE="$mode" PATH="$work/no-sudo-bin" \
            "$BASH" -e "$work/root-container-step.sh"
    ) >"$root.log" 2>&1 || status=$?
    if [ "$mode" = success ]; then
        test "$status" -eq 0
        cmp "$work/root-container.expected" "$root/sources.list"
        printf 'update\nupdated\ninstall\n' >"$root.expected"
    else
        cmp "$work/root-fallback.expected" "$root/sources.list"
        grep -Fq 'APT TRANSPORT FALLBACK:' "$root.log"
        if [ "$mode" = recover ]; then
            test "$status" -eq 0
            printf 'update\nupdate\nupdated\ninstall\n' >"$root.expected"
        else
            test "$status" -ne 0
            printf 'update\nupdate\nupdate\n' >"$root.expected"
        fi
    fi
    cmp "$root.expected" "$root/commands"
    grep -Fq 'APT::Update::Error-Mode "any";' "$root/apt.conf.d/80-v-ci-network"
    echo "root focal $mode passed"
done
cat >"$work/no-sudo-bin/id" <<'EOF'
#!/bin/bash
printf '1000\n'
EOF
if V_CI_APT_ROOT="$work/root-container" PATH="$work/no-sudo-bin" \
    "$BASH" "$repo_root/.github/workflows/disable_azure_mirror.sh" >"$work/no-privileges.log" 2>&1; then
    echo 'apt setup accepted a non-root environment without sudo' >&2
    exit 1
fi
grep -Fxq 'APT setup requires sudo or a root container' "$work/no-privileges.log"

# A failed source rewrite or config write must stop the prerequisite step.
for command in sed tee; do
    mkdir "$work/fail-$command"
    cp "$work/apt/sources.list" "$work/fail-$command/sources.list"
    if V_CI_APT_ROOT="$work/fail-$command" V_CI_TEST_FAIL_COMMAND="$command" \
        bash "$repo_root/.github/workflows/disable_azure_mirror.sh" >"$work/fail-$command.log" 2>&1; then
        echo "apt setup hid a failed $command" >&2
        exit 1
    else
        status=$?
        test "$status" -eq 42
    fi
done

# A regional mirror of the runner's cloud that is much slower than the archive comes last;
# a fast one, or one that is about as slow as the archive, keeps its place.
cat >"$work/bin/curl" <<'EOF'
#!/bin/bash
set -euo pipefail
url=${!#}
case " $* " in
    *' --connect-timeout 3 --speed-limit 1 --speed-time 3 --max-time 8 --range 0-524287 -w %{stderr}%{http_code} %{time_starttransfer} %{time_total} '*) ;;
    *) exit 99 ;;
esac
printf '%s\n' "$url" >>"$V_CI_TEST_CURL_LOG"
case "$url" in
    *ec2.archive.ubuntu.com*) speed=$V_CI_TEST_REGIONAL_SPEED ;;
    *) speed=$V_CI_TEST_ARCHIVE_SPEED ;;
esac
code=206
size=524288
status=0
case "$speed" in
    timeout) printf '000 0 3 ' >&2; exit 28 ;;
    stalled) size=4096; speed=4096000; status=28 ;;
    short) size=4096; speed=4096000 ;;
    full-*)
        code=200
        status=23
        speed=${speed#full-}
        ;;
esac
head -c "$size" /dev/zero
LC_ALL=C awk -v code="$code" -v size="$size" -v speed="$speed" \
    'BEGIN { printf "%s 0.2 %.9f ", code, 0.2 + size / speed }' >&2
exit "$status"
EOF
chmod +x "$work/bin/curl"
printf 'NAME="Ubuntu"\nVERSION_CODENAME=noble\n' >"$work/os-release"
for scenario in slow dead stalled-regional stalled-archive short-archive fast threshold both-slow full-regional full-archive; do
    probe_archive=true
    case "$scenario" in
        slow) regional=100000 archive=5000000 demoted=true ;;
        dead) regional=timeout archive=5000000 demoted=true ;;
        stalled-regional) regional=stalled archive=5000000 demoted=true ;;
        stalled-archive) regional=100000 archive=stalled demoted=false ;;
        short-archive) regional=100000 archive=short demoted=false ;;
        fast) regional=40000000 archive=timeout demoted=false probe_archive=false ;;
        threshold) regional=1000000 archive=5000000 demoted=false probe_archive=false ;;
        both-slow) regional=100000 archive=300000 demoted=false ;;
        full-regional) regional=full-5000000 archive=timeout demoted=false probe_archive=false ;;
        full-archive) regional=100000 archive=full-5000000 demoted=true ;;
    esac
    root="$work/regional-$scenario"
    mkdir "$root"
    printf 'http://us-west-2.ec2.archive.ubuntu.com/ubuntu/\tpriority:1\nhttps://archive.ubuntu.com/ubuntu/\tpriority:2\nhttps://security.ubuntu.com/ubuntu/\tpriority:3\n' \
        >"$root/apt-mirrors.txt"
    cp "$root/apt-mirrors.txt" "$root.expected"
    if "$demoted"; then
        sed -i 's@^\(http://us-west-2[^\t]*\t\)priority:1$@\1priority:99@' "$root.expected"
    fi
    : >"$work/curl.log"
    V_CI_APT_ROOT="$root" V_CI_OS_RELEASE="$work/os-release" V_CI_TEST_CURL_LOG="$work/curl.log" \
        V_CI_TEST_REGIONAL_SPEED="$regional" V_CI_TEST_ARCHIVE_SPEED="$archive" \
        bash "$repo_root/.github/workflows/disable_azure_mirror.sh" >"$root.log"
    cmp "$root.expected" "$root/apt-mirrors.txt"
    {
        regional_url=http://us-west-2.ec2.archive.ubuntu.com/ubuntu/dists/noble/main/binary-amd64/Packages.gz
        archive_url=https://archive.ubuntu.com/ubuntu/dists/noble/main/binary-amd64/Packages.gz
        printf '%s\n' "$regional_url"
        if "$probe_archive"; then
            printf '%s\n' "$archive_url"
        fi
    } >"$work/curl.expected"
    cmp "$work/curl.expected" "$work/curl.log"
    if "$demoted"; then
        grep -Fxq 'APT SLOW MIRROR: http://us-west-2.ec2.archive.ubuntu.com/ubuntu/ comes last' "$root.log"
    else
        ! grep -q 'APT SLOW MIRROR' "$root.log"
    fi
    echo "regional mirror $scenario passed"
done
# Without a regional mirror, nothing is downloaded.
: >"$work/curl.log"
V_CI_APT_ROOT="$work/apt" V_CI_OS_RELEASE="$work/os-release" V_CI_TEST_CURL_LOG="$work/curl.log" \
    V_CI_TEST_REGIONAL_SPEED=0 V_CI_TEST_ARCHIVE_SPEED=0 \
    bash "$repo_root/.github/workflows/disable_azure_mirror.sh" >/dev/null
test ! -s "$work/curl.log"

# A fallback only needs to change the canonical URL once the regional mirror is last.
root="$work/regional-deferred"
mkdir "$root"
cp "$work/regional-slow.expected" "$root/apt-mirrors.txt"
sed -E 's@^https://(archive|security)[.]ubuntu[.]com/@https://mirror.umd.edu/@' \
    "$root/apt-mirrors.txt" >"$root.expected"
V_CI_APT_ROOT="$root" V_CI_OS_RELEASE="$work/os-release" V_CI_TEST_CURL_LOG="$work/curl.log" \
    V_CI_TEST_REGIONAL_SPEED=timeout V_CI_TEST_ARCHIVE_SPEED=timeout \
    bash "$repo_root/.github/workflows/disable_azure_mirror.sh" --fallback >"$root.log"
cmp "$root.expected" "$root/apt-mirrors.txt"
test ! -s "$work/curl.log"

# A failed or timed-out package download moves the regional mirror last.
root="$work/regional-download"
mkdir "$root"
cat >"$work/bin/download" <<'EOF'
#!/bin/bash
set -eu
printf '%s\n' "$@" >>"$V_CI_TEST_DOWNLOAD_LOG"
exit "$V_CI_TEST_DOWNLOAD_STATUS"
EOF
chmod +x "$work/bin/download"
for status in 0 100 124 137; do
    cp "$work/regional-fast/apt-mirrors.txt" "$root/apt-mirrors.txt"
    : >"$work/download.log"
    V_CI_APT_ROOT="$root" V_CI_TEST_DOWNLOAD_LOG="$work/download.log" V_CI_TEST_DOWNLOAD_STATUS="$status" \
        bash "$repo_root/.github/workflows/disable_azure_mirror.sh" --try-regional-download download --download-only sqlite3
    printf '%s\n' --download-only sqlite3 | cmp - "$work/download.log"
    if [ "$status" -eq 0 ]; then
        cmp "$work/regional-fast.expected" "$root/apt-mirrors.txt"
    else
        cmp "$work/regional-slow.expected" "$root/apt-mirrors.txt"
    fi
done
for elapsed in 25 60; do
    cp "$work/regional-fast.expected" "$root/apt-mirrors.txt"
    : >"$work/download.log"
    V_CI_APT_ROOT="$root" V_CI_TEST_DOWNLOAD_LOG="$work/download.log" V_CI_TEST_DOWNLOAD_STATUS=124 \
        V_CI_TEST_REGIONAL_TIMEOUT=35s bash "$repo_root/.github/workflows/disable_azure_mirror.sh" \
        --try-regional-download --elapsed "$elapsed" download --download-only sqlite3
    cmp "$work/regional-slow.expected" "$root/apt-mirrors.txt"
    if [ "$elapsed" = 25 ]; then
        printf '%s\n' --download-only sqlite3 | cmp - "$work/download.log"
    else
        test ! -s "$work/download.log"
    fi
done
cp "$work/regional-fast.expected" "$root/apt-mirrors.txt"
V_CI_APT_ROOT="$root" V_CI_TEST_DOWNLOAD_LOG="$work/download.log" V_CI_TEST_DOWNLOAD_STATUS=124 \
    V_CI_TEST_FAIL_COMMAND=mv bash "$repo_root/.github/workflows/disable_azure_mirror.sh" \
    --try-regional-download download --download-only sqlite3 2>"$work/download.error"
cmp "$work/regional-fast.expected" "$root/apt-mirrors.txt"
grep -Fxq 'APT mirror order could not be updated' "$work/download.error"
# Leave downloads to the installer when the mirror is already last or has no alternate.
for mirrors in "$work/regional-slow.expected" "$work/regional-fast.expected"; do
    cp "$mirrors" "$root/apt-mirrors.txt"
    if [ "$mirrors" = "$work/regional-fast.expected" ]; then
        head -n 1 "$mirrors" >"$root/apt-mirrors.txt"
    fi
    : >"$work/download.log"
    V_CI_APT_ROOT="$root" V_CI_TEST_DOWNLOAD_LOG="$work/download.log" V_CI_TEST_DOWNLOAD_STATUS=124 \
        bash "$repo_root/.github/workflows/disable_azure_mirror.sh" --try-regional-download download --download-only sqlite3
    test ! -s "$work/download.log"
done

bash "$repo_root/.github/workflows/refresh_apt_package_lists_test.sh"
echo 'apt mirror setup contracts passed'
