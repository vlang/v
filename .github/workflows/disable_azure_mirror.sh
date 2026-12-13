#!/bin/bash
set -euo pipefail

# V_CI_APT_ROOT lets the shell contract test use an isolated apt configuration.
apt_root="${V_CI_APT_ROOT:-/etc/apt}"

as_root() {
    if command -v sudo >/dev/null 2>&1; then
        sudo "$@"
    elif [ "$(id -u)" = 0 ]; then
        "$@"
    else
        echo 'APT setup requires sudo or a root container' >&2
        return 1
    fi
}

mirrors="$apt_root/apt-mirrors.txt"
regional=
if [ -f "$mirrors" ]; then
    regional=$(awk '$1 ~ /^https?:\/\/[^\/]+\.ec2\.archive\.ubuntu\.com\// { print $1; exit }' "$mirrors")
fi

move_regional_mirror_last() {
    awk -v url="$regional" '
        $1 == url && !sub(/priority:[0-9]+/, "priority:99") { $0 = $0 "\tpriority:99" }
        { print }
    ' "$mirrors" | as_root tee "$mirrors.new" >/dev/null &&
    as_root mv "$mirrors.new" "$mirrors" && {
        echo "APT SLOW MIRROR: $regional comes last"
        cat "$mirrors"
    }
}

sources=()
for source in "$apt_root/apt-mirrors.txt" "$apt_root/sources.list" \
    "$apt_root"/sources.list.d/*.list "$apt_root"/sources.list.d/*.sources; do
    [ -f "$source" ] && sources+=("$source")
done

has_source_host() {
    [ "${#sources[@]}" -gt 0 ] || return 1
    awk -v pattern="$1" '
        { sub(/#.*/, ""); if ($0 ~ pattern) found = 1 }
        END { exit !found }
    ' "${sources[@]}"
}

uses_apt_mirror_list() {
    has_source_host 'mirror[+]file:/+etc/apt/apt-mirrors[.]txt([[:space:]]|$)'
}

prefers_regional_mirror() {
    [ -n "$regional" ] && awk -v url="$regional" '
        $1 == url && $0 !~ /[[:space:]]priority:99([[:space:]]|$)/ { preferred = 1 }
        $1 != url && $1 ~ /^https?:\/\// { alternate = 1 }
        END { exit !(preferred && alternate) }
    ' "$mirrors"
}

mode="${1:-}"
if [ "$mode" = --can-defer-regional ]; then
    uses_apt_mirror_list && prefers_regional_mirror
    exit "$?"
fi
if [ "$mode" = --defer-regional ]; then
    uses_apt_mirror_list && prefers_regional_mirror && move_regional_mirror_last
    exit "$?"
fi
if [ "$mode" = --try-regional-download ] || [ "$mode" = --try-regional-update ]; then
    shift
    remaining=60
    if [ "$mode" = --try-regional-download ] && [ "${1:-}" = --elapsed ]; then
        elapsed=${2:-}
        if ! [[ "$elapsed" =~ ^(0|[1-9][0-9]{0,8})$ ]]; then
            echo 'Elapsed prefetch time must be a non-negative integer' >&2
            exit 2
        fi
        remaining=$((remaining - elapsed))
        shift 2
    fi
    if [ "$mode" = --try-regional-update ] && ! uses_apt_mirror_list; then
        exec "$@"
    fi
    status=0
    # Give the regional mirror a limited attempt when another mirror is available.
    if prefers_regional_mirror; then
        if [ "$mode" = --try-regional-update ]; then
            # The refresh helper can retry on another mirror after a transport failure.
            set -- "$@" -o Acquire::Retries=0 -o Acquire::http::Timeout=15 -o Acquire::https::Timeout=15
        fi
        if [ "$remaining" -gt 0 ]; then
            timeout --kill-after=5s "${remaining}s" "$@" || status=$?
        else
            status=124
        fi
        if [ "$status" -eq 124 ] || [ "$status" -eq 137 ] ||
           { [ "$mode" = --try-regional-download ] && [ "$status" -ne 0 ]; }; then
            move_regional_mirror_last || echo 'APT mirror order could not be updated' >&2
        fi
    elif [ "$mode" = --try-regional-update ]; then
        exec "$@"
    fi
    if [ "$mode" = --try-regional-update ]; then
        exit "$status"
    fi
    exit 0
fi

# The ubuntu-26.04 runner image 20261207 has an empty ubuntu.sources, so apt knows no
# Ubuntu archive and every package is missing. Restore the deb822 sources of the image.
restore_ubuntu_sources() {
    local id codename src uris security_uris
    local file="$apt_root/sources.list.d/ubuntu.sources"
    local os_release="${V_CI_OS_RELEASE:-/etc/os-release}"
    id=$(. "$os_release" 2>/dev/null && echo "${ID:-}") || true
    codename=$(. "$os_release" 2>/dev/null && echo "${VERSION_CODENAME:-}") || true
    [ "$id" = ubuntu ] && [ -n "$codename" ] && [ -f "$file" ] || return 0
    # apt-mirrors.txt only lists mirrors; a source has to refer to it.
    for src in "${sources[@]+"${sources[@]}"}"; do
        [ "$src" = "$mirrors" ] && continue
        if awk '{ sub(/#.*/, "") } /ubuntu[.]com\/ubuntu|mirror[+]file:/ { found = 1 }
            END { exit !found }' "$src"; then
            return 0
        fi
    done
    if [ -f "$mirrors" ]; then
        uris='mirror+file:/etc/apt/apt-mirrors.txt'
        security_uris="$uris"
    else
        uris='http://archive.ubuntu.com/ubuntu/'
        security_uris='http://security.ubuntu.com/ubuntu/'
    fi
    echo "RESTORE APT SOURCE: $file"
    as_root mkdir -p "$apt_root/sources.list.d"
    printf '%s\n' 'Types: deb' "URIs: $uris" \
        "Suites: $codename $codename-updates $codename-backports" \
        'Components: main universe restricted multiverse' \
        'Signed-By: /usr/share/keyrings/ubuntu-archive-keyring.gpg' '' \
        'Types: deb' "URIs: $security_uris" "Suites: $codename-security" \
        'Components: main universe restricted multiverse' \
        'Signed-By: /usr/share/keyrings/ubuntu-archive-keyring.gpg' | as_root tee "$file" >/dev/null
}
restore_ubuntu_sources

resolves() {
    local status
    if timeout --kill-after=1s 5s getent ahosts "$1" >/dev/null 2>&1; then
        echo "APT DNS OK: $1"
        return 0
    else
        status=$?
        echo "APT DNS FAILED: $1 (status $status)" >&2
        return "$status"
    fi
}

archive_host=archive.ubuntu.com
security_host=security.ubuntu.com
need_fallback=false
fallback_reason=DNS
# The refresh helper may request the same fallback after an actual transport error.
if [ "${1:-}" = --fallback ] && has_source_host 'https?://(azure[.]archive|archive|security)[.]ubuntu[.]com/'; then
    need_fallback=true
    fallback_reason=TRANSPORT
fi
if ! "$need_fallback"; then
    dns_pids=()
    if has_source_host 'https?://(azure[.]archive|archive)[.]ubuntu[.]com/'; then
        resolves "$archive_host" &
        dns_pids+=("$!")
    fi
    if has_source_host 'https?://security[.]ubuntu[.]com/'; then
        resolves "$security_host" &
        dns_pids+=("$!")
    fi
    for pid in "${dns_pids[@]}"; do
        wait "$pid" || need_fallback=true
    done
fi
if "$need_fallback"; then
    # Launchpad lists this exact HTTPS URL as an enabled, official Ubuntu mirror:
    # https://launchpad.net/ubuntu/+mirror/mirror.umd.edu-archive
    # APT still authenticates all metadata/packages with the existing Ubuntu keyring.
    fallback_host=mirror.umd.edu
    if ! resolves "$fallback_host"; then
        echo 'No resolvable Ubuntu archive mirror; leaving apt sources unchanged' >&2
        exit 1
    fi
    archive_host="$fallback_host"
    security_host="$fallback_host"
    echo "APT $fallback_reason FALLBACK: https://$fallback_host/ubuntu/"
fi

# Hosted images use either mirror lists, one-line sources, or deb822 sources.
# Rewrite only Ubuntu archive URLs; preserve suites, components and signing keys.
for source in "${sources[@]}"; do
    echo "CONFIGURE APT SOURCE: $source"
    as_root sed -i -E \
        -e "s@https?://(azure\\.archive|archive)\\.ubuntu\\.com/@https://$archive_host/@g" \
        -e "s@https?://security\\.ubuntu\\.com/@https://$security_host/@g" \
        "$source"
    cat "$source"
done

# Hosted runners list the regional mirror of their cloud first in apt-mirrors.txt, and apt moves
# on to the next mirror after an error, but not when one is slow. The us-west-2 mirror of the
# runners sent packages at about 100 kB/s for hours, and jobs ran out of time installing them.
# A regional mirror that is much slower than the archive comes after the other mirrors.
download_speed() {
    local sample_bytes=524288 result status=0 code bytes start end
    result=$(
        # Write curl's timing fields separately from the bounded response body.
        exec 3>&1
        bytes=$(curl -q -s --connect-timeout 3 --speed-limit 1 --speed-time 3 \
            --max-time 8 --range "0-$((sample_bytes - 1))" \
            -w '%{stderr}%{http_code} %{time_starttransfer} %{time_total} ' "$1" 2>&3 |
            head -c "$sample_bytes" | wc -c) || status=$?
        printf '%s %s\n' "$status" "$bytes"
    )
    read -r code start end status bytes <<< "$result"
    # Curl reports a write error (23) when head closes the pipe on a full response.
    if [[ "$code" = 200 && ( "$status" = 0 || ( "$status" = 23 && "$bytes" = "$sample_bytes" ) ) ]] ||
        [[ "$code" = 206 && "$status" = 0 && "$bytes" = "$sample_bytes" ]]; then
        # Measure the body transfer so connection setup does not skew the shorter sample.
        LC_ALL=C awk -v bytes="$bytes" -v start="$start" -v end="$end" \
            'BEGIN { printf "%.0f\n", (end > start ? bytes / (end - start) : 0) }'
    else
        echo 0
    fi
}

codename=
if prefers_regional_mirror && command -v curl >/dev/null 2>&1; then
    codename=$(. "${V_CI_OS_RELEASE:-/etc/os-release}" 2>/dev/null && echo "${VERSION_CODENAME:-}") || true
fi
if [ -n "$codename" ]; then
    index="dists/$codename/main/binary-amd64/Packages.gz"
    regional_speed=$(download_speed "$regional$index")
    echo "APT MIRROR SPEED: $regional $regional_speed B/s"
    # Only a slow regional mirror needs a comparison with the archive.
    if [ "$regional_speed" -lt 1000000 ]; then
        archive="https://$archive_host/ubuntu/"
        archive_speed=$(download_speed "$archive$index")
        echo "APT MIRROR SPEED: $archive $archive_speed B/s"
        if [ "$archive_speed" -gt $((regional_speed * 4)) ]; then
            move_regional_mirror_last
        fi
    fi
fi

optional_sources=("$apt_root/sources.list.d/azure-cli.list" "$apt_root/sources.list.d/azure-cli.sources")
# The MSan opt-in applies to a list dedicated to the Noble Microsoft product feed.
microsoft_prod="$apt_root/sources.list.d/microsoft-prod.list"
if [ "${1:-}" = --skip-microsoft-prod ] && [ -f "$microsoft_prod" ] &&
    awk -v prod_url='https?://packages[.]microsoft[.]com/ubuntu/24[.]04/prod/?' '
        BEGIN {
            prefix = "^[[:space:]]*deb[[:space:]]+(\\[[^]]*\\][[:space:]]+)?"
            entry = prefix prod_url "[[:space:]]+noble([[:space:]]|$)"
        }
        /^[[:space:]]*(#|$)/ { next }
        $0 !~ entry { exit 1 }
        { found = 1 }
        END { if (!found) exit 1 }
    ' "$microsoft_prod"; then
    optional_sources+=("$microsoft_prod")
fi
for source in "${optional_sources[@]}"; do
    if [ -f "$source" ]; then
        echo "DISABLE OPTIONAL APT SOURCE: $source"
        as_root mv "$source" "$source.disabled"
    fi
done

# A partial update normally exits successfully, so `v retry` cannot retry it.
# Keep prerequisite failures visible and bound downloads before the outer retry.
as_root mkdir -p "$apt_root/apt.conf.d"
as_root tee "$apt_root/apt.conf.d/80-v-ci-network" >/dev/null <<'EOF'
Acquire::Retries "3";
Acquire::http::Timeout "30";
Acquire::https::Timeout "30";
APT::Update::Error-Mode "any";
EOF
