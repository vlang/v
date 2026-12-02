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
if has_source_host 'https?://(azure[.]archive|archive)[.]ubuntu[.]com/'; then
    resolves "$archive_host" || need_fallback=true
fi
if has_source_host 'https?://security[.]ubuntu[.]com/'; then
    resolves "$security_host" || need_fallback=true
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
    local flags=(-sS -o /dev/null --max-time 8 -w '%{http_code} %{size_download} %{time_starttransfer} %{time_total}')
    result=$(curl "${flags[@]}" --range "0-$((sample_bytes - 1))" --max-filesize "$sample_bytes" "$1" 2>/dev/null) || status=$?
    # A mirror can ignore Range and return the full index. Retry without the
    # size limit when curl rejected that response for exceeding it (exit 63).
    if [[ "$status" = 63 && "$result" = '200 '* ]]; then
        status=0
        result=$(curl "${flags[@]}" "$1" 2>/dev/null) || status=$?
    fi
    read -r code bytes start end <<< "$result"
    # Curl can report a status and byte count even after a failed transfer.
    if [[ "$status" = 0 && ( "$code" = 200 || ( "$code" = 206 && "$bytes" = "$sample_bytes" ) ) ]]; then
        # Measure the body transfer so connection setup does not skew the shorter sample.
        LC_ALL=C awk -v bytes="$bytes" -v start="$start" -v end="$end" \
            'BEGIN { printf "%.0f\n", (end > start ? bytes / (end - start) : 0) }'
    else
        echo 0
    fi
}

mirrors="$apt_root/apt-mirrors.txt"
regional=
if [ -f "$mirrors" ] && command -v curl >/dev/null 2>&1; then
    regional=$(awk '$1 ~ /^https?:\/\/[^\/]+\.ec2\.archive\.ubuntu\.com\// { print $1; exit }' "$mirrors")
fi
codename=
if [ -n "$regional" ]; then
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
            echo "APT SLOW MIRROR: $regional comes last"
            awk -v url="$regional" '$1 == url { sub(/priority:[0-9]+/, "priority:99") } { print }' \
                "$mirrors" | as_root tee "$mirrors.new" >/dev/null
            as_root mv "$mirrors.new" "$mirrors"
            cat "$mirrors"
        fi
    fi
fi

for source in "$apt_root/sources.list.d/azure-cli.list" \
    "$apt_root/sources.list.d/azure-cli.sources"; do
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
