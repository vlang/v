#!/usr/bin/env bash
set -euo pipefail

if [ "$#" -ne 1 ]; then
  echo "usage: $0 /absolute/install/prefix" >&2
  exit 2
fi
prefix=$1
case "$prefix" in
  /*) ;;
  *) echo 'libpq install prefix must be absolute' >&2; exit 2 ;;
esac

# Match the libpq major version installed in the sanitizer runner, and verify
# the upstream source archive before unpacking it.
version=18.6
checksum=983ee554ec53dbeb9b70797bef9fcf4e67e117e7e48ca1463cc80b3ff8e8ff3f
build_dir=$(mktemp -d "${TMPDIR:-/tmp}/v-msan-libpq.XXXXXX")
trap 'rm -rf "$build_dir"' EXIT
# The gzip release archive takes less time to unpack.
archive="postgresql-$version.tar.gz"
bash "$(dirname "$0")/fetch_msan_source.sh" libpq "$checksum" \
  "https://ftp.postgresql.org/pub/source/v$version/$archive" "$build_dir/$archive"
tar -xzf "$build_dir/$archive" -C "$build_dir"
cd "$build_dir/postgresql-$version"

# Configure probes describe the host ABI; only the library and its bundled
# support objects need instrumentation. Running configure probes with MSan
# would make intentional uninitialized configure tests unreliable.
cc=${CC:-clang}
ldflags=${LDFLAGS:-}
if [[ -z "$ldflags" ]] && command -v ld.lld-18 >/dev/null; then
  ldflags='-fuse-ld=lld-18'
fi
CC="$cc" CFLAGS='-O1 -gline-tables-only -fno-omit-frame-pointer' LDFLAGS="$ldflags" ./configure \
  --prefix="$prefix" --with-ssl=openssl --without-icu --without-readline --without-zlib
# Limit inlining while keeping PostgreSQL's per-target compiler flags.
msan_copt='-fno-inline-functions -fsanitize=memory'
# Generate the catalog definitions and error codes used by client support code.
# Skip the implicit top-level rules that generate all PostgreSQL headers.
export NO_GENERATED_HEADERS=1
make -C src/include/catalog generated-headers
make -C src/backend/utils errcodes.h
ln -s ../../backend/utils/errcodes.h src/include/utils/errcodes.h
# libpq and its port archive both need this header during the parallel build.
make -C src/port pg_config_paths.h
# PostgreSQL builds non-PIC siblings to track header changes in incremental builds.
# This is a fresh tree with its generated headers in place, so compile the PIC objects directly.
sed -i 's/^%_shlib\.o: %\.c %\.o$/%_shlib.o: %.c/' \
  src/port/Makefile src/common/Makefile src/interfaces/libpq/Makefile
# The V tests link libpq.so. Keep upstream's shared install, including its
# headers and pkg-config file, while skipping the static archive targets.
# The shared link waits for the two PIC support archives.
MAKEFLAGS="${MAKEFLAGS:--j2}" make -C src/interfaces/libpq -f Makefile -f - \
  -o all-static-lib -o install-lib-static install \
  SHLIB_PREREQS='client-port client-common' COPT="$msan_copt" <<'MAKE'
.PHONY: client-port client-common
client-port:
	$(MAKE) -C $(top_builddir)/src/port libpgport_shlib.a

client-common:
	$(MAKE) -C $(top_builddir)/src/common libpgcommon_shlib.a
MAKE
# Install the headers used by the client interfaces. The upstream install
# target also copies the entire server development tree into the cache.
make -C src/include -f Makefile -f - install-client-headers <<'MAKE'
.PHONY: install-client-headers
install-client-headers: all
	$(MKDIR_P) '$(includedir)/libpq' '$(includedir_internal)/libpq'
	$(INSTALL_DATA) postgres_ext.h pg_config.h pg_config_os.h pg_config_manual.h '$(includedir)'
	$(INSTALL_DATA) libpq/libpq-fs.h '$(includedir)/libpq'
	$(INSTALL_DATA) c.h port.h postgres_fe.h '$(includedir_internal)'
	$(INSTALL_DATA) libpq/pqcomm.h libpq/protocol.h '$(includedir_internal)/libpq'
MAKE

# Verify the installed library is instrumented.
nm -D "$prefix/lib/libpq.so" > "$build_dir/libpq-symbols.txt"
grep -q '__msan_' "$build_dir/libpq-symbols.txt"
