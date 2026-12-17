module cross

import v.pref

struct TripleCase {
	triple string
	os     string
	arch   string
}

// supported_triples is the Level 0 table: triples V can name and build for.
fn supported_triples() []TripleCase {
	return [
		TripleCase{ triple: 'x86_64-unknown-linux-gnu', os: 'linux', arch: 'amd64' },
		TripleCase{ triple: 'x86_64-linux-gnu', os: 'linux', arch: 'amd64' },
		TripleCase{ triple: 'i686-linux-gnu', os: 'linux', arch: 'x86' },
		TripleCase{ triple: 'i386-unknown-linux-gnu', os: 'linux', arch: 'x86' },
		TripleCase{ triple: 'aarch64-unknown-linux-gnu', os: 'linux', arch: 'arm64' },
		TripleCase{ triple: 'armv7-unknown-linux-gnueabihf', os: 'linux', arch: 'arm32' },
		TripleCase{ triple: 'riscv64gc-unknown-linux-gnu', os: 'linux', arch: 'riscv64' },
		TripleCase{ triple: 'powerpc64le-unknown-linux-gnu', os: 'linux', arch: 'ppc64le' },
		TripleCase{ triple: 'powerpc64-unknown-linux-gnu', os: 'linux', arch: 'ppc64' },
		TripleCase{ triple: 's390x-unknown-linux-gnu', os: 'linux', arch: 's390x' },
		TripleCase{ triple: 'loongarch64-unknown-linux-gnu', os: 'linux', arch: 'loongarch64' },
		TripleCase{ triple: 'sparc64-unknown-linux-gnu', os: 'linux', arch: 'sparc64' },
		TripleCase{ triple: 'mips64el-linux-gnuabi64', os: 'linux', arch: 'mips64le' },
		TripleCase{ triple: 'arm64-apple-darwin', os: 'macos', arch: 'arm64' },
		TripleCase{ triple: 'x86_64-apple-darwin23.6.0', os: 'macos', arch: 'amd64' },
		TripleCase{ triple: 'aarch64-apple-ios', os: 'ios', arch: 'arm64' },
		TripleCase{ triple: 'x86_64-w64-mingw32', os: 'windows', arch: 'amd64' },
		TripleCase{ triple: 'i686-w64-mingw32', os: 'windows', arch: 'x86' },
		TripleCase{ triple: 'x86_64-pc-windows-msvc', os: 'windows', arch: 'amd64' },
		TripleCase{ triple: 'aarch64-pc-windows-msvc', os: 'windows', arch: 'arm64' },
		TripleCase{ triple: 'x86_64-unknown-freebsd', os: 'freebsd', arch: 'amd64' },
		TripleCase{ triple: 'x86_64-unknown-openbsd', os: 'openbsd', arch: 'amd64' },
		TripleCase{ triple: 'x86_64-unknown-netbsd', os: 'netbsd', arch: 'amd64' },
		TripleCase{ triple: 'x86_64-unknown-dragonfly', os: 'dragonfly', arch: 'amd64' },
		TripleCase{ triple: 'x86_64-pc-solaris', os: 'solaris', arch: 'amd64' },
		TripleCase{ triple: 'x86_64-unknown-haiku', os: 'haiku', arch: 'amd64' },
		TripleCase{ triple: 'aarch64-linux-android', os: 'android', arch: 'arm64' },
		TripleCase{ triple: 'armv7a-linux-androideabi', os: 'android', arch: 'arm32' },
		TripleCase{ triple: 'wasm32-unknown-emscripten', os: 'wasm32_emscripten', arch: 'wasm32' },
	]
}

// refused_triples is the Level 0 table: triples that parse but that V has no
// toolchain for, so they must be refused with a hint instead of mis-built.
fn refused_triples() []string {
	return [
		'wasm32-wasi',
		'wasm32-unknown-unknown',
		'arm-none-eabi',
		'arm64e-apple-darwin',
		'thumbv7em-none-eabihf',
		'riscv32imac-unknown-none-elf',
		'mipsel-linux-gnu',
		'msp430-unknown-none',
		'sparc-unknown-linux-gnu',
	]
}

fn test_every_supported_triple_parses_to_its_target() {
	for case in supported_triples() {
		parsed := parse_triple(case.triple) or { panic('${case.triple} must parse: ${err}') }
		target := parsed.target() or { panic('${case.triple} must be supported: ${err}') }
		assert target.os == case.os, '${case.triple}: expected OS ${case.os}, got ${target.os}'
		assert target.arch == case.arch, '${case.triple}: expected arch ${case.arch}, got ${target.arch}'
		assert is_supported_triple(case.triple), case.triple
	}
}

fn test_unsupported_triples_refuse_with_a_toolchain_hint() {
	for triple in refused_triples() {
		parsed := parse_triple(triple) or { panic('${triple} must parse: ${err}') }
		assert !parsed.is_supported(), triple
		parsed.target() or {
			message := err.msg()
			assert message.contains(triple), message
			assert message.contains('-cc'), message
			continue
		}
		assert false, '${triple} must be refused'
	}
}

fn test_parse_triple_splits_conventional_components() {
	musl := parse_triple('aarch64-unknown-linux-musl') or { panic(err) }
	assert musl.arch == 'aarch64'
	assert musl.vendor == 'unknown'
	assert musl.os == 'linux'
	assert musl.env == 'musl'
	assert musl.raw == 'aarch64-unknown-linux-musl'

	mingw := parse_triple('x86_64-w64-mingw32') or { panic(err) }
	assert mingw.vendor == 'w64'
	assert mingw.os == 'mingw32'
	assert mingw.env == ''

	darwin := parse_triple('arm64-apple-darwin24.6.0') or { panic(err) }
	assert darwin.vendor == 'apple'
	assert darwin.os == 'darwin24.6.0'
	assert darwin.env == ''

	wasi := parse_triple('wasm32-wasi') or { panic(err) }
	assert wasi.vendor == ''
	assert wasi.os == 'wasi'
	assert wasi.env == ''

	spaced := parse_triple('  X86_64-PC-WINDOWS-MSVC  ') or { panic(err) }
	assert spaced.raw == 'x86_64-pc-windows-msvc'
	assert spaced.vendor == 'pc'
	assert spaced.os == 'windows'
	assert spaced.env == 'msvc'
}

fn test_canonical_uses_v_spellings() {
	linux := parse_triple('x86_64-unknown-linux-gnu') or { panic(err) }
	assert linux.canonical() == 'amd64-linux-gnu'
	mingw := parse_triple('x86_64-w64-mingw32') or { panic(err) }
	assert mingw.canonical() == 'amd64-windows'
	darwin := parse_triple('aarch64-apple-darwin') or { panic(err) }
	assert darwin.canonical() == 'arm64-macos'
}

fn test_malformed_triples_are_rejected() {
	for triple in ['', '   ', 'linux', 'x86_64', 'hello-world', 'x86_64-linux-gnu-extra-more',
		'-linux', 'x86_64--linux', 'x86_64-linux-', 'x86_64-linux-gnu-extra',
		'x86_64-vendor-extra-linux'] {
		mut refused := false
		parse_triple(triple) or { refused = true }
		assert refused, '`${triple}` must not parse'
	}
}

fn test_every_known_arch_spelling_parses() {
	for arch in pref.known_arch_names {
		parsed := parse_triple('${arch}-linux-gnu') or { panic('${arch}: ${err}') }
		target := parsed.target() or { panic('${arch}: ${err}') }
		assert pref.is_supported_arch(target.arch), arch
	}
}

// test_supported_target_matrix_round_trips_through_triples extends the P0
// host x target matrix: every OS/arch pair pref supports has a triple spelling
// that resolves back to the same pair.
fn test_supported_target_matrix_round_trips_through_triples() {
	os_names := ['windows', 'macos', 'linux', 'freebsd', 'openbsd', 'netbsd', 'dragonfly', 'android',
		'ios', 'solaris', 'qnx', 'haiku', 'serenity', 'vinix', 'wasm32_emscripten']
	archs := ['amd64', 'arm64', 'x86', 'arm32', 'riscv32', 'riscv64', 'ppc', 'ppc64', 'ppc64le',
		's390x', 'loongarch64', 'sparc64', 'wasm32']
	for os_name in os_names {
		for arch in archs {
			target := pref.target_from(os_name, arch) or { continue }
			triple := '${triple_arch_spelling(arch)}-${triple_os_spelling(os_name)}'
			parsed := parse_triple(triple) or { panic('${triple}: ${err}') }
			round_tripped := parsed.target() or { panic('${triple}: ${err}') }
			assert round_tripped.os == target.os, triple
			assert round_tripped.arch == target.arch, triple
		}
	}
}

fn triple_arch_spelling(arch string) string {
	return match arch {
		'amd64' { 'x86_64' }
		'arm64' { 'aarch64' }
		'x86' { 'i686' }
		'arm32' { 'armv7' }
		else { arch }
	}
}

fn triple_os_spelling(os_name string) string {
	return match os_name {
		'macos' { 'darwin' }
		'windows' { 'mingw32' }
		'wasm32_emscripten' { 'emscripten' }
		else { os_name }
	}
}
