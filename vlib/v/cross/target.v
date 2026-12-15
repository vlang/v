module cross

import v.pref

// Triple is a target triple split into its conventional components:
// `arch[-vendor]-os[-env]`, e.g. `aarch64-unknown-linux-musl`.
// The components are kept as written; `target()` canonicalizes them into a
// `pref.Target` and refuses the targets V cannot build for.
pub struct Triple {
pub:
	arch   string // `x86_64`, `aarch64`, `armv7`, ...
	vendor string // `unknown`, `pc`, `apple`, `w64`, ...; '' when absent
	os     string // `linux`, `darwin`, `mingw32`, `none`, ... as written
	env    string // `gnu`, `musl`, `msvc`, `gnueabihf`, ...; '' when absent
	raw    string // the triple as given, trimmed and lowercased
}

// parse_triple splits a target triple into its arch, vendor, OS and
// environment components. It only checks the triple's shape; whether V can
// build for it is decided by `Triple.target()`.
pub fn parse_triple(triple string) !Triple {
	raw := triple.trim_space().to_lower()
	if raw == '' {
		return error('empty target triple; expected a triple such as `x86_64-unknown-linux-gnu`')
	}
	arch := triple_arch_component(raw)
	rest := if arch.len < raw.len { raw[arch.len + 1..] } else { '' }
	parts := rest.split('-')
	if arch == '' || parts.len > 3 || parts.any(it == '') {
		return error('malformed target triple `${triple}`: expected an architecture, an OS, and at most one vendor and environment component')
	}
	mut os_index := -1
	for i in 0 .. parts.len {
		if triple_os_name(parts[i]) != none {
			os_index = i
			break
		}
	}
	if os_index == -1 {
		// A freestanding triple spells its OS as `none` or `unknown`, which is
		// not a target V supports but is still a well-formed triple.
		for i := parts.len - 1; i >= 0; i-- {
			if parts[i] in ['none', 'unknown', 'elf'] {
				os_index = i
				break
			}
		}
	}
	if os_index == -1 {
		return error('no operating system in target triple `${triple}`')
	}
	if os_index > 1 || parts.len - os_index > 2 {
		return error('malformed target triple `${triple}`: expected arch[-vendor]-os[-env]')
	}
	vendor := if os_index > 0 { parts[0] } else { '' }
	env := if os_index + 1 < parts.len { parts[os_index + 1] } else { '' }
	return Triple{
		arch:   arch
		vendor: vendor
		os:     parts[os_index]
		env:    env
		raw:    raw
	}
}

// target returns the V target a triple names, or an error that refuses the
// triple and names the toolchain needed for it.
pub fn (t Triple) target() !pref.Target {
	mut os_component := t.os
	if os_component == 'linux' && (t.env.starts_with('android') || t.vendor.starts_with('android')) {
		// Android triples are spelled `arch-linux-android`, but V targets Android
		// as its own OS, not as Linux.
		os_component = 'android'
	}
	os_name := triple_target_os(os_component) or {
		return error('target triple `${t.raw}` is not supported by V: `${os_component}` is not a supported target OS; ${t.toolchain_hint()}')
	}
	arch_name := triple_target_arch(t.arch) or {
		return error('target triple `${t.raw}` is not supported by V: `${t.arch}` is not a supported target architecture; ${t.toolchain_hint()}')
	}
	target := pref.target_from(os_name, arch_name) or {
		return error('target triple `${t.raw}` is not supported by V: ${err}; ${t.toolchain_hint()}')
	}
	return target
}

// is_supported reports whether V can build for the triple's target.
pub fn (t Triple) is_supported() bool {
	t.target() or { return false }
	return true
}

// canonical returns the triple in V's own spelling: `arch-os[-env]` with
// canonical OS and architecture names, e.g. `amd64-linux-gnu`.
pub fn (t Triple) canonical() string {
	arch := triple_target_arch(t.arch) or { t.arch }
	os_name := triple_target_os(t.os) or { t.os }
	mut parts := [arch, os_name]
	if t.env != '' {
		parts << t.env
	}
	return parts.join('-')
}

// toolchain_hint names what a refused triple needs.
pub fn (t Triple) toolchain_hint() string {
	return 'no C toolchain is known for `${t.raw}`; install a cross compiler for it and pass `-cc <compiler>`, or emit C with `-o file.c` and compile that with the toolchain'
}

// target_from_triple parses a triple and returns its V target.
pub fn target_from_triple(triple string) !pref.Target {
	parsed := parse_triple(triple)!
	return parsed.target()
}

// is_supported_triple reports whether V can build for a triple.
pub fn is_supported_triple(triple string) bool {
	parsed := parse_triple(triple) or { return false }
	return parsed.is_supported()
}

// triple_arch_component returns the architecture component of a triple. Arch
// names such as `ia-32` and `risc-v64` contain `-`, so the longest known arch
// spelling wins over the first `-` separated part.
fn triple_arch_component(raw string) string {
	mut arch := raw.split('-')[0]
	for name in pref.known_arch_names {
		if name.len > arch.len && raw.starts_with('${name}-') {
			arch = name
		}
	}
	return arch
}

// triple_os_name maps an OS component of a triple to an OS name, or none when
// the component does not name an operating system at all.
fn triple_os_name(component string) ?string {
	if component.starts_with('linux') {
		return 'linux'
	}
	if component.starts_with('darwin') || component in ['macos', 'osx', 'macosx'] {
		return 'macos'
	}
	if component.starts_with('mingw') || component in ['windows', 'win32', 'win64', 'cygwin'] {
		return 'windows'
	}
	if component.starts_with('android') {
		return 'android'
	}
	if component.starts_with('freebsd') {
		return 'freebsd'
	}
	if component.starts_with('openbsd') {
		return 'openbsd'
	}
	if component.starts_with('netbsd') {
		return 'netbsd'
	}
	if component.starts_with('dragonfly') {
		return 'dragonfly'
	}
	if component.starts_with('solaris') || component == 'illumos' {
		return 'solaris'
	}
	if component.starts_with('haiku') {
		return 'haiku'
	}
	if component.starts_with('qnx') {
		return 'qnx'
	}
	if component.starts_with('serenity') {
		return 'serenity'
	}
	if component.starts_with('vinix') {
		return 'vinix'
	}
	if component == 'ios' {
		return 'ios'
	}
	if component == 'emscripten' {
		return 'wasm32_emscripten'
	}
	if component == 'wasi' {
		return 'wasi'
	}
	if component in ['none', 'elf'] {
		return 'none'
	}
	return none
}

// triple_target_os canonicalizes the OS component into the name pref.Target uses.
fn triple_target_os(component string) ?string {
	os_name := triple_os_name(component) or { return none }
	return pref.normalized_os(os_name)
}

// triple_target_arch canonicalizes the architecture component into the name
// pref.Target uses, including the ISA suffixes triples carry (`riscv64gc`,
// `armv7a`, `powerpc64le`) that `pref.normalized_arch` does not know.
fn triple_target_arch(component string) ?string {
	if arch := pref.arch_from_string(component) {
		return arch
	}
	if component.starts_with('riscv64') {
		return 'riscv64'
	}
	if component.starts_with('riscv32') {
		return 'riscv32'
	}
	if component.starts_with('x86_64') {
		return 'amd64'
	}
	if component.starts_with('powerpc64le') {
		return 'ppc64le'
	}
	if component.starts_with('powerpc64') {
		return 'ppc64'
	}
	if component.starts_with('powerpc') {
		return 'ppc'
	}
	if component.starts_with('armv') || component.starts_with('thumb') {
		return 'arm32'
	}
	if component == 'wasm' || component.starts_with('wasm32') {
		return 'wasm32'
	}
	return none
}
