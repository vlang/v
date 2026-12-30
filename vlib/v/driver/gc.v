module driver

import os
import v.pref

const v_default_gc_mode = 'boehm_full_opt'

// Select the bare hooks and report whether this build must omit the collector.
fn v_configure_runtime_gc(building_v bool, cross_output bool, c_source_output bool, target_os string, target_arch string, backend string, gc_mode string, mut defines []string, mut values map[string]string) bool {
	disabled := v_gc_is_disabled_for_output(building_v, cross_output, c_source_output,
		target_os, target_arch, backend, gc_mode)
	if 'syscalls' !in defines { return disabled || 'freestanding' in defines }
	boehm := !disabled && gc_mode.starts_with('boehm') && backend == 'c'
		&& pref.normalized_os(target_os) == 'linux' && pref.normalized_arch(target_arch) in [
		'amd64',
		'arm64',
	]
	standalone := 'freestanding' in defines || 'no_system_libc' in defines
	// Darwin's syscall layer uses libSystem startup and the regular builtins.
	if !standalone && pref.normalized_os(target_os) == 'macos' { return disabled }
	if !standalone || boehm {
		// The collector's C malloc and pthreads must be independent of the V GC heap.
		if standalone { record_user_define(mut defines, mut values, 'no_system_libc') }
		record_user_define(mut defines, mut values, 'v_bare_libc')
		record_user_define(mut defines, mut values, 'v_bare_no_startup')
	}
	record_user_define(mut defines, mut values, 'freestanding')
	return !boehm
}

fn v_bare_needs_platform_cc(defines []string, target pref.Target, backend string) bool {
	// Bare startup and thread creation require native C TLS.
	return ('freestanding' in defines || 'no_system_libc' in defines)
		&& (target.arch !in ['amd64', 'i386'] || (backend == 'c' && target.os in [
			'linux',
			'macos',
			'darwin',
		]))
}

fn v_gc_mode_defines(gc_mode string, disable_gc bool) ![]string {
	mode := if gc_mode in ['', 'boehm'] { v_default_gc_mode } else { gc_mode }
	defines := match mode {
		'none' { []string{} }
		'boehm_full' { ['gcboehm', 'gcboehm_full'] }
		'boehm_incr' { ['gcboehm', 'gcboehm_incr'] }
		'boehm_full_opt' { ['gcboehm', 'gcboehm_full', 'gcboehm_opt'] }
		'boehm_incr_opt' { ['gcboehm', 'gcboehm_incr', 'gcboehm_opt'] }
		'boehm_leak' { ['gcboehm', 'gcboehm_leak'] }
		'vgc' { ['vgc'] }
		else {
			return error('unknown garbage collection mode `-gc ${gc_mode}`; supported modes are: boehm, boehm_full, boehm_incr, boehm_full_opt, boehm_incr_opt, boehm_leak, none, vgc')
		}
	}
	if disable_gc {
		return []string{}
	}
	return defines
}

fn v_compiler_requests_boehm(backend string, gc_mode string, no_prealloc bool) bool {
	return backend == 'c' && no_prealloc && gc_mode.starts_with('boehm')
}

// v_gc_is_disabled reports whether the collector of `gc_mode` must be left out of
// the build.
// A build for another OS or architecture has no Boehm collector: the bundled
// libgc and its headers are the host's, and the target's toolchain may have
// none. The exception is macOS building Linux amd64 C programs, which compiles
// the bundled collector source for the target (v_gc_cross_builds_bundled_boehm).
// vgc stays in: it is V code and one header (thirdparty/vgc), which picks
// the target's system calls itself, so it builds for any target that it supports
// natively.
// The x64 backend is in that group for its own reason: it allocates through
// libc, so no collector is ever compiled in. The arm64 backend does the same by
// default; an explicit Boehm `-gc` mode links the prebuilt collector with the
// system linker on macOS.
fn v_gc_is_disabled(building_v bool, cross_output bool, target_os string, target_arch string, backend string, gc_mode string) bool {
	if building_v || cross_output {
		return true
	}
	if backend in ['js', 'ts'] {
		// The JS/TS backends emit host-garbage-collected JavaScript: the C
		// collector never applies and must not be built or linked.
		return true
	}
	if backend in ['amd64', 'x64', 'riscv64', 'loongarch64', 'ppc64le', 'arm32', 's390x'] {
		return true
	}
	if backend == 'arm64' {
		// arm64 links the collector through the system linker (see
		// arm64_link_mode), only on macOS and only when asked for explicitly:
		// the default stays the libc allocator and the built-in linker.
		if !gc_mode.starts_with('boehm') || pref.normalized_os(target_os.trim_space().to_lower()) != 'macos' {
			return true
		}
	}
	if gc_mode == 'vgc' || v_gc_cross_builds_bundled_boehm(target_os, target_arch, backend, gc_mode) {
		return false
	}
	host := pref.host_target()
	return pref.normalized_os(target_os.trim_space().to_lower()) != host.os
		|| pref.normalized_arch(target_arch.trim_space().to_lower()) != host.arch
}

// v_gc_is_disabled_for_output is v_gc_is_disabled for a build whose output is
// `c_source_output` C source (`-o out.c`, `-o -`, `-cross` or `-os cross`) rather than an
// executable. That C is compiled later, by the user, on the target, so the reason
// to leave out a host collector does not apply: an explicit Boehm `-gc` mode is
// kept, and the C compiler on the target supplies the collector. The compiler
// itself is still built without one. The default mode still leaves the
// collector out of C for another target, so the C keeps compiling without libgc.
fn v_gc_is_disabled_for_output(building_v bool, cross_output bool, c_source_output bool, target_os string, target_arch string, backend string, gc_mode string) bool {
	if !building_v && c_source_output && backend == 'c' && gc_mode.starts_with('boehm') {
		return false
	}
	if c_source_output && gc_mode == ''
		&& v_gc_cross_builds_bundled_boehm(target_os, target_arch, backend, gc_mode) {
		return true
	}
	return v_gc_is_disabled(building_v, cross_output, target_os, target_arch, backend,
		gc_mode)
}

// v_gc_cross_builds_bundled_boehm reports whether a cross build keeps Boehm
// by compiling the bundled collector source for its target. macOS builds Linux
// amd64 C programs with clang against the linuxroot sysroot, and the same
// target flags compile thirdparty/libgc/gc.c, so the host's prebuilt libgc is
// never linked.
fn v_gc_cross_builds_bundled_boehm(target_os string, target_arch string, backend string, gc_mode string) bool {
	host := pref.host_target()
	mode := if gc_mode in ['', 'boehm'] { v_default_gc_mode } else { gc_mode }
	arch := pref.normalized_arch(target_arch.trim_space().to_lower())
	return mode.starts_with('boehm') && backend == 'c' && host.os == 'macos'
		&& pref.normalized_os(target_os.trim_space().to_lower()) == 'linux'
		&& arch in ['', 'amd64']
}

// v_gc_cross_target_drops_boehm reports whether a cross-compiled executable
// would silently lose the Boehm collector that the default or requested
// `gc_mode` asks for. C source output is handled by
// v_gc_is_disabled_for_output and is not covered here.
fn v_gc_cross_target_drops_boehm(target_os string, target_arch string, backend string, gc_mode string) bool {
	if backend != 'c' {
		return false
	}
	mode := if gc_mode in ['', 'boehm'] { v_default_gc_mode } else { gc_mode }
	if !mode.starts_with('boehm') {
		return false
	}
	if v_gc_cross_builds_bundled_boehm(target_os, target_arch, backend, gc_mode) {
		return false
	}
	host := pref.host_target()
	return pref.normalized_os(target_os.trim_space().to_lower()) != host.os
		|| pref.normalized_arch(target_arch.trim_space().to_lower()) != host.arch
}

// v_gc_cross_target_diagnostic describes a cross-compiled executable that
// would run without the Boehm collector. An explicit `-gc` mode is an error;
// the default mode produces a warning.
fn v_gc_cross_target_diagnostic(target_os string, target_arch string, gc_mode string) string {
	host := pref.host_target()
	target := '${pref.normalized_os(target_os.trim_space().to_lower())}/${pref.normalized_arch(target_arch.trim_space().to_lower())}'
	host_target := '${host.os}/${host.arch}'
	if gc_mode != '' {
		return 'error: `-gc ${gc_mode}` cannot keep the Boehm GC when cross-compiling ${target} on ${host_target}: V builds the collector for the host target only, except for linux/amd64 on macOS, so the binary would run without a garbage collector. Build natively for the target, or pass `-gc none` to build without one.'
	}
	return 'warning: cross-compiling ${target} on ${host_target} without a garbage collector: Boehm GC is built for the host target only, except for linux/amd64 on macOS. Build natively for the target to keep it, or pass `-gc none` to silence this warning.'
}

fn apply_v_gc_mode(gc_mode string, disable_gc bool, mut user_defines []string, mut compile_values map[string]string) ! {
	for define in v_gc_mode_defines(gc_mode, disable_gc)! {
		record_user_define(mut user_defines, mut compile_values, define)
	}
	if v_gc_prefers_platform_cc(user_defines) {
		// Omitting THREAD_LOCAL_ALLOC only affects a collector compiled from source,
		// so build that one. The prebuilt archives keep whatever they were built with
		// (Linux and macOS with thread-local allocation, Windows without).
		record_user_define(mut user_defines, mut compile_values, 'use_bundled_libgc')
	}
}

fn v_gc_prefers_platform_cc(user_defines []string) bool {
	return 'gcboehm' in user_defines && 'no_gc_thread_local_alloc' in user_defines
		&& 'dynamic_boehm' !in user_defines
}

fn v_missing_bundled_gc_library(flags []string, vroot string) ?string {
	lexical_root := os.norm_path(os.abs_path(os.join_path(vroot, 'thirdparty', 'tcc', 'lib')))
	root := os.real_path(os.join_path(os.real_path(vroot), 'thirdparty', 'tcc', 'lib'))
	for index in c_link_input_indices(flags) {
		path := flags[index]
		canonical := os.join_path(os.real_path(os.dir(path)), os.file_name(path))
		lexical := os.norm_path(os.abs_path(path))
		if (canonical in [os.join_path(root, 'libgc.a'), os.join_path(root, 'libgc.dylib')]
			|| lexical in [os.join_path(lexical_root, 'libgc.a'),
				os.join_path(lexical_root, 'libgc.dylib')])
			&& !os.is_file(path) {
			return path
		}
	}
	return none
}

fn v_missing_gc_library_message(path string) string {
	return 'builder error:
==================
Boehm GC library `${path}` was not found.
Reinstall V to restore its bundled libraries, or pass `-d use_bundled_libgc` to build GC from source.
To compile without garbage collection, pass `-gc none`.'
}
