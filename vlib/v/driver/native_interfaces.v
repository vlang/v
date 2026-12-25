module driver

import os
import crypto.sha256
import v.cmdexec
import v.flat
import v.gen.c as cgen
import v.modulecache
import v.pref
import v.tempname

// These shipped interfaces declare ABI types and inline helpers only. Their
// implementations and mutable library state belong to the separate #flag objects.
// This contract is explicit; V never opens a C header to infer its ownership.
fn v_web_native_interface(path string, vroot string) bool {
	root := os.real_path(vroot)
	public_headers := os.join_path(root, 'thirdparty', 'mbedtls', 'include') + os.path_separator
	if path.starts_with(public_headers) && path.ends_with('.h') { return true }
	return path in [
		os.real_path(os.join_path(root, 'vlib', 'net', 'mbedtls', 'mbedtls_helpers.h')),
		os.real_path(os.join_path(root, 'vlib', 'net', 'mbedtls', 'mbedtls_threading.h')),
		os.real_path(os.join_path(root, 'vlib', 'os', 'fd_poll.h')),
		os.real_path(os.join_path(root, 'vlib', 'v', 'cmdexec', 'cmdexec_poll.h')),
	]
}

// The Windows runtime interfaces contain declarations and helpers without
// shared native storage. Require their reviewed bytes and a compiler manifest.
const windows_native_interface_digests = {
	'vlib/builtin/core_windows.h':             'fc10573182f1bcb809b79a3e3296e36a6e83450228ab363bdf6fd093b74e645f'
	'vlib/builtin/segfault_handler_windows.h': 'ab174895ab54c5995c952e74064e6c90b8bb6578d001fd4caee6e938013506d8'
	'vlib/time/ticks_windows_api.h':           '25ad27919b46ef25ca2bf40a0a4d538335f33b6f43e8ec0ccf26b02ca924211c'
	'vlib/time/zoneinfo_windows.h':            '31da4392386db279350c4973b0ab42ae0434968ed23f78ace514296ba4731379'
}

fn v_windows_native_interface(path string, vroot string) bool {
	prefix := os.real_path(vroot) + os.path_separator
	if !path.starts_with(prefix) { return false }
	relative := path[prefix.len..].replace('\\', '/')
	expected := windows_native_interface_digests[relative] or { return false }
	return (v_file_sha256_hex(path) or { return false }) == expected
}

// v_parallel_c_stateless_headers are the shipped headers that `-parallel-cc` can repeat
// in every C unit: they contain only declarations, macros and static functions, without
// static variables or external definitions. This contract is explicit; V never opens a
// header to infer it. Review a header for mutable storage before adding it here.
const v_parallel_c_stateless_headers = [
	'vlib/builtin/core_windows.h',
	'vlib/builtin/segfault_handler_windows.h',
	'vlib/builtin/alloc_fastpaths.h',
	'vlib/builtin/track_heap_checks.h',
	'vlib/builtin/track_heap_decls.h',
	'vlib/crypto/rand/internal/getrandom_linux.h',
	'vlib/net/afunix.h',
	'vlib/net/ifaddrs_linux.h',
	'vlib/net/ipv6_v6only.h',
	'vlib/net/mbedtls/mbedtls_helpers.h',
	'vlib/net/mbedtls/mbedtls_threading.h',
	'vlib/os/fd_poll.h',
	'vlib/time/ticks_windows_api.h',
	'vlib/time/zoneinfo_windows.h',
	'vlib/v/cmdexec/cmdexec_poll.h',
	'vlib/v/driver/native_object_cache.h',
	'vlib/v/pthread_helper.h',
]

// v_parallel_c_stateless_include reports whether the quoted `#include` argument names a
// header of v_parallel_c_stateless_headers in this V installation.
fn v_parallel_c_stateless_include(argument string, vroot string) bool {
	// A Windows path can name the header with `\` as well (`D:\v\vlib\os/fd_poll.h`).
	normalized := argument.replace('\\', '/')
	if normalized.len < 2 || !normalized.starts_with('"') || !normalized.ends_with('"') {
		return false
	}
	path := normalized[1..normalized.len - 1]
	if !v_parallel_c_stateless_headers.any(path.ends_with('/' + it)) { return false }
	root := vroot.replace('\\', '/').trim_right('/')
	if v_parallel_c_stateless_headers.any(path == root + '/' + it) { return true }
	// `@DIR` and `@VMODROOT` can spell a symlinked V directory differently from `vroot`.
	if !os.is_abs_path(path) { return false }
	real_path := os.real_path(path).replace('\\', '/')
	real_root := os.real_path(vroot).replace('\\', '/').trim_right('/')
	return v_parallel_c_stateless_headers.any(real_path == real_root + '/' + it)
}

// A TinyCC build cannot reliably diagnose date/time macros. Its interface
// contract is limited to this audited bundled snapshot, hashed as opaque bytes.
// Audited against the bundled snapshot, including the Termux CHAR_BIT guard (#31477).
// The two stateless poll interfaces have independently reviewed content pins;
// changing any of the 100 inputs requires an ownership and determinism review.
fn v_pinned_web_native_interfaces(vroot string) bool {
	mut digests := map[string]string{}
	return v_pinned_web_native_interfaces_digests(vroot, mut digests)
}

// v_pinned_web_native_interfaces_digests is v_pinned_web_native_interfaces that also
// records the digest of every file it hashes in `digests`.
fn v_pinned_web_native_interfaces_digests(vroot string, mut digests map[string]string) bool {
	return v_pinned_web_native_interfaces_digests_cached(vroot, mut digests, '')
}

// v_pinned_web_native_interfaces_digests_cached is v_pinned_web_native_interfaces_digests
// that takes the digests of the snapshot from a record in `digest_cache_dir` while the
// files are unchanged: hashing all of its 2.4 MB took several ms of every build.
fn v_pinned_web_native_interfaces_digests_cached(vroot string, mut digests map[string]string, digest_cache_dir string) bool {
	root := os.real_path(vroot)
	mut paths := os.walk_ext(os.join_path(root, 'thirdparty', 'mbedtls', 'include'), '',
		hidden: true
	)
	paths << [os.join_path(root, 'vlib', 'net', 'mbedtls', 'mbedtls_helpers.h'),
		os.join_path(root, 'vlib', 'net', 'mbedtls', 'mbedtls_threading.h')]
	paths.sort()
	recorded := modulecache.cached_resolved_file_digests(digest_cache_dir, 'pinned-native-interfaces',
		paths) or { map[string]string{} }
	mut parts := []string{cap: paths.len}
	for path in paths {
		digest := recorded[path] or { v_file_sha256_hex(path) or { return false } }
		digests[path] = digest
		name := path[root.len + 1..].replace('\\', '/')
		parts << name + '\x00' + digest
	}
	if sha256.hexhash(parts.join('\n')) != '24225f34119f686830336cbaa5973b03aac577773a2514e4cc4f504801ee4fc0' {
		return false
	}
	poll_path := os.join_path(root, 'vlib', 'os', 'fd_poll.h')
	poll := v_file_sha256_hex(poll_path) or { return false }
	digests[poll_path] = poll
	if poll != 'e28d43dfd4e168608ab643d8e997599ff1d3f4096e1a72639b5f5e65baf307a5' {
		return false
	}
	cmdexec_poll_path := os.join_path(root, 'vlib', 'v', 'cmdexec', 'cmdexec_poll.h')
	cmdexec_poll := v_file_sha256_hex(cmdexec_poll_path) or { return false }
	digests[cmdexec_poll_path] = cmdexec_poll
	return cmdexec_poll == '84e10482377fb00a9b9e7705dea55d3797a07d2f7df459be2886b7933ab31e90'
}

// These compiler-shipped headers declare inline helpers over system types only:
// `pthread_helper.h` (pthread wrappers whose out-of-line copies `v.workers` links
// from the separate `pthread_helper.o` #flag object) and `cmdexec_poll.h` (a
// `poll` wrapper) and the Linux getrandom wrapper used by net.websocket.
// No cached unit owns native state through them. Like the
// mbedTLS contract above, this one is explicit: V never opens a header to infer it.
// The digests pin their audited content for TinyCC, which cannot diagnose
// date/time macros (see v_pinned_web_native_interfaces). Editing a header keeps
// the fallback with TinyCC until its ownership and determinism are reviewed and
// its digest is updated.
const v_compiler_native_interfaces = {
	'vlib/crypto/rand/internal/getrandom_linux.h': '35509072de889e8606a94ba0e25f4d7663d239216c7dd46ab018a0dfacb76a46'
	'vlib/v/pthread_helper.h':                     '9ae3ff4201f3d0f224eb6522710d09a1424456d0caa6e9e37f2a75a5a41a74ae'
	'vlib/v/cmdexec/cmdexec_poll.h':               '84e10482377fb00a9b9e7705dea55d3797a07d2f7df459be2886b7933ab31e90'
}

fn v_compiler_native_interface_path(vroot string, relative string) string {
	return os.real_path(os.join_path(os.real_path(vroot), ...relative.split('/')))
}

fn v_compiler_native_interface(path string, vroot string) bool {
	for relative, _ in v_compiler_native_interfaces {
		if path == v_compiler_native_interface_path(vroot, relative) { return true }
	}
	return false
}

// v_pinned_compiler_native_interfaces reports whether every header of
// v_compiler_native_interfaces still has its audited content.
fn v_pinned_compiler_native_interfaces(vroot string) bool {
	mut digests := map[string]string{}
	return v_pinned_compiler_native_interfaces_digests(vroot, mut digests)
}

fn v_pinned_compiler_native_interfaces_digests(vroot string, mut digests map[string]string) bool {
	for relative, expected in v_compiler_native_interfaces {
		path := v_compiler_native_interface_path(vroot, relative)
		digest := digests[path] or {
			v_file_sha256_hex(path) or { return false }
		}
		if digest != expected {
			return false
		}
		digests[path] = digest
	}
	return true
}

fn v_native_interface_configuration_override(value string) bool {
	return value.contains('MBEDTLS_CONFIG_FILE') || value.contains('MBEDTLS_USER_CONFIG_FILE')
		|| value.contains('MBEDTLS_PSA_CRYPTO_CONFIG')
		|| value.contains('MBEDTLS_PSA_CRYPTO_USER_CONFIG_FILE')
}

fn v_native_interface_suppresses_date_time(flag string) bool {
	return flag in ['-w', '--no-warnings'] || flag.starts_with('-Wno-')
}

fn v_native_interface_diagnostic_flags(flags []string) []string {
	mut result := []string{cap: flags.len}
	mut i := 0
	for i < flags.len {
		flag := flags[i]
		if v_native_interface_suppresses_date_time(flag)
			|| (flag.starts_with('-Xclang=')
				&& v_native_interface_suppresses_date_time(flag.all_after('='))) {
			i++
			continue
		}
		if flag in ['-Xclang', '-Xpreprocessor'] && i + 1 < flags.len
			&& v_native_interface_suppresses_date_time(flags[i + 1]) {
			i += 2
			continue
		}
		result << flag
		if c_flag_consumes_next_operand(flag) && i + 1 < flags.len {
			i++
			result << flags[i]
		}
		i++
	}
	return result
}

// The dependency parser preserves the compiler's lookup spelling of each input.
// Exclude the temporary probe by real path, not by its spelling: otherwise a
// Windows slash change (or a redundant path component) leaves a deleted file
// in every module's manifest. Keep the original spelling of the real headers.
fn v_native_interface_manifest_files(files []string, probe string) []string {
	probe_real := os.real_path(probe)
	return files.filter(os.real_path(it) != probe_real)
}

fn v_native_interface_closure(a &flat.FlatAst, prefs &pref.Preferences, user_flags []string, compiler string, native_inputs &cgen.CacheNativeInputs) V3NativeInputClosure {
	mut stats := CObjectCacheStats{}
	return v_native_interface_closure_cached(a, prefs, user_flags, compiler, native_inputs, '', mut
		stats)
}

// v_native_interface_closure_cached is v_native_interface_closure that takes the
// digests of the pinned interfaces from `digest_cache_dir` while they are unchanged.
fn v_native_interface_closure_cached(a &flat.FlatAst, prefs &pref.Preferences, user_flags []string, compiler string, native_inputs &cgen.CacheNativeInputs, digest_cache_dir string, mut stats CObjectCacheStats) V3NativeInputClosure {
	mut result := v_native_input_closure(native_inputs)
	if result.unassignable == '' { return result }
	tinycc := c_object_compiler_is_tinycc(compiler, mut stats)
	mut uses_web_interfaces := false
	mut uses_compiler_interfaces := false
	for paths in native_inputs.module_inputs.values() {
		for path in paths {
			if native_inputs.macro_paths[path] { return result }
			if !native_inputs.native_paths[path] { continue }
			if v_compiler_native_interface(path, prefs.vroot) {
				uses_compiler_interfaces = true
			} else if v_web_native_interface(path, prefs.vroot) {
				uses_web_interfaces = true
			} else if tinycc || !v_windows_native_interface(path, prefs.vroot) {
				return result
			}
		}
	}
	if tinycc && uses_web_interfaces
		&& !v_pinned_web_native_interfaces_digests_cached(prefs.vroot, mut result.digests,
			digest_cache_dir) {
		return result
	}
	if tinycc && uses_compiler_interfaces
		&& !v_pinned_compiler_native_interfaces_digests(prefs.vroot, mut result.digests) {
		return result
	}
	for node in a.nodes {
		if node.kind == .directive && node.value in ['define', 'undef']
			&& v_native_interface_configuration_override(node.typ_text()) {
			return result
		}
	}
	mut flags := user_flags.clone()
	flags << cgen.cache_directive_flags(a, prefs.vroot, prefs.target, prefs.compile_values)
	// The ownership contract covers the bundled configuration. An alternate
	// configuration can inject arbitrary native storage or implementation code.
	for flag in flags {
		if v_native_interface_configuration_override(flag)
			|| flag.starts_with('@') || flag.starts_with('-Wp,')
			|| flag.starts_with('--config') || flag.starts_with('-specs')
			|| flag.starts_with('--specs') || flag.starts_with('-include-pch') {
			return result
		}
	}
	for name in ['MBEDTLS_CONFIG_FILE', 'MBEDTLS_USER_CONFIG_FILE', 'MBEDTLS_PSA_CRYPTO_CONFIG',
		'MBEDTLS_PSA_CRYPTO_CONFIG_FILE', 'MBEDTLS_PSA_CRYPTO_USER_CONFIG_FILE'] {
		if os.getenv(name) != '' { return result }
	}
	path := os.join_path(os.real_path(os.vtmp_dir()), 'v_native_interfaces_${tempname.unique_token()}.c')
	defer { os.rm(path) or {} }
	probe := cgen.cache_native_dependency_directives(a, prefs.vroot, flags, prefs.target)
	checked_probe := if tinycc {
		probe
	} else {
		'#pragma GCC poison __DATE__ __TIME__ __TIMESTAMP__\n' + probe
	}
	os.write_file(path, checked_probe) or { return result }
	mut args := c_object_compile_flags(flags)
	if tinycc {
		// Match the resource include paths used to compile native objects.
		// Otherwise a system header may fail to find stddef.h during -M.
		bundled_tcc := os.join_path(prefs.vroot, 'thirdparty', 'tcc', 'tcc.exe')
		// Match the SDK chosen for the actual macOS TCC object build.
		// Without it, -M can resolve a different system header tree.
		sdk_root := if prefs.normalized_target_os() == 'macos' && os.user_os() == 'macos' {
			macos_sdk_root()
		} else {
			''
		}
		args << v_tcc_object_compile_flags(prefs.vroot, compiler, bundled_tcc,
			os.is_file(bundled_tcc), prefs.normalized_target_os(), sdk_root)
	}
	deps := if tinycc {
		// Suppress warnings only for the dependency manifest, whose parser expects
		// compiler-produced dependency data without interleaved diagnostics.
		c_object_dependencies(compiler, [...args, '-x', 'c', '-w'], path)
	} else {
		// -M does not expand macros in ordinary code. Let the selected C
		// preprocessor validate them too, discarding its output without inspecting it.
		// -w also suppresses -Werror=date-time, including in forced headers
		// processed before the poison pragma in the probe itself.
		depfile := path + '.d'
		defer { os.rm(depfile) or {} }
		mut check_args := v_native_interface_diagnostic_flags(args)
		check_args << ['-x', 'c', '-Werror=date-time', '-E', '-MD', '-MF', depfile, '-MT', 'v3cache',
			'-o', os.path_devnull, path]
		checked := cmdexec.run(compiler, check_args)
		if checked.exit_code != 0 { return result }
		c_object_dependencies_from_output(os.read_file(depfile) or { '' }, path)
	}
	if deps.used_fallback { return result }
	// A fresh compiler manifest captures nested includes and current search-path
	// choices. Every cached unit sees these interfaces, so all depend on it.
	result.inputs['__v_c_flags__'] << v_native_interface_manifest_files(deps.files, path)
	result.unassignable = ''
	return result
}
