module pref

import os

// target_from is the single validator behind `-os`/`-arch` and the file suffix
// checks, so an unsupported value has to fail naming the value the user gave.
fn test_target_from_rejects_unsupported_os_and_arch_values() {
	if _ := target_from('plan9', 'amd64') {
		assert false, 'plan9 was accepted as a target OS'
	} else {
		assert err.msg() == 'unsupported target OS `plan9`'
	}
	if _ := target_from('linux', 'mips') {
		assert false, 'mips was accepted as a target architecture'
	} else {
		assert err.msg() == 'unsupported target architecture `mips`'
	}
	if _ := target_from('emscripten', 'arm64') {
		assert false, 'emscripten/arm64 was accepted'
	} else {
		assert err.msg() == 'target OS `wasm32_emscripten` requires architecture `wasm32`'
	}
	// The option values are trimmed and case folded before they are matched.
	trimmed := target_from(' WIN32 ', ' X64 ') or { panic(err) }
	assert trimmed.os == 'windows'
	assert trimmed.arch == 'amd64'
}

// A `#flag`/`#include` target prefix uses the same alias table as `-os`/`-arch`,
// so `darwin` and `x86_64` have to be recognized there too.
fn test_directive_target_prefixes_accept_the_os_and_arch_aliases() {
	for name in ['windows', 'linux', 'freebsd', 'openbsd', 'netbsd', 'dragonfly', 'android', 'termux',
		'ios', 'solaris', 'qnx', 'haiku', 'serenity', 'vinix', 'wasm32_emscripten'] {
		assert directive_target_os(name) or { '' } == name, name
	}
	assert directive_target_os('darwin') or { '' } == 'macos'
	assert directive_target_os('mac') or { '' } == 'macos'
	assert directive_target_os('win32') or { '' } == 'windows'
	assert directive_target_os('emscripten') or { '' } == 'wasm32_emscripten'
	for name in ['amd64', 'tcc', 'c', '', 'plan9', 'wasm32'] {
		assert directive_target_os(name) == none, name
	}
	for name in ['amd64', 'arm64', 'x86', 'arm32', 'riscv32', 'riscv64', 'ppc', 'ppc64', 'ppc64le',
		's390x', 'loongarch64', 'mips64le', 'sparc64', 'wasm32'] {
		assert directive_target_arch(name) or { '' } == name, name
	}
	for alias, canonical in {
		'x64':     'amd64'
		'x86_64':  'amd64'
		'aarch64': 'arm64'
		'i386':    'x86'
		'arm':     'arm32'
		'rv32':    'riscv32'
		'rv64':    'riscv64'
		'powerpc': 'ppc'
		'mips64':  'mips64le'
		'wasm':    'wasm32'
	} {
		assert directive_target_arch(alias) or { '' } == canonical, alias
	}
	for name in ['linux', 'c', 'js', 'native', '', 'unknown'] {
		assert directive_target_arch(name) == none, name
	}
}

// `-c-extensions` selects an extension mode, not a C standard: the two value
// sets must stay separate.
fn test_c_extensions_is_valid_accepts_only_the_extension_modes() {
	for value in c_extension_values() {
		assert c_extensions_is_valid(value), value
		assert c_extensions_is_valid(value.to_upper()), value
	}
	assert !c_extensions_is_valid('')
	assert !c_extensions_is_valid('gnu11')
	assert !c_extensions_is_valid('c11')
}

// The target policy for capturing closures has one documented exception:
// MIPS64LE has no thunk bytes for a capture context.
fn test_target_supports_capturing_closures_except_on_mips64le() {
	for arch in ['amd64', 'arm64', 'x86', 'arm32', 'riscv32', 'riscv64', 'ppc', 'wasm32', 's390x'] {
		assert target_supports_capturing_closures(target_from('linux', arch) or { panic(err) }), arch
	}
	assert !target_supports_capturing_closures(target_from('linux', 'mips64le') or { panic(err) })
}

fn test_preferences_report_the_selected_target() {
	mut prefs := new_preferences()
	host := host_target()
	assert prefs.normalized_target_arch() == host.arch
	assert !prefs.is_cross_target()
	other_arch := if host.arch == 'amd64' { 'arm64' } else { 'amd64' }
	prefs.target = target_from(host.os, other_arch) or { panic(err) }
	assert prefs.normalized_target_arch() == other_arch
	assert prefs.is_cross_target()
	other_os := if host.os == 'windows' { 'linux' } else { 'windows' }
	prefs.target = target_from(other_os, host.arch) or { panic(err) }
	assert prefs.is_cross_target()
}

// `-path` roots and the two module sources: vlib always comes first, then every
// entry of the $VMODULES list, which is path-delimited like PATH.
fn test_installed_module_roots_lists_vlib_and_the_vmodules_list() {
	previous := os.getenv_opt('VMODULES')
	defer {
		if value := previous {
			os.setenv('VMODULES', value, true)
		} else {
			os.unsetenv('VMODULES')
		}
	}
	mut prefs := new_preferences()
	prefs.vroot = os.join_path('toolchain')
	os.setenv('VMODULES', 'first${os.path_delimiter}second', true)
	assert prefs.installed_module_roots() == [
		os.join_path_single(prefs.vroot, 'vlib'),
		'first',
		'second',
	]
	// Empty list entries name no directory and are dropped.
	os.setenv('VMODULES', 'first${os.path_delimiter}${os.path_delimiter}second', true)
	assert prefs.installed_module_roots() == [
		os.join_path_single(prefs.vroot, 'vlib'),
		'first',
		'second',
	]
	// Without $VMODULES the platform default is the one module directory.
	os.unsetenv('VMODULES')
	assert prefs.installed_module_roots() == [
		os.join_path_single(prefs.vroot, 'vlib'),
		os.vmodules_dir(),
	]
}

// `@vlib` imports live below the vlib directory of the V root.
fn test_get_vlib_module_path_maps_dotted_imports_below_vlib() {
	mut prefs := new_preferences()
	prefs.vroot = @VMODROOT
	builtin := prefs.get_vlib_module_path('builtin')
	assert builtin == os.join_path(@VMODROOT, 'vlib', 'builtin')
	assert os.is_dir(builtin)
	assert prefs.get_vlib_module_path('v.pref') == os.join_path(@VMODROOT, 'vlib', 'v', 'pref')
}

// $VEXE is what the driver hands to child tools; without it the running
// executable is the compiler.
fn test_vexe_path_follows_the_vexe_environment() {
	previous := os.getenv_opt('VEXE')
	defer {
		if value := previous {
			os.setenv('VEXE', value, true)
		} else {
			os.unsetenv('VEXE')
		}
	}
	os.setenv('VEXE', @VEXE, true)
	assert vexe_path() == os.real_path(@VEXE)
	os.unsetenv('VEXE')
	assert vexe_path() != ''
}

// The macOS driver transports the caller's VEXE/VCHILD out of band; the
// environment it builds for a child has to put the caller values back and hide
// every transport variable.
fn test_macos_caller_environment_restores_visible_values() {
	names := ['VEXE', 'VCHILD', 'V_MACOS_V3_CALLER_VEXE', 'V_MACOS_V3_CALLER_VEXE_PRESENT',
		'V_MACOS_V3_CALLER_VCHILD', 'V_MACOS_V3_CALLER_VCHILD_PRESENT']
	saved := names.map(os.getenv_opt(it))
	defer {
		for i, name in names {
			if value := saved[i] {
				os.setenv(name, value, true)
			} else {
				os.unsetenv(name)
			}
		}
	}
	os.setenv('V_MACOS_V3_CALLER_VEXE_PRESENT', '1', true)
	os.setenv('V_MACOS_V3_CALLER_VCHILD_PRESENT', '1', true)
	os.setenv('V_MACOS_V3_CALLER_VEXE', 'C:/caller/v.exe', true)
	os.setenv('V_MACOS_V3_CALLER_VCHILD', 'C:/caller/vchild.exe', true)
	os.setenv('VEXE', 'C:/private/v.exe', true)
	os.setenv('VCHILD', 'C:/private/vchild.exe', true)
	environment := macos_v_caller_environment()
	assert environment['VEXE'] == 'C:/caller/v.exe'
	assert environment['VCHILD'] == 'C:/caller/vchild.exe'
	for name in macos_v_private_environment_names {
		assert name !in environment, name
	}
	// A marker of `0` says the caller did not have the variable at all.
	os.setenv('V_MACOS_V3_CALLER_VEXE_PRESENT', '0', true)
	without_vexe := macos_v_caller_environment()
	assert 'VEXE' !in without_vexe
	assert without_vexe['VCHILD'] == 'C:/caller/vchild.exe'
}

// A `-cc` value is TinyCC by its file name, or by the version banner of the
// executable it resolves to. A caller that already asked for versions passes
// them in, keyed by the resolved path, and they replace the `--version` run.
fn test_ccompiler_identity_reads_names_and_known_versions() {
	assert ccompiler_is_tinycc('tcc')
	assert ccompiler_is_tinycc('TCC.EXE')
	assert !ccompiler_is_tinycc('distcc')
	assert !ccompiler_is_tinycc('notcc')
	root := os.join_path(os.vtmp_dir(), 'v_pref_cc_identity_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	fake := os.join_path_single(root, 'cc')
	os.write_file(fake, 'not a real compiler') or { panic(err) }
	os.chmod(fake, 0o700) or { panic(err) }
	resolved := os.real_path(fake)
	assert ccompiler_is_tinycc_knowing(fake, {
		resolved: os.Result{
			output: 'tcc version 0.9.27'
		}
	})
	assert !ccompiler_is_tinycc_knowing(fake, {
		resolved: os.Result{
			output: 'clang version 19.1.7'
		}
	})
}

// TinyCC and MSVC cannot assemble a preprocessed `.S` file; a GCC or Clang
// driver can. The assembler search returns one of the latter when it exists.
fn test_ccompiler_can_assemble_trusts_only_known_assemblers() {
	for name in ['tcc', 'TCC.EXE', 'cl', 'cl.exe', 'msvc'] {
		assert !ccompiler_can_assemble(name), name
	}
	assert !ccompiler_can_assemble('definitely-not-a-compiler-${os.getpid()}')
	for candidate in ['gcc', 'clang', 'cc'] {
		if path := os.find_abs_path_of_executable(candidate) {
			assert ccompiler_can_assemble(path), candidate
			assert find_system_assembler() != none
			return
		}
	}
}

// A pkg-config condition succeeds only when pkg-config finds every package; a
// malformed query is rejected before anything runs, and a successful query is
// recorded for the module cache.
fn test_comptime_pkgconfig_value_reports_only_successful_queries() {
	assert !comptime_pkgconfig_value('')
	assert !comptime_pkgconfig_value("'unterminated")
	assert !comptime_pkgconfig_value('v-nonexistent-pkg-${os.getpid()}')
	$if !windows {
		root := os.join_path(os.vtmp_dir(), 'v_pref_pkgconfig_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root) or { panic(err) }
		defer {
			os.rmdir_all(root) or {}
		}
		fake := os.join_path_single(root, 'pkg-config')
		os.write_file(fake, '#!/bin/sh\nexit 0\n') or { panic(err) }
		os.chmod(fake, 0o700) or { panic(err) }
		old_path := os.getenv('PATH')
		defer {
			os.setenv('PATH', old_path, true)
		}
		os.setenv('PATH', root + os.path_delimiter + old_path, true)
		name := 'v3-fake-pkgconfig-${@LINE}'
		assert comptime_pkgconfig_value(name)
		assert pkgconfig_condition_may_be_evaluated(name)
	}
}

// A project manifest may require a production build of V; a compiler built
// without -prod has to reject it, and a plain project stays accepted.
fn test_check_vprod_requirement_requires_a_prod_compiler() {
	root := os.join_path(os.vtmp_dir(), 'v_pref_vprod_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path_single(root, 'main.v')
	os.write_file(src, 'fn main() {}\n') or { panic(err) }
	manifest := os.join_path_single(root, 'v.mod')
	os.write_file(manifest, "Module { name: 'needs_prod' require_vprod: true }\n") or {
		panic(err)
	}
	$if prod {
		// A -prod compiler satisfies the requirement.
		check_vprod_requirement(src)!
		check_vprod_requirement(root)!
	} $else {
		mut messages := []string{}
		check_vprod_requirement(src) or { messages << err.msg() }
		assert messages.len == 1
		assert messages[0].contains('require_vprod')
		assert messages[0].contains(manifest)
		// The input may also be a directory.
		check_vprod_requirement(root) or { messages << err.msg() }
		assert messages.len == 2
		os.write_file(manifest, "Module { name: 'plain' }\n") or { panic(err) }
		check_vprod_requirement(src)!
	}
}

const pref_flags_listing_files = ['plain.v', 'guest_windows.v', 'guest_linux.v', 'arch_amd64.v',
	'arch_arm64.v', 'feat_d_foo.v', 'feat_notd_foo.v', 'script.js.v', 'member_test.v',
	'member_windows_test.v', 'member_test.c.v', 'member_d_foo_test.v', 'member_notd_foo_test.v']

fn pref_flags_fixture_dir(tag string, names []string) string {
	dir := os.join_path(os.vtmp_dir(), 'v_pref_flags_${tag}_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir) or { panic(err) }
	for name in names {
		os.write_file(os.join_path_single(dir, name), 'module sample\n') or { panic(err) }
	}
	return dir
}

// The public `-os`-taking wrappers must agree with the explicit-target
// functions: platform suffixes, `-d` defines, backend suffixes and tests all
// follow the target they are handed.
fn test_public_file_listing_wrappers_select_for_the_given_target() {
	dir := pref_flags_fixture_dir('listing', pref_flags_listing_files)
	defer {
		os.rmdir_all(dir) or {}
	}
	windows := get_v_files_from_dir(dir, ['foo'], 'windows').map(os.base(it))
	assert 'plain.v' in windows
	assert 'guest_windows.v' in windows
	assert 'guest_linux.v' !in windows
	assert 'feat_d_foo.v' in windows
	assert 'feat_notd_foo.v' !in windows
	assert 'script.js.v' !in windows
	assert 'member_test.v' !in windows
	assert ('arch_amd64.v' in windows) == (host_arch() == 'amd64')
	assert ('arch_arm64.v' in windows) == (host_arch() == 'arm64')
	linux := get_v_files_from_dir(dir, [], 'linux').map(os.base(it))
	assert 'guest_linux.v' in linux
	assert 'guest_windows.v' !in linux
	assert 'feat_notd_foo.v' in linux
	assert 'feat_d_foo.v' !in linux
	// A missing or empty directory selects nothing.
	assert get_v_files_from_dir('', [], 'linux') == []
	assert get_v_files_from_dir(os.join_path_single(dir, 'missing'), [], 'linux') == []

	windows_tests := get_test_v_files_from_dir(dir, ['foo'], 'c', 'windows').map(os.base(it))
	assert 'member_test.v' in windows_tests
	assert 'member_windows_test.v' in windows_tests
	assert 'member_test.c.v' in windows_tests
	assert 'member_d_foo_test.v' in windows_tests
	assert 'member_notd_foo_test.v' !in windows_tests
	linux_tests := get_test_v_files_from_dir(dir, [], 'c', 'linux').map(os.base(it))
	assert 'member_windows_test.v' !in linux_tests
	assert 'member_test.v' in linux_tests
	assert 'member_d_foo_test.v' !in linux_tests
	assert 'member_notd_foo_test.v' in linux_tests
	js_tests := get_test_v_files_from_dir(dir, [], 'js', 'linux').map(os.base(it))
	assert 'member_test.v' in js_tests
	assert 'member_test.c.v' !in js_tests
	assert get_test_v_files_from_dir('', [], 'c', 'linux') == []
	assert get_test_v_files_from_dir(os.join_path_single(dir, 'missing'), [], 'c', 'linux') == []
}
