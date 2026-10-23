module pref

import os

fn test_native_backend_selection_uses_normalized_target_architecture() {
	for arch in ['amd64', 'x64', 'x86_64', ' AMD64 '] {
		assert native_backend_for_arch(arch) == 'amd64', arch
	}
	for arch in ['arm64', 'aarch64', ' ARM64 '] {
		assert native_backend_for_arch(arch) == 'arm64', arch
	}
	for arch in ['x86', 'arm32', 'riscv64', 'unknown'] {
		assert native_backend_for_arch(arch) == 'native', arch
	}
	assert native_backend() == native_backend_for_arch(host_arch())
}

fn test_target_from_normalizes_and_derives_platform_properties() {
	target := target_from('darwin', 'x86_64') or { panic(err) }
	assert target.os == 'macos'
	assert target.arch == 'amd64'
	assert target.abi == 'darwin'
	assert target.endian == 'little'
	assert target.pointer_bits == 64
	assert target.object_format == 'macho'
	mut prefs := new_preferences()
	prefs.target = target
	assert prefs.comptime_platform() == 'amd64'

	wasm_target := target_from('emscripten', 'wasm32') or { panic(err) }
	assert wasm_target.pointer_bits == 32
	assert wasm_target.object_format == 'wasm'
	if _ := target_from('emscripten', 'arm64') {
		assert false
	} else {
		assert true
	}

	termux_target := target_from('termux', 'aarch64') or { panic(err) }
	assert termux_target.os == 'termux'
	assert termux_target.arch == 'arm64'
	assert termux_target.abi == 'android'
	assert termux_target.object_format == 'elf'
	prefs.target = termux_target
	assert prefs.comptime_platform() == 'arm64'
}

fn test_native_arch_aliases_normalize_to_supported_targets() {
	assert target_from('linux', 'i386')!.arch == 'x86'
	assert target_from('linux', 'aarch32')!.arch == 'arm32'
	assert target_from('linux', 'rv32')!.arch == 'riscv32'
	assert target_from('linux', 'risc-v32')!.arch == 'riscv32'
	assert target_from('linux', 'rv64')!.arch == 'riscv64'
	assert target_from('linux', 'risc-v64')!.arch == 'riscv64'
	assert target_from('linux', 's390x')!.arch == 's390x'
	assert target_from('linux', 'ppc32')!.arch == 'ppc'
	assert target_from('linux', 'powerpc')!.arch == 'ppc'
	assert target_from('linux', 'ppc64')!.arch == 'ppc64'
	assert target_from('linux', 'ppc64le')!.arch == 'ppc64le'
	assert target_from('linux', 'loongarch64')!.arch == 'loongarch64'
	assert target_from('solaris', 'sparc64')!.arch == 'sparc64'
	assert target_from('wasm32_emscripten', 'wasm')!.arch == 'wasm32'
	mut prefs := new_preferences()
	prefs.target = target_from('linux', 'i386')!
	assert prefs.comptime_platform() == 'i386'
	prefs.target = target_from('linux', 'rv64')!
	assert prefs.comptime_platform() == 'rv64'
	prefs.target = target_from('linux', 'rv32')!
	assert prefs.comptime_platform() == 'rv32'
	assert prefs.target.pointer_bits == 32
	assert prefs.target.endian == 'little'
	prefs.target = target_from('linux', 'ppc')!
	assert prefs.comptime_platform() == 'ppc'
	assert prefs.target.pointer_bits == 32
	assert prefs.target.endian == 'big'
	prefs.target = target_from('solaris', 'sparc64')!
	assert prefs.comptime_platform() == 'sparc64'
	assert prefs.target.pointer_bits == 64
	assert prefs.target.endian == 'big'
}

fn test_remaining_native_os_targets_are_supported() {
	mut prefs := new_preferences()
	for os_name in ['qnx', 'haiku', 'serenity', 'vinix'] {
		target := target_from(os_name, 'amd64') or { panic(err) }
		assert target.os == os_name
		assert target.abi == 'gnu'
		assert target.object_format == 'elf'
		prefs.target = target
		assert comptime_flag_value(prefs, os_name)
		assert comptime_flag_value(prefs, 'posix')
	}
}

fn test_comptime_flags_use_target_instead_of_host() {
	mut prefs := new_preferences()
	prefs.target = target_from('linux', 's390x') or { panic(err) }
	assert comptime_flag_value(prefs, 'linux')
	assert comptime_flag_value(prefs, 's390x')
	assert comptime_flag_value(prefs, 'x64')
	assert comptime_flag_value(prefs, 'big_endian')
	assert !comptime_flag_value(prefs, 'macos')
	assert !comptime_flag_value(prefs, 'arm64')
	assert !comptime_flag_value(prefs, 'tinyc')

	prefs.target = target_from('termux', 'arm64') or { panic(err) }
	assert comptime_flag_value(prefs, 'termux')
	assert !comptime_flag_value(prefs, 'android')
	assert comptime_flag_value(prefs, 'posix')

	prefs.target = target_from('ios', 'arm64') or { panic(err) }
	assert comptime_flag_value(prefs, 'ios')
	assert !comptime_flag_value(prefs, 'macos')
	assert comptime_flag_value(prefs, 'posix')

	prefs.target = target_from('wasm32_emscripten', 'wasm32') or { panic(err) }
	assert comptime_flag_value(prefs, 'wasm32_emscripten')
	assert comptime_flag_value(prefs, 'wasm32')
	assert !comptime_flag_value(prefs, 'linux')

	prefs.target = target_from('linux', 'rv64') or { panic(err) }
	assert comptime_flag_value(prefs, 'rv64')
	assert comptime_flag_value(prefs, 'riscv64')
	prefs.target = target_from('linux', 'rv32') or { panic(err) }
	assert comptime_flag_value(prefs, 'rv32')
	assert comptime_flag_value(prefs, 'riscv32')
	assert comptime_flag_value(prefs, 'x32')
	prefs.target = target_from('linux', 'ppc') or { panic(err) }
	assert comptime_flag_value(prefs, 'ppc')
	assert comptime_flag_value(prefs, 'x32')
	assert comptime_flag_value(prefs, 'big_endian')
	prefs.target = target_from('solaris', 'sparc64') or { panic(err) }
	assert comptime_flag_value(prefs, 'solaris')
	assert comptime_flag_value(prefs, 'sparc64')
	assert comptime_flag_value(prefs, 'x64')
	assert comptime_flag_value(prefs, 'big_endian')
	assert !comptime_flag_value(prefs, 'linux')
	prefs.target = target_from('linux', 'i386') or { panic(err) }
	assert comptime_flag_value(prefs, 'i386')
	assert comptime_flag_value(prefs, 'x86')
	assert comptime_flag_value(prefs, 'x32')
	prefs.target = target_from('linux', 'arm32') or { panic(err) }
	assert comptime_flag_value(prefs, 'arm32')
	assert comptime_flag_value(prefs, 'x32')
	prefs.target = target_from('wasm32_emscripten', 'wasm32') or { panic(err) }
	assert comptime_flag_value(prefs, 'wasm32')
	assert comptime_flag_value(prefs, 'x32')
}

fn test_debug_comptime_flag_uses_target_preferences() {
	mut prefs := new_preferences()
	assert !comptime_flag_value(prefs, 'debug')
	prefs.is_debug = true
	assert comptime_flag_value(prefs, 'debug')
}

fn test_native_int_flag_matches_ssa_width_without_changing_c_targets() {
	mut prefs := new_preferences()
	prefs.target = target_from('macos', 'arm64') or { panic(err) }
	prefs.backend = 'arm64'
	assert comptime_optional_flag_value(prefs, 'new_int')
	prefs.target = target_from('linux', 'amd64') or { panic(err) }
	for backend in ['amd64', 'x64'] {
		prefs.backend = backend
		assert comptime_optional_flag_value(prefs, 'new_int')
	}
	prefs.backend = 'c'
	assert comptime_optional_flag_value(prefs, 'new_int')
	prefs.target = target_from('linux', 'arm32') or { panic(err) }
	assert !comptime_optional_flag_value(prefs, 'new_int')
	prefs.user_defines << 'new_int'
	assert comptime_optional_flag_value(prefs, 'new_int')
}

fn test_prod_comptime_flag_uses_target_preferences() {
	mut prefs := new_preferences()
	assert !comptime_flag_value(prefs, 'prod')
	prefs.is_prod = true
	assert comptime_flag_value(prefs, 'prod')
}

fn test_c_compiler_comptime_flags_use_effective_compiler() {
	mut prefs := new_preferences()
	prefs.backend = 'c'
	prefs.ccompiler = 'clang'
	assert comptime_flag_value(prefs, 'clang')
	assert !comptime_flag_value(prefs, 'gcc')
	assert !comptime_flag_value(prefs, 'tinyc')
	prefs.ccompiler = 'gcc'
	assert comptime_flag_value(prefs, 'gcc')
	assert !comptime_flag_value(prefs, 'clang')
	prefs.ccompiler = 'tinyc'
	assert comptime_flag_value(prefs, 'tinyc')
	prefs.backend = 'arm64'
	assert comptime_flag_value(prefs, 'tinyc')
	assert !comptime_flag_value(prefs, 'gcc')
	prefs.backend = 'fastc'
	assert comptime_flag_value(prefs, 'tinyc')
	prefs.ccompiler = 'gcc'
	assert !comptime_flag_value(prefs, 'tinyc')
}

fn test_source_selection_uses_target_os_and_arch() {
	dir := os.join_path(os.vtmp_dir(), 'v_target_pref_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	for name in ['common.v', 'cpu_amd64.v', 'cpu_arm64.v', 'cpu.i386.v', 'cpu.i686.v', 'cpu.ppc.v',
		'cpu.rv32.v', 'cpu.rv64.v', 'cpu.sparc64.v', 'sys_ios.v', 'sys_linux.v', 'sys_macos.v',
		'sys_solaris.v'] {
		os.write_file(os.join_path(dir, name), 'module sample\n') or { panic(err) }
	}

	linux_arm64 := target_from('linux', 'arm64') or { panic(err) }
	mut selected := get_v_files_from_dir_for_target(dir, [], linux_arm64).map(os.base(it))
	selected.sort()
	assert selected == ['common.v', 'cpu_arm64.v', 'sys_linux.v']

	macos_amd64 := target_from('macos', 'amd64') or { panic(err) }
	selected = get_v_files_from_dir_for_target(dir, [], macos_amd64).map(os.base(it))
	selected.sort()
	assert selected == ['common.v', 'cpu_amd64.v', 'sys_macos.v']

	ios_arm64 := target_from('ios', 'arm64') or { panic(err) }
	selected = get_v_files_from_dir_for_target(dir, [], ios_arm64).map(os.base(it))
	selected.sort()
	assert selected == ['common.v', 'cpu_arm64.v', 'sys_ios.v']

	linux_riscv64 := target_from('linux', 'riscv64') or { panic(err) }
	selected = get_v_files_from_dir_for_target(dir, [], linux_riscv64).map(os.base(it))
	selected.sort()
	assert selected == ['common.v', 'cpu.rv64.v', 'sys_linux.v']

	linux_riscv32 := target_from('linux', 'riscv32') or { panic(err) }
	selected = get_v_files_from_dir_for_target(dir, [], linux_riscv32).map(os.base(it))
	selected.sort()
	assert selected == ['common.v', 'cpu.rv32.v', 'sys_linux.v']

	linux_ppc := target_from('linux', 'ppc') or { panic(err) }
	selected = get_v_files_from_dir_for_target(dir, [], linux_ppc).map(os.base(it))
	selected.sort()
	assert selected == ['common.v', 'cpu.ppc.v', 'sys_linux.v']

	solaris_sparc64 := target_from('solaris', 'sparc64') or { panic(err) }
	selected = get_v_files_from_dir_for_target(dir, [], solaris_sparc64).map(os.base(it))
	selected.sort()
	assert selected == ['common.v', 'cpu.sparc64.v', 'sys_solaris.v']

	linux_x86 := target_from('linux', 'x86') or { panic(err) }
	selected = get_v_files_from_dir_for_target(dir, [], linux_x86).map(os.base(it))
	selected.sort()
	assert selected == ['common.v', 'cpu.i386.v', 'cpu.i686.v', 'sys_linux.v']
}

fn test_source_selection_excludes_tests_whose_stem_ends_in_d() {
	dir := os.join_path(os.vtmp_dir(), 'v_test_source_pref_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	for name in ['common.v', 'read_test.v', 'readhdf5_test.v', 'three_d_test.v'] {
		os.write_file(os.join_path(dir, name), 'module sample\n') or { panic(err) }
	}

	selected := get_v_files_from_dir_for_target(dir, ['test'], host_target()).map(os.base(it))
	assert selected == ['common.v']
	assert get_test_v_files_from_dir_for_target(dir, ['test'], 'c', host_target()).map(os.base(it)) == [
		'read_test.v',
		'readhdf5_test.v',
		'three_d_test.v',
	]
}

fn test_termux_source_selection_keeps_android_common_files_distinct() {
	dir := os.join_path(os.vtmp_dir(), 'v_termux_target_pref_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	for name in ['platform_default.c.v', 'platform_android.c.v', 'platform_android_outside_termux.c.v',
		'platform_termux.c.v'] {
		os.write_file(os.join_path(dir, name), 'module sample\n') or { panic(err) }
	}

	termux := target_from('termux', 'arm64') or { panic(err) }
	mut selected := get_v_files_from_dir_for_target(dir, [], termux).map(os.base(it))
	selected.sort()
	assert selected == ['platform_android.c.v', 'platform_termux.c.v']

	android := target_from('android', 'arm64') or { panic(err) }
	selected = get_v_files_from_dir_for_target(dir, [], android).map(os.base(it))
	selected.sort()
	assert selected == ['platform_android.c.v', 'platform_android_outside_termux.c.v']

	linux := target_from('linux', 'arm64') or { panic(err) }
	selected = get_v_files_from_dir_for_target(dir, [], linux).map(os.base(it))
	assert selected == ['platform_default.c.v']
}

fn test_emscripten_source_and_test_selection_is_target_specific() {
	dir := os.join_path(os.vtmp_dir(), 'v_emscripten_target_pref_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	for name in ['feature_d_wasm32_emscripten.c.v', 'feature_notd_wasm32_emscripten.c.v',
		'runtime_default.c.v', 'runtime_wasm32_emscripten.c.v'] {
		os.write_file(os.join_path(dir, name), 'module sample\n') or { panic(err) }
	}

	wasm := target_from('wasm32_emscripten', 'wasm32') or { panic(err) }
	assert get_v_files_from_dir_for_target(dir, ['wasm32_emscripten'], wasm).map(os.base(it)) == [
		'feature_d_wasm32_emscripten.c.v',
		'runtime_wasm32_emscripten.c.v',
	]
	assert is_test_file_for_platform('/tmp/runtime_wasm32_emscripten_test.v', 'c', wasm)

	linux := target_from('linux', 'amd64') or { panic(err) }
	assert get_v_files_from_dir_for_target(dir, [], linux).map(os.base(it)) == [
		'feature_notd_wasm32_emscripten.c.v',
		'runtime_default.c.v',
	]
	assert !is_test_file_for_platform('/tmp/runtime_wasm32_emscripten_test.v', 'c', linux)
}

fn test_remaining_native_os_source_selection_is_target_specific() {
	dir := os.join_path(os.vtmp_dir(), 'v_native_os_target_pref_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	for name in ['platform_default.c.v', 'platform_qnx.c.v', 'platform_haiku.c.v',
		'platform_serenity.c.v', 'platform_vinix.c.v'] {
		os.write_file(os.join_path(dir, name), 'module sample\n') or { panic(err) }
	}

	for os_name in ['qnx', 'haiku', 'serenity', 'vinix'] {
		target := target_from(os_name, 'amd64') or { panic(err) }
		assert get_v_files_from_dir_for_target(dir, [], target).map(os.base(it)) == [
			'platform_${os_name}.c.v',
		]
	}
}

fn test_os_is_target_of_rejects_foreign_platform_suffixes() {
	// `v test` derives the target from the file name (`foo_haiku_test.v` -> `haiku`),
	// so every platform V can target has to be denied on hosts that are not it. A name
	// missing here does not fail closed: it falls through and the test runs anyway.
	platforms := ['windows', 'linux', 'macos', 'freebsd', 'openbsd', 'netbsd', 'dragonfly', 'solaris',
		'qnx', 'haiku', 'serenity', 'vinix', 'plan9', 'ios', 'termux']
	for host in platforms {
		for target in platforms {
			if host == target {
				assert os_is_target_of(host, target), '${host} must run its own ${target} tests'
				continue
			}
			assert !os_is_target_of(host, target), '${host} must not run ${target} tests'
		}
	}
}

fn test_os_is_target_of_keeps_grouping_suffixes() {
	assert os_is_target_of('linux', 'nix')
	assert os_is_target_of('macos', 'nix')
	assert !os_is_target_of('windows', 'nix')
	assert os_is_target_of('freebsd', 'bsd')
	assert os_is_target_of('macos', 'bsd')
	assert !os_is_target_of('haiku', 'bsd')
	// `all` and an unrecognized suffix are not platform constraints at all.
	assert os_is_target_of('haiku', 'all')
	assert os_is_target_of('linux', 'utils')
}

fn test_os_is_target_of_rejects_emscripten_on_native_hosts() {
	assert !os_is_target_of('linux', 'emscripten')
	assert !os_is_target_of('macos', 'wasm32_emscripten')
	assert os_is_target_of('emscripten', 'emscripten')
	assert os_is_target_of('wasm32_emscripten', 'emscripten')
}

// `.wasm.v` names the WASM backend, not the `wasm` architecture. AGENTS.md documents it as a
// backend split, and reading it as an architecture both hid such tests from `-b wasm` and
// made every native host skip them as foreign.
fn test_backend_suffixes_win_over_architecture_aliases() {
	assert is_test_file_for_backend('foo_test.wasm.v', 'wasm')
	assert !is_test_file_for_backend('foo_test.wasm.v', 'c')
	assert !is_test_file_for_backend('foo_test.wasm.v', 'js')
	assert is_test_file_for_backend('foo_test.native.v', 'native')
	assert !is_test_file_for_backend('foo_test.native.v', 'c')
	assert is_test_file_for_backend('foo_test.c.v', 'c')
	// V3 has a JavaScript backend, so `_test.js.v` selects `-b js` the way
	// `_test.c.v` selects `-b c`. `_test.ts.v` likewise selects `-b ts`.
	assert is_test_file_for_backend('foo_test.js.v', 'js')
	assert !is_test_file_for_backend('foo_test.js.v', 'c')
	assert is_test_file_for_backend('foo_test.ts.v', 'ts')
	assert !is_test_file_for_backend('foo_test.ts.v', 'c')
	assert !is_test_file_for_backend('foo_test.ts.v', 'js')
	assert suffix_is_backend_name('ts')
}

fn test_architecture_suffixes_are_still_c_backend_tests() {
	assert is_test_file_for_backend('foo_test.arm64.v', 'c')
	assert !is_test_file_for_backend('foo_test.arm64.v', 'wasm')
	assert is_test_file_for_backend('foo_test.amd64.v', 'c')
}

// `.native.v` is shared by the architecture-specific native backends.
fn test_native_backend_tests_answer_to_both_spellings() {
	assert is_test_file_for_backend('foo_test.native.v', 'native')
	assert is_test_file_for_backend('foo_test.native.v', 'arm64')
	assert is_test_file_for_backend('foo_test.native.v', 'amd64')
	assert !is_test_file_for_backend('foo_test.native.v', 'c')
	assert !is_test_file_for_backend('foo_test.native.v', 'fastc')
	assert !is_test_file_for_backend('foo_test.native.v', 'js')
	assert !is_test_file_for_backend('foo_test.native.v', 'wasm')
	for arch in ['amd64', 'arm64'] {
		target := target_from('linux', arch) or { panic(err) }
		assert is_test_file_for_platform('foo_test.native.v', 'arm64', target), 'native test on ${arch}'
		assert is_test_file_for_platform('foo_test.native.v', 'amd64', target), 'native test on ${arch}'
		assert !is_test_file_for_platform('foo_test.native.v', 'c', target), 'native test on ${arch}'
	}
	// The other spelling still names the architecture, so it stays a C-backend test and never
	// becomes a native one: `bits.arm64.v`-style assembly files are unchanged by this rule.
	assert is_test_file_for_backend('foo_test.arm64.v', 'c')
	assert !is_test_file_for_backend('foo_test.arm64.v', 'native')
	assert !is_test_file_for_backend('foo_test.arm64.v', 'arm64')
}

fn test_native_backend_test_files_are_selected_from_a_directory() {
	dir := os.join_path(os.vtmp_dir(), 'v_native_backend_pref_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	for name in ['basic_test.v', 'basic_test.native.v', 'basic_test.arm64.v', 'basic_test.c.v'] {
		os.write_file(os.join_path(dir, name), 'module sample\n') or { panic(err) }
	}
	arm := target_from('linux', 'arm64') or { panic(err) }
	selected := get_test_v_files_from_dir_for_target(dir, [], 'arm64', arm).map(os.base(it))
	assert selected == ['basic_test.native.v', 'basic_test.v'], '${selected}'
	// The C backend keeps selecting the architecture and `.c.v` files and still skips the
	// native one, which is the spelling rule seen end to end.
	c_selected := get_test_v_files_from_dir_for_target(dir, [], 'c', arm).map(os.base(it))
	assert c_selected == ['basic_test.arm64.v', 'basic_test.c.v', 'basic_test.v'], '${c_selected}'
}

// A WASM backend test is not architecture qualified, so a native host must not filter it out
// as a foreign architecture before the backend selection is even consulted.
fn test_wasm_backend_tests_are_not_filtered_by_host_architecture() {
	for arch in ['amd64', 'arm64'] {
		target := target_from('linux', arch) or { panic(err) }
		assert is_test_file_for_platform('foo_test.wasm.v', 'wasm', target), 'wasm test on ${arch}'
		assert !is_test_file_for_platform('foo_test.wasm.v', 'c', target)
	}
	// An architecture-qualified test still belongs only to its own architecture.
	arm := target_from('linux', 'arm64') or { panic(err) }
	assert is_test_file_for_platform('foo_test.arm64.v', 'c', arm)
	amd := target_from('linux', 'amd64') or { panic(err) }
	assert !is_test_file_for_platform('foo_test.arm64.v', 'c', amd)
}

fn test_target_dependent_comptime_flags_map_to_c_conditions() {
	// OS, architecture, word size and C compiler are all decided by the machine
	// that compiles `-os cross` output, so each has to reach the preprocessor.
	assert cross_target_c_condition('windows') or { '' } == 'defined(_WIN32)'
	assert cross_target_c_condition('amd64') or { '' } == 'defined(__V_amd64)'
	assert cross_target_c_condition('x64') or { '' } == 'defined(TARGET_IS_64BIT)'
	assert cross_target_c_condition('big_endian') or { '' } == 'defined(TARGET_ORDER_IS_BIG)'
	assert cross_target_c_condition('tinyc') or { '' } == 'defined(__TINYC__)'
	// `posix`/`bsd` are families, not single macros.
	assert cross_target_c_condition('posix') or { '' } == '!defined(_WIN32)'
	assert (cross_target_c_condition('bsd') or { '' }).contains('defined(__FreeBSD__)')

	assert comptime_flag_is_target_dependent('linux')
	assert comptime_flag_is_target_dependent('arm64')
	// Build settings stay resolved while generating: they are properties of the
	// build, not of the machine that later compiles the C.
	assert !comptime_flag_is_target_dependent('prealloc')
	assert !comptime_flag_is_target_dependent('debug')
	assert !comptime_flag_is_target_dependent('no_bounds_checking')
	assert !comptime_flag_is_target_dependent('some_user_define')
	assert cross_target_c_condition('prealloc') == none
	// A flag `comptime_flag_value` resolves from `user_defines` rather than from
	// the target must not silently gain a target meaning in portable output.
	for user_flag in ['glibc', 'mach', 'hpux', 'gnu', 'plan9'] {
		assert !comptime_flag_is_target_dependent(user_flag), user_flag
	}
}

fn test_cross_c_conditions_are_mutually_exclusive_like_comptime_flag_value() {
	// A C compiler targeting Android defines `__linux__` as well, and the iOS SDK
	// defines `__APPLE__` as well, but `comptime_flag_value` treats each of those
	// as a distinct target. `os.user_os()` tests `$if linux` before `$if android`,
	// so a plain `defined(__linux__)` would make a cross-built Android compiler
	// call itself Linux.
	linux_condition := cross_target_c_condition('linux') or { '' }
	assert linux_condition.contains('defined(__linux__)')
	assert linux_condition.contains('!defined(__ANDROID__)')

	android_condition := cross_target_c_condition('android') or { '' }
	assert android_condition.contains('defined(__ANDROID__)')
	assert android_condition.contains('!defined(__TERMUX__)')

	// Clang defines `__APPLE__` for iOS too; the deployment-target macro is what
	// separates them. There is no `__TARGET_IOS__`.
	for apple_alias in ['macos', 'darwin', 'mac'] {
		condition := cross_target_c_condition(apple_alias) or { '' }
		assert condition.contains('defined(__APPLE__)'), apple_alias
		assert condition.contains('!defined(__ENVIRONMENT_IPHONE_OS_VERSION_MIN_REQUIRED__)'), apple_alias
	}
	assert cross_target_c_condition('ios') or { '' } == 'defined(__ENVIRONMENT_IPHONE_OS_VERSION_MIN_REQUIRED__)'
	// `comptime_flag_value` counts macOS but not iOS as BSD.
	bsd_condition := cross_target_c_condition('bsd') or { '' }
	assert bsd_condition.contains('!defined(__ENVIRONMENT_IPHONE_OS_VERSION_MIN_REQUIRED__)')
}

fn test_cross_gcc_condition_uses_a_macro_gcc_defines() {
	// Nothing defines `__V_GCC__` for a snapshot compiled outside V's own build
	// commands, and clang and tcc both define `__GNUC__`.
	gcc_condition := cross_target_c_condition('gcc') or { '' }
	assert gcc_condition.contains('defined(__GNUC__)')
	assert gcc_condition.contains('!defined(__clang__)')
	assert gcc_condition.contains('!defined(__TINYC__)')
	assert !gcc_condition.contains('__V_GCC__')
}

fn test_darwin_release_rejects_tcc_executables_from_darwin_27() {
	assert !darwin_release_rejects_tcc_executables('')
	assert !darwin_release_rejects_tcc_executables('unknown')
	assert !darwin_release_rejects_tcc_executables('27x.0.0')
	assert !darwin_release_rejects_tcc_executables('24.6.0')
	assert !darwin_release_rejects_tcc_executables('26.9.9')
	assert darwin_release_rejects_tcc_executables('27.0.0')
	assert darwin_release_rejects_tcc_executables('28.1.0')
	$if !macos {
		assert !host_rejects_tcc_executables()
	}
}
