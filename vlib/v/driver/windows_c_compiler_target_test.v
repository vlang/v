module driver

import os
import v.cmdexec

fn test_mingw_target_arch_uses_the_compiler_triple() {
	for triple, expected in {
		'i386-pc-mingw32':         'x86'
		'i486-w64-mingw32':        'x86'
		'i586-w64-mingw32':        'x86'
		'i686-w64-mingw32':        'x86'
		'i686-w64-windows-gnu':    'x86'
		'x86_64-w64-mingw32':      'amd64'
		'x86_64-pc-windows-gnu':   'amd64'
		'x86_64-windows-gnu':      'amd64'
		'aarch64-w64-mingw32':     'arm64'
		'aarch64-w64-windows-gnu': 'arm64'
		'  I686-W64-MINGW32\r\n':  'x86'
	} {
		assert v_mingw_target_arch(os.Result{ output: triple }) == expected, triple
	}
}

fn test_mingw_target_arch_rejects_failed_or_ambiguous_probes() {
	for output in ['', 'mingw32', 'unknown-w64-mingw32', 'i686-pc-linux-gnu', 'x86_64-pc-windows-msvc',
		'i686-pc-cygwin', 'i686-w64-mingw32-extra', 'i686--mingw32', 'note: i686-w64-mingw32',
		'i686-w64-mingw32\nwarning', 'i686-w64-mingw32\twarning'] {
		assert v_mingw_target_arch(os.Result{ output: output }) == '', output
	}
	for exit_code in [1, 124] {
		assert v_mingw_target_arch(os.Result{
			exit_code: exit_code
			output:    'i686-w64-mingw32'
		}) == ''
	}
}

fn test_c_target_flags_do_not_use_the_compiler_default_triple() {
	for flag in ['-m16', '-m32', '-m64', '-mx32', '-target', '--target', '-arch', '-mabi',
		'-target=i686-w64-mingw32', '--target=x86_64-w64-mingw32', '-arch=arm64', '-mabi=ilp32',
		'@target.rsp'] {
		assert v_c_flags_override_target(['-O2', flag]), flag
	}
	for flags in [[]string{}, ['-O2'], ['-g', '-Wall'], ['--sysroot=C:/mingw'], ['-march=native'],
		['-Wl,--target=x']] {
		assert !v_c_flags_override_target(flags), flags.str()
	}
}

fn test_unavailable_mingw_compiler_keeps_the_requested_architecture() {
	missing := os.join_path(os.vtmp_dir(), 'missing_mingw_compiler_${os.getpid()}')
	assert !os.exists(missing)
	assert v_windows_c_compiler_target_arch(missing, 'amd64', [], []) == 'amd64'
	assert v_windows_c_compiler_target_arch(missing, 'arm64', [], []) == 'arm64'
}

fn windows_clang_prod_options(lto_link V3LtoLink, lto bool) V3CCompilerFlagOptions {
	// LTO is an explicit request; this test is about how an LTO link chooses
	// its linker, not about the production default.
	mut environment := ['--target=x86_64-w64-windows-gnu']
	if lto {
		environment << '-flto'
	}
	return V3CCompilerFlagOptions{
		environment_c_flags: environment
		target_os:           'windows'
		target_arch:         'amd64'
		c_compiler:          'clang'
		is_prod:             true
		lto_link:            lto_link
	}
}

fn test_lto_link_selects_lld_or_drops_lto() {
	default_plan := v_c_compiler_flag_plan(windows_clang_prod_options(.default_linker, true))
	assert '-flto' in default_plan.before_inputs
	assert !default_plan.before_inputs.any(it.starts_with('-fuse-ld='))
	lld_plan := v_c_compiler_flag_plan(windows_clang_prod_options(.lld, true))
	assert '-flto' in lld_plan.before_inputs
	assert '-fuse-ld=lld' in lld_plan.before_inputs
	no_lto_plan := v_c_compiler_flag_plan(windows_clang_prod_options(.without_lto, false))
	assert '-flto' !in no_lto_plan.before_inputs
	assert '-O3' in no_lto_plan.before_inputs
	assert '-fuse-ld=lld' !in no_lto_plan.before_inputs
	// A build that links no bitcode needs no linker for it.
	object_plan := v_c_compiler_flag_plan(V3CCompilerFlagOptions{
		...windows_clang_prod_options(.lld, false)
		is_o: true
	})
	assert '-flto' !in object_plan.before_inputs
	assert '-fuse-ld=lld' !in object_plan.before_inputs
}

fn test_clang_rejects_lto_linker_reads_the_dry_run() {
	assert v_clang_rejects_lto_linker(os.Result{
		exit_code: 1
		output:    "clang: error: 'x86_64-w64-windows-gnu': unable to pass LLVM bit-code files to linker\n"
	})
	assert !v_clang_rejects_lto_linker(os.Result{
		exit_code: 1
		output:    "clang: error: invalid linker name in argument '-fuse-ld=lld'\n"
	})
	assert !v_clang_rejects_lto_linker(os.Result{
		exit_code: 0
		output:    ' "/usr/bin/ld.lld" "-m" "i386pep"\n'
	})
}

fn test_windows_clang_lto_link_probes_the_mingw_toolchain() {
	clang := os.find_abs_path_of_executable('clang') or {
		eprintln('skipping: no clang on PATH')
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'v_windows_clang_lto_link_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	// llvm-mingw and MSYS2 clang64 can already use lld by default.
	options := windows_clang_prod_options(.default_linker, true)
	probe := cmdexec.run_with_timeout(clang, ['--target=x86_64-w64-windows-gnu', '-flto', '-###',
		'-x', 'c', '-'], 10000)
	link := v_windows_clang_lto_link(clang, options, dir)
	if v_clang_rejects_lto_linker(probe) {
		assert link in [.lld, .without_lto]
	} else {
		assert link == .default_linker
	}
	assert !os.exists(os.join_path_single(dir, 'v_lto_probe.c'))
	// A build that picks lld itself keeps its command: either clang links the bitcode, or
	// it reports the missing lld as the user's own choice.
	lld_options := V3CCompilerFlagOptions{
		...options
		environment_c_flags: ['--target=x86_64-w64-windows-gnu', '-fuse-ld=lld']
	}
	assert v_windows_clang_lto_link(clang, lld_options, dir) == .default_linker
}
