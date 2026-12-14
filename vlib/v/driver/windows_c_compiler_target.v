module driver

import os
import v.cmdexec
import v.pref

// v3_c_flags_override_target reports when a compiler's default triple does not
// describe the target selected by its flags or a response file.
fn v3_c_flags_override_target(flags []string) bool {
	for flag in flags {
		if flag in ['-m16', '-m32', '-m64', '-mx32', '-target', '--target', '-arch', '-mabi']
			|| flag.starts_with('-target=') || flag.starts_with('--target=')
			|| flag.starts_with('-arch=') || flag.starts_with('-mabi=') || flag.starts_with('@') {
			return true
		}
	}
	return false
}

// v3_mingw_target_arch accepts only a successful, single-word MinGW target
// triple. Other toolchains and failed or noisy probes keep the caller's target.
fn v3_mingw_target_arch(probe os.Result) string {
	triple := probe.output.trim_space().to_lower_ascii()
	if probe.exit_code != 0 || triple == '' || triple.bytes().any(it.is_space()) {
		return ''
	}
	parts := triple.split('-')
	if parts.any(it == '') {
		return ''
	}
	mingw := parts.len == 3 && parts[2] == 'mingw32'
	windows_gnu := (parts.len == 3 && parts[1] == 'windows' && parts[2] == 'gnu')
		|| (parts.len == 4 && parts[2] == 'windows' && parts[3] == 'gnu')
	if !mingw && !windows_gnu {
		return ''
	}
	arch := pref.normalized_arch(parts[0])
	return if arch in ['x86', 'amd64', 'arm64'] { arch } else { '' }
}

// v3_windows_c_compiler_target_arch follows an explicitly selected MinGW
// compiler's default architecture unless C flags already choose its target.
// Bound the probe so an unavailable or unresponsive compiler preserves the
// existing target instead of blocking compilation.
fn v3_windows_c_compiler_target_arch(compiler string, fallback string, environment_flags []string, user_flags []string) string {
	if v3_c_flags_override_target(environment_flags) || v3_c_flags_override_target(user_flags) {
		return fallback
	}
	name := os.file_name(compiler).to_lower_ascii()
	if name in ['cl', 'cl.exe', 'msvc'] || pref.tinycc_file_name(name) {
		return fallback
	}
	probe := cmdexec.run_with_timeout(compiler, ['-dumpmachine'], 5000)
	arch := v3_mingw_target_arch(probe)
	return if arch == '' { fallback } else { arch }
}

// V3LtoLink is how a `-flto` build links the LLVM bitcode of its objects.
enum V3LtoLink {
	default_linker // the compiler's own linker reads the bitcode
	lld            // pass `-fuse-ld=lld`: the default linker cannot read the bitcode
	without_lto    // no linker of the compiler reads the bitcode, so leave out `-flto`
}

// v3_windows_clang_lto_link chooses how a clang that builds for Windows links a `-flto`
// program. Clang's MinGW toolchain passes LLVM bitcode only to lld. A clang that links
// with MinGW's GNU ld (one installed beside a MinGW-w64 GCC, unlike llvm-mingw or MSYS2's
// clang64) stops with "unable to pass LLVM bit-code files to linker" (issue #34014). The
// clang driver decides that from its arguments alone, so a dry run (`-###`) of the build's
// own command tells, and another one tells whether it finds lld. When it finds no lld the
// build goes without LTO, as a TinyCC or a shared library build does.
fn v3_windows_clang_lto_link(compiler string, options V3CCompilerFlagOptions, build_dir string) V3LtoLink {
	path := os.find_abs_path_of_executable(compiler) or { compiler }
	input := os.join_path_single(build_dir, 'v_lto_probe.c')
	os.write_file(input, '') or { return .default_linker }
	defer {
		os.rm(input) or {}
	}
	output := os.join_path_single(build_dir, 'v_lto_probe.exe')
	mut args := v3_c_compiler_flag_plan(options).compiler_args(output, [input], [])
	args << '-###'
	if !v3_clang_rejects_lto_linker(cmdexec.run_with_timeout(path, args, 10000)) {
		return .default_linker
	}
	mut lld_args := v3_c_compiler_flag_plan(V3CCompilerFlagOptions{
		...options
		lto_link: .lld
	}).compiler_args(output, [input], [])
	lld_args << '-###'
	return if cmdexec.run_with_timeout(path, lld_args, 10000).exit_code == 0 {
		.lld
	} else {
		.without_lto
	}
}

// v3_clang_rejects_lto_linker reports whether a clang dry run failed because the linker
// it would run cannot read LLVM bitcode.
fn v3_clang_rejects_lto_linker(dry_run os.Result) bool {
	return dry_run.exit_code != 0
		&& dry_run.output.contains('unable to pass LLVM bit-code files to linker')
}
