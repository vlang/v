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
