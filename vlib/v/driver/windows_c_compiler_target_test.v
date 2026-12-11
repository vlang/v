module driver

import os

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
		assert v3_mingw_target_arch(os.Result{ output: triple }) == expected, triple
	}
}

fn test_mingw_target_arch_rejects_failed_or_ambiguous_probes() {
	for output in ['', 'mingw32', 'unknown-w64-mingw32', 'i686-pc-linux-gnu',
		'x86_64-pc-windows-msvc', 'i686-pc-cygwin', 'i686-w64-mingw32-extra',
		'i686--mingw32', 'note: i686-w64-mingw32', 'i686-w64-mingw32\nwarning',
		'i686-w64-mingw32\twarning'] {
		assert v3_mingw_target_arch(os.Result{ output: output }) == '', output
	}
	for exit_code in [1, 124] {
		assert v3_mingw_target_arch(os.Result{
			exit_code: exit_code
			output:    'i686-w64-mingw32'
		}) == ''
	}
}

fn test_c_target_flags_do_not_use_the_compiler_default_triple() {
	for flag in ['-m16', '-m32', '-m64', '-mx32', '-target', '--target', '-arch', '-mabi',
		'-target=i686-w64-mingw32', '--target=x86_64-w64-mingw32', '-arch=arm64',
		'-mabi=ilp32', '@target.rsp'] {
		assert v3_c_flags_override_target(['-O2', flag]), flag
	}
	for flags in [[]string{}, ['-O2'], ['-g', '-Wall'], ['--sysroot=C:/mingw'],
		['-march=native'], ['-Wl,--target=x']] {
		assert !v3_c_flags_override_target(flags), flags.str()
	}
}

fn test_unavailable_mingw_compiler_keeps_the_requested_architecture() {
	missing := os.join_path(os.vtmp_dir(), 'missing_mingw_compiler_${os.getpid()}')
	assert !os.exists(missing)
	assert v3_windows_c_compiler_target_arch(missing, 'amd64', [], []) == 'amd64'
	assert v3_windows_c_compiler_target_arch(missing, 'arm64', [], []) == 'arm64'
}
