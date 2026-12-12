module driver

import os
import time
import v.cmdexec

// Linux cross builds link thirdparty/builtins/compiler_builtins.c in place of libgcc.
// Wrong 128-bit quotients from it made mbedtls bignum reduction loop forever during TLS
// certificate verification, so check the helpers against the host's own division.
fn test_linux_cross_compiler_builtins_divide_128_bit_integers_correctly() {
	compiler := os.find_abs_path_of_executable('clang') or {
		os.find_abs_path_of_executable('gcc') or { return }
	}
	builtins_source := os.join_path(@VMODROOT, 'thirdparty', 'builtins', 'compiler_builtins.c')
	harness := os.join_path(@DIR, 'testdata', 'compiler_builtins_udivmodti4.c')
	root := os.join_path(os.vtmp_dir(), 'v_cross_builtins_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	exe_ext := $if windows { '.exe' } $else { '' }
	exe := os.join_path(root, 'udivmodti4${exe_ext}')
	for opt in ['-O0', '-O2'] {
		build := cmdexec.run(compiler, [opt, '-w', '-DBUILTINS_SOURCE="${builtins_source}"', '-o',
			exe, harness])
		assert build.exit_code == 0, build.output
		run := cmdexec.run(exe, [])
		assert run.exit_code == 0, '${opt}: ${run.output}'
	}
}
