module types

import os
import v.cmdexec

fn test_untyped_int_literal_uses_platform_int_width() {
	root := os.join_path(os.vtmp_dir(), 'v3_int_literal_overflow_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(root, 'main.v')
	exe := os.join_path(root, 'main.exe')
	os.write_file(src, 'a := 2147483648\ndump(a)\n')!
	build := cmdexec.run(@VEXE, ['-o', exe, src])
	if platform_int_bits() == 64 {
		assert build.exit_code == 0, build.output
		run := cmdexec.run(exe, [])
		assert run.output.contains('2147483648'), run.output
	} else {
		// On a 32-bit target this value overflows the platform `int` and must
		// still be rejected, so the regression holds on both widths.
		assert build.exit_code != 0, build.output
		assert build.output.contains('overflow in implicit type'), build.output
	}
}

fn test_untyped_int_literal_beyond_platform_int_still_errors() {
	root := os.join_path(os.vtmp_dir(), 'v3_int_literal_overflow_err_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(root, 'main.v')
	os.write_file(src, 'a := 9223372036854775808\ndump(a)\n')!
	res := cmdexec.run(@VEXE, ['-check', src])
	assert res.exit_code != 0, res.output
	assert res.output.contains('overflow in implicit type'), res.output
}
