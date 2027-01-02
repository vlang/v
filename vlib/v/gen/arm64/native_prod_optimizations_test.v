module main

import os
import v.util.vtest.native_fixture

const native_test_compiler = os.join_path(os.vtmp_dir(), 'arm64_prod_opt_compiler_${os.getpid()}')

fn testsuite_end() {
	os.rm(native_test_compiler) or {}
}

// Reassigned pointer locals, loop reads of by-value string and array fields,
// and inline memcpy/memmove of every small size must give the same results
// as the C backend under -prod, and so must copies of struct values read
// before later writes to their source.
fn test_native_prod_optimizations_match_expected_output() {
	$if macos && arm64 {
		root := os.join_path(os.vtmp_dir(), 'arm64_prod_opt_${os.getpid()}')
		os.mkdir_all(root)!
		defer { os.rmdir_all(root) or {} }
		path := os.join_path(root, 'prog.v')
		os.cp(os.join_path(@VEXEROOT, 'vlib', 'v', 'gen', 'arm64', 'testdata',
			'prod_optimizations.vv'), path)!
		output := os.join_path(root, 'prog')
		build := native_fixture.run('arm64', @VEXE, native_test_compiler, ['env', 'VFLAGS=', @VEXE,
			'-prod', '-b', 'arm64', '-gc', 'none', '-prealloc', '-nocache', '-o', output, path])
		assert build.exit_code == 0, build.output
		run := os.exec([output])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space().split_into_lines() == ['15', '15204265544333524439',
			'12728163220216855018', '2420', '1 2 99 1099 77 2 141', 'int', 'int', 'none', '6 3 100',
			'0 0 x z none', '[0, 1, 0, 2, 0, 3, 0, 4, 5, 0, 6, 7, 0]',
			'[0, 0, 11, 37, 42, 9, 0, 17, 56, 27, 33, 0, 0]', '728 746', '2 yz 5 alpha 0||',
			'4271 4229 15796', '41 -2 true false', '23 0 true', '31 7 false', '30000 200 65 94 1',
			'7 -1 -1', '0 0 0 0 2 2 13 0 0 0 0 0', '16 18 -2 -1', '0 1 55 12586269025', '12 12007 0',
			'28 272 8 [5, 190]', '7 6 0 2 0']
	}
}
