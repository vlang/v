import os
import v.cmdexec
import v.tempname

const vexe = @VEXE

fn test_module_in_hyphenated_parent_path_compiles() {
	test_root := os.join_path(os.vtmp_dir(), 'hyphenated_module_path_${tempname.unique_token()}')
	module_dir := os.join_path(test_root, 'some-dir', 'somemodule')
	os.mkdir_all(module_dir)!
	defer {
		os.rmdir_all(test_root) or {}
	}
	os.write_file(os.join_path(module_dir, 'somemodule.v'), 'module somemodule

pub fn value() int {
	return 3
}
')!
	os.write_file(os.join_path(module_dir, 'some_test.v'), 'module somemodule

import os

fn test_value() {
	assert value() == 3
	os.write_file(os.join_path(@DIR, "test_value.ran"), "")!
}
')!
	module_path := os.join_path('some-dir', 'somemodule')
	mut args := []string{}
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan := job == 'sanitize-address-clang-without-gc'
		if job == 'sanitize-memory-clang' || asan {
			args << ['-gc', 'none']
		}
		asan_glibc := $if glibc ? { asan } $else { false }
		if job == 'sanitize-memory-clang' || asan_glibc {
			args << '-glibc'
		}
	}
	args << ['test', module_path]
	res := cmdexec.run_in_merged_with_env(vexe, args, test_root, {
		'VTEST_ONLY':    ''
		'VTEST_ONLY_FN': ''
	})
	if res.exit_code != 0 {
		cmd := [vexe, ...args].map(os.quoted_path(it)).join(' ')
		eprintln('> failing test cmd: ${cmd}')
		eprintln('> output:\n${res.output}')
	}
	assert res.exit_code == 0
	assert os.is_file(os.join_path(module_dir, 'test_value.ran')), res.output
}
