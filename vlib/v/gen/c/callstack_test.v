module main

import os

fn test_callstack_records_nested_calls_and_restores_after_returns() ! {
	root := os.join_path(os.vtmp_dir(), 'callstack_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.cp(os.join_path(@VEXEROOT, 'vlib/v/gen/c/testdata/callstack_runtime.vv'), source)!
	ran := os.exec([@VEXE, '-no-retry-compilation', '-d', 'callstack', 'run', source])
	assert ran.exit_code == 0, ran.output
	assert ran.output.contains('main.main'), ran.output
	assert ran.output.contains('main.do_something'), ran.output
	assert ran.output.contains('main.show'), ran.output
}
