module main

import os
import v.cmdexec

fn test_show_timings_reports_template_instances_subphase() {
	root := os.join_path(os.vtmp_dir(), 'v_show_timings_subphases_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn id[T](x T) T { return x }\nfn main() { println(id[int](7))\n println(id[string]("ok")) }\n') or {
		panic(err)
	}
	output := os.join_path(root, 'main')
	env := {
		'VFLAGS': ''
		'VJOBS':  '1'
	}
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-show-timings', '-nocache', '-o', output,
		source], '', env)
	assert build.exit_code == 0, build.output
	assert build.output.contains('  monomorphize '), build.output
	assert build.output.contains('  template instances '), build.output
	// The sub-phase row stays off unless stage timings are requested.
	plain := cmdexec.run_in_merged_with_env(@VEXE, ['-check', source], '', env)
	assert plain.exit_code == 0, plain.output
	assert !plain.output.contains('template instances'), plain.output
}
