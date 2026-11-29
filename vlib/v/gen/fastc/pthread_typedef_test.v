module fastc

import os
import v.cmdexec

// `v.workers` holds a `C.pthread_t` by value. With the real builtin, the Boehm GC
// bindings declare `C.pthread_t` too; every declaration must say `@[typedef]`, or
// FastC spells the field `struct pthread_t` and the C compiler refuses the
// incomplete type. The program starts no pool, so it checks the declarations only.
// The outer VFLAGS are cleared and the Boehm GC is named: `-cc gcc` stops FastC,
// and `-gc none` leaves out the file the test is about.
fn test_fastc_real_builtin_builds_a_program_that_imports_v_workers() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_pthread_typedef_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, "import v.workers\n\nfn main() {\n\tworkers.limit_pool_size(2)\n\tprintln('pool limit set')\n}\n") or {
		panic(err)
	}
	program := os.join_path(root, 'main')
	compiled := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-d', 'fastc_real_builtin',
		'-gc', 'boehm', '-nocache', '-o', program, source], root, {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert compiled.exit_code == 0, compiled.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output == 'pool limit set\n', run.output
}
