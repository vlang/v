import os

fn test_ownership_and_autofree_policies() {
	root := os.join_path(os.vtmp_dir(), 'ownership_policies_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'main.v')
	os.write_file(path, "fn main() {
	a := 'hello'.to_owned()
	b := a
	println(a)
	println(b)
}")!
	modes := [['-autofree'], ['-ownership', '-autofree'], ['-autofree', '-gc', 'none']]
	mut jobs := []thread os.Result{}
	for i, flags in modes {
		program := os.join_path(root, 'program_${i}')
		jobs << spawn os.exec([@VEXE, ...flags, '-o', program, 'run', path])
	}
	strict := os.exec([@VEXE, '-ownership', '-check', path])
	results := jobs.wait()
	assert strict.exit_code != 0
	assert strict.output.contains('use of moved value: `a`'), strict.output
	for i, out in results {
		flags := modes[i]
		assert out.exit_code == 0, '${flags}: ${out.output}'
		assert out.output.trim_space().replace('\r\n', '\n') == 'hello\nhello', out.output
	}
}

fn test_autofree_target_define_alone_does_not_enable_cleanup() {
	root := os.join_path(os.vtmp_dir(), 'autofree_define_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'main.v')
	os.write_file(path, r"fn main() {
	$if autofree ? {
		println(42)
	} $else {
		$compile_error('missing target define')
	}
}")!
	defined := os.join_path(root, 'defined.c')
	enabled := os.join_path(root, 'enabled.c')
	define_job := spawn os.exec([@VEXE, '-d', 'autofree', '-o', defined, path])
	cleanup := os.exec([@VEXE, '-autofree', '-o', enabled, path])
	define := define_job.wait()
	assert define.exit_code == 0, define.output
	assert cleanup.exit_code == 0, cleanup.output
	free_call := 'string__free(&__print_fresh_arg_'
	assert !os.read_file(defined)!.contains(free_call)
	assert os.read_file(enabled)!.contains(free_call)
}
