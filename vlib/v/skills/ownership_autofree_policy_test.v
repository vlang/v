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
	strict := os.exec([@VEXE, '-ownership', '-check', path])
	assert strict.exit_code != 0
	assert strict.output.contains('use of moved value: `a`'), strict.output
	for flags in [['-autofree'], ['-ownership', '-autofree'], ['-autofree', '-gc', 'none']] {
		out := os.exec([@VEXE, ...flags, 'run', path])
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
	output := os.join_path(root, 'main.c')
	os.write_file(path, r"fn main() {
	$if autofree ? {
		println(42)
	} $else {
		$compile_error('missing target define')
	}
}")!
	for flags in [['-d', 'autofree'], ['-autofree']] {
		out := os.exec([@VEXE, ...flags, '-o', output, path])
		assert out.exit_code == 0, out.output
		generated := os.read_file(output)!
		assert generated.contains('string__free(&__print_fresh_arg_') == ('-autofree' in flags)
	}
}
