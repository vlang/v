import os

fn test_ownership_os_exec_preserves_arguments() {
	root := os.join_path(os.vtmp_dir(), 'ownership_os_exec_borrow_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import os

fn main() {
	args := [@VEXE, "-version".to_owned()]
	first := os.exec(args)
	assert first.exit_code == 0
	assert args.len == 2
	assert args[1] == "-version"
	second := os.exec(args)
	assert second.exit_code == 0
	assert first.output == second.output
	assert args[0] == @VEXE
	assert args[1] == "-version"
}
')!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-nocache', '-ownership', '-gc', 'none', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
	}
}
