import os
import v.cmdexec

const parallel_declaration_compiler_env = {
	'VFLAGS':  ''
	'VOSARGS': ''
}

fn test_parallel_declaration_preserves_per_name_mutability() ! {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_parallel_declaration_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	// A later per-name modifier does not make subsequent targets mutable.
	os.write_file(os.join_path(root, 'main.v'), r'module main
fn main() {
    first, mut second, third := 1, 2, 3
    second, third = first, second
}
')!
	for backend in ['c', 'fastc'] {
		build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', backend, '-nocache', '-o',
			os.join_path(root, 'invalid'), root], '', parallel_declaration_compiler_env)
		assert build.exit_code != 0, '${backend}: accepted an immutable assignment'
		assert build.output.contains('third') && build.output.contains('immutable'), '${backend}: ${build.output}'
	}
}
