module main

import os
import v.cmdexec
import v.tempname

fn test_comptime_launcher_preserves_program_arguments() ! {
	root := os.join_path(os.vtmp_dir(), 'v_comptime_launcher_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import os
fn main() {
	assert $comptime(6 * 7) == 42
	println(os.args[1..].join("\\n"))
}
')!
	program_args := ['argument with spaces', '-meta', '--meta']
	mut args := ['-o', os.join_path(root, 'program'), 'run', source]
	args << program_args
	result := cmdexec.run_with_timeout(@VEXE, args, 180_000)
	assert result.exit_code == 0, result.output
	assert result.output.trim_space().split_into_lines() == program_args, result.output
}

fn test_removed_meta_flags_are_unknown_compiler_options() ! {
	root := os.join_path(os.vtmp_dir(), 'v_removed_meta_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() {}\n')!
	for flag in ['-meta', '--meta'] {
		result := cmdexec.run_with_timeout(@VEXE, [flag, '-o', os.join_path(root, 'program.c'),
			source], 180_000)
		assert result.exit_code != 0, result.output
		assert result.output.contains('unknown option `${flag}`'), result.output
	}
}
