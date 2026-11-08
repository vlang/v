module fastc

import os
import v.cmdexec

// A transparent unsafe block keeps its grouping on both sides of an operator.
// The compiler is run as a child process so the fastc backend is the one used by the CLI.
fn test_fastc_unsafe_block_operand_keeps_grouping_in_every_position() {
	$if macos || linux {
		root := os.join_path(os.vtmp_dir(), 'fastc_unsafe_operand_${os.getpid()}')
		os.mkdir_all(root) or { panic(err) }
		defer { os.rmdir_all(root) or {} }
		main_path := os.join_path(root, 'main.v')
		os.write_file(main_path, 'fn main() {\n\ta := 3\n\tb := 4\n\tc := 2\n\tprintln(unsafe { a + b } * c)\n\tprintln(2 * unsafe { a + b })\n\tprintln(c * unsafe { unsafe { a } + b })\n\tprintln(unsafe { unsafe { a } + b } * c)\n}\n') or {
			panic(err)
		}
		program := os.join_path(root, 'program')
		build := cmdexec.run(@VEXE, ['-b', 'fastc', '-o', program, main_path])
		assert build.exit_code == 0, build.output
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, run.output
		assert run.output == '14\n14\n14\n14\n', run.output
	}
}
