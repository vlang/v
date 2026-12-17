module main

import os

fn test_portable_c_program_boehm_is_explicit() ! {
	root := os.join_path(os.vtmp_dir(), 'skill_cross_gc_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	output := os.join_path(root, 'main.c')
	os.write_file(source, "fn main() { println('ok') }")!
	for enable in [false, true] {
		mut args := [@VEXE, '-cross', '-o', output]
		if enable {
			args << ['-gc', 'boehm']
		}
		args << source
		res := os.exec(args)
		assert res.exit_code == 0, res.output
		c := os.read_file(output)!
		// Later runtime headers also define gcboehm inside a C preprocessor guard.
		defines := c.all_after('/* V comptime_definitions: */').all_before('\n\n')
		assert defines.contains('\n#define CUSTOM_DEFINE_cross\n')
		assert defines.contains('\n#define CUSTOM_DEFINE_gcboehm\n') == enable
	}
}
