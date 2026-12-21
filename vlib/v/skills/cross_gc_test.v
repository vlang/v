module main

import os

fn test_portable_c_program_boehm_is_explicit() ! {
	root := os.join_path(os.vtmp_dir(), 'skill_cross_gc_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, "fn main() { println('ok') }")!
	plain := os.join_path(root, 'plain.c')
	boehm := os.join_path(root, 'boehm.c')
	plain_job := spawn os.exec([@VEXE, '-cross', '-o', plain, source])
	explicit := os.exec([@VEXE, '-cross', '-o', boehm, '-gc', 'boehm', source])
	implicit := plain_job.wait()
	assert implicit.exit_code == 0, implicit.output
	assert explicit.exit_code == 0, explicit.output
	for output in [plain, boehm] {
		c := os.read_file(output)!
		// Later runtime headers also define gcboehm inside a C preprocessor guard.
		defines := c.all_after('/* V comptime_definitions: */').all_before('\n\n')
		assert defines.contains('\n#define CUSTOM_DEFINE_cross\n')
		assert defines.contains('\n#define CUSTOM_DEFINE_gcboehm\n') == (output == boehm)
	}
}
