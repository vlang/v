import os

fn test_custom_flag_diagnostic_and_optional_default() {
	root := os.join_path(os.vtmp_dir(), 'custom_flag_diagnostic_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	program := os.join_path(root, 'program')
	os.write_file(source, 'fn main() {
	\$if skill_diagnostic_flag { println("defined") }
}
')!
	check_job := spawn os.exec([@VEXE, '-nocolor', '-check', source])
	build_job := spawn os.exec([@VEXE, '-nocolor', '-o', os.join_path(root, 'missing'), source])
	defined := os.exec([@VEXE, '-d', 'skill_diagnostic_flag', '-o', program, 'run', source])
	for missing in [check_job.wait(), build_job.wait()] {
		assert missing.exit_code != 0, missing.output
		assert missing.output.contains(':2:6: error: undefined ident: `skill_diagnostic_flag`'), missing.output
		assert missing.output.contains('pass `-d skill_diagnostic_flag` to define a custom compile-time flag'), missing.output
		assert missing.output.contains('use `\$if skill_diagnostic_flag ?` to allow it to be absent'), missing.output
	}
	assert defined.exit_code == 0, defined.output
	assert defined.output.trim_space() == 'defined'

	// An optional flag can disable a feature that is enabled by default.
	os.write_file(source, 'fn main() {
	\$if skill_diagnostic_flag ? {
		println("defined")
	} \$else {
		println("default")
	}
}
')!
	default_job := spawn os.exec([@VEXE, '-o', os.join_path(root, 'default'), 'run', source])
	enabled := os.exec([@VEXE, '-d', 'skill_diagnostic_flag', '-o', program, 'run', source])
	fallback := default_job.wait()
	assert fallback.exit_code == 0, fallback.output
	assert fallback.output.trim_space() == 'default'
	assert enabled.exit_code == 0, enabled.output
	assert enabled.output.trim_space() == 'defined'

	// Known constants and built-in conditions retain their existing behavior.
	os.write_file(source, 'const known = true
fn main() {
	\$if known { assert true }
	\$if windows {} \$else { assert true }
}
')!
	known := os.exec([@VEXE, '-check', source])
	assert known.exit_code == 0, known.output
	assert !known.output.contains('custom compile-time flag'), known.output
}
