import arrays.parallel
import os

fn test_custom_flag_diagnostic_and_optional_default() {
	root := os.join_path(os.vtmp_dir(), 'custom_flag_diagnostic_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	optional := os.join_path(root, 'optional.v')
	builtin_source := os.join_path(root, 'conditions.v')
	os.write_file(source, 'fn main() {
	\$if skill_diagnostic_flag { println("defined") }
}
')!

	// An optional flag can disable a feature that is enabled by default.
	os.write_file(optional, 'fn main() {
	\$if skill_diagnostic_flag ? {
		println("defined")
	} \$else {
		println("default")
	}
}
')!

	// Known constants and built-in conditions retain their existing behavior.
	os.write_file(builtin_source, 'const known = true
fn main() {
	\$if known { assert true }
	\$if windows {} \$else { assert true }
}
')!

	// Start the three builds first, then reuse their workers for the diagnostic checks.
	commands := [
		[@VEXE, '-d', 'skill_diagnostic_flag', '-o', os.join_path(root, 'program'), 'run', source],
		[@VEXE, '-o', os.join_path(root, 'default'), 'run', optional],
		[@VEXE, '-d', 'skill_diagnostic_flag', '-o', os.join_path(root, 'enabled'), 'run', optional],
		[@VEXE, '-nocolor', '-check', source],
		[@VEXE, '-nocolor', '-o', os.join_path(root, 'missing'), source],
		[@VEXE, '-check', builtin_source],
	]
	results := parallel.amap(commands, os.exec, workers: 3)
	defined := results[0]
	fallback := results[1]
	enabled := results[2]
	for missing in results[3..5] {
		assert missing.exit_code != 0, missing.output
		assert missing.output.contains(':2:6: error: undefined ident: `skill_diagnostic_flag`'), missing.output
		assert missing.output.contains('pass `-d skill_diagnostic_flag` to define a custom compile-time flag'), missing.output
		assert missing.output.contains('use `\$if skill_diagnostic_flag ?` to allow it to be absent'), missing.output
	}
	assert defined.exit_code == 0, defined.output
	assert defined.output.trim_space() == 'defined'
	assert fallback.exit_code == 0, fallback.output
	assert fallback.output.trim_space() == 'default'
	assert enabled.exit_code == 0, enabled.output
	assert enabled.output.trim_space() == 'defined'

	known := results[5]
	assert known.exit_code == 0, known.output
	assert !known.output.contains('custom compile-time flag'), known.output
}
