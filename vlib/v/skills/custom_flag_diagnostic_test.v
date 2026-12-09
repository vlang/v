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
	for mode in [['-check'], ['-o', program]] {
		missing := os.exec([@VEXE, '-nocolor', ...mode, source])
		assert missing.exit_code != 0, missing.output
		assert missing.output.contains(':2:6: error: undefined ident: `skill_diagnostic_flag`'), missing.output
		assert missing.output.contains('pass `-d skill_diagnostic_flag` to define a custom compile-time flag'), missing.output
		assert missing.output.contains('use `\$if skill_diagnostic_flag ?` to allow it to be absent'), missing.output
	}
	defined := os.exec([@VEXE, '-d', 'skill_diagnostic_flag', '-o', program, 'run', source])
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
	for flags, expected in {
		'':                         'default'
		'-d skill_diagnostic_flag': 'defined'
	} {
		mut args := [@VEXE]
		if flags.len > 0 { args << flags.split(' ') }
		args << ['-o', program, 'run', source]
		optional := os.exec(args)
		assert optional.exit_code == 0, optional.output
		assert optional.output.trim_space() == expected
	}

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
