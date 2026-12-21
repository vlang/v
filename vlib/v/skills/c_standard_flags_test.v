import os
import v.pref
import v.cmdexec

// Keep the standard-selection examples in v-workflow/references/FLAGS.md accurate.
fn test_c_standard_skill_claims() {
	assert pref.c_effective_standard('', '') == 'gnu11'
	assert pref.c_effective_standard('', 'iso') == 'c11'
	assert pref.c_effective_standard('c99', 'gnu') == 'gnu99'
	assert pref.c_effective_standard('gnu11', 'iso') == 'c11'
	assert pref.cxx_std_is_valid('c++20')
	assert !pref.c_std_is_valid('c45')
	assert !pref.cxx_std_is_valid('c++45')
	for option in ['-std', '-c-extensions', '-cxx-std'] {
		assert pref.option_may_consume_value(option)
	}
}

fn test_c_standard_skill_flags_reach_the_compiler() {
	root := os.join_path(os.vtmp_dir(), 'skill_c_standard_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, "fn main() { println('dialect') }\n")!
	mut checks := []thread os.Result{}
	for args in [
		['-check', '-std=c11', source],
		['-check', '-std=gnu11', '-c-extensions=iso', source],
		['-check', '-cxx-std=c++20', source],
		['-check', '-strict-c', source],
	] {
		checks << spawn cmdexec.run(@VEXE, args)
	}
	// Check invalid options while the compiler checks the valid inputs.
	mut rejected := []os.Result{}
	for args in [
		['-std=c45', source],
		['-cxx-std=c++45', source],
		['-std'],
		['-c-extensions'],
		['-cxx-std'],
	] {
		rejected << cmdexec.run(@VEXE, args)
	}
	output := os.join_path(root, 'main.c')
	downgrade := cmdexec.run(@VEXE, ['-cc', 'tcc', '-std=c23', '-error-c-std-downgrade', '-o',
		output, source])
	for result in checks.wait() {
		assert result.exit_code == 0, result.output
	}
	for result in rejected {
		assert result.exit_code != 0, result.output
	}
	assert downgrade.exit_code != 0, downgrade.output
	assert downgrade.output.contains('TinyCC compatibility policy maps requested C23 to C99'), downgrade.output
}
