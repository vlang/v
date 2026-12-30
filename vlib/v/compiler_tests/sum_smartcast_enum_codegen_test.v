module v3tests

import os

const smartcast_enum_dir = os.join_path(os.vtmp_dir(), 'v_sum_smartcast_enum_${os.getpid()}')

fn testsuite_begin() {
	os.mkdir(smartcast_enum_dir) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(smartcast_enum_dir) or {}
}

// Share the build, but run the failing assertion in its own process.
fn run_smartcast_enum_case(name string) os.Result {
	bin := os.join_path(smartcast_enum_dir, 'program' + $if windows { '.exe' } $else { '' })
	if os.is_file(bin) {
		return os.exec([bin, name])
	}
	source := os.join_path(os.dir(@FILE), 'testdata', 'sum_smartcast_enum', 'main.v')
	return os.exec([@VEXE, '-silent', '-no-memory-limit', '-o', bin, 'run', source, name])
}

fn test_sum_smartcast_enum_comparison_codegen() {
	result := run_smartcast_enum_case('smartcast')
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == 'ok', result.output
}

fn test_assert_infix_runtime_values_codegen() {
	result := run_smartcast_enum_case('infix')
	assert result.exit_code != 0, result.output
	assert result.output.contains('V panic: Assertion failed...'), result.output
	assert result.output.contains('left value: 5 * 5'), result.output
	assert result.output.contains('right value: 77'), result.output
}
