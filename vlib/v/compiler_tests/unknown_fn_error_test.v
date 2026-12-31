import os
import v.compiler_tests.testdir

// test_unknown_function_stops_in_type_checker validates this v3 regression case.
fn test_unknown_function_stops_in_type_checker() {
	root := testdir.create('v_unknown_fn_error')!
	defer { os.rmdir_all(root) or {} }
	bad_bin := os.join_path(root, 'v_unknown_fn_error_input')
	bad_src := bad_bin + '.v'
	os.write_file(bad_src, 'fn main() {\n\tx := missing_fn()\n\tprintln(x)\n}\n')!
	result := os.exec([@VEXE, bad_src, '-b', 'c', '-o', bad_bin])
	assert result.exit_code != 0, result.output
	assert result.output.contains('unknown function: missing_fn'), result.output
	assert !result.output.contains('C compilation failed'), result.output
}
