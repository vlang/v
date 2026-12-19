import os

// `v test` builds several _test.v files into one binary. A `main` generic named like a
// module's generic (`decode_elements[int]`, `generic_names.decode_elements[int]`) has
// the same bare specialization name, `decode_elements_T_v_int`. When the module's
// declaration came first, cgen gave `main`'s call the module's parameters and appended
// its default `DecodeOptions` argument: "too many arguments to function call".
fn test_main_generic_keeps_its_parameters_after_a_same_named_module_generic() {
	root := os.join_path(os.vtmp_dir(), 'main_and_module_generic_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	first := os.join_path(root, 'first_test.v')
	second := os.join_path(root, 'second_test.v')
	os.write_file(first, 'import v.tests.testdata.generic_names

fn test_module_generic() {
	assert generic_names.decode_elements([1, 2])! == [3, 4]
}
')!
	os.write_file(second, "fn decode_elements[T](values []T) string {
	return 'main \${values.len}'
}

fn test_main_generic() {
	assert decode_elements([1, 2]) == 'main 2'
}
")!
	for order in [[first, second], [second, first]] {
		output := os.join_path(root, 'tests')
		build := os.exec([@VEXE, '-o', output, order[0], order[1]])
		assert build.exit_code == 0, build.output
		run := os.exec([output])
		assert run.exit_code == 0, run.output
	}
}
