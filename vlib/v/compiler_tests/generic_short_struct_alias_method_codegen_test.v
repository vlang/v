import os
import v.cmdexec
import v.tempname

fn test_generic_short_struct_and_alias_method_compile_without_fallback() {
	root := os.join_path(os.vtmp_dir(), 'v_generic_compat_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	vlib_dir := os.dir(os.dir(os.dir(@FILE)))
	fixture_env := {
		'VJOBS': '1'
	}
	fixtures := [
		'generic_fn_short_syntax_struct_param',
		'generic_fn_type_generic_method',
	]
	inputs := fixtures.map(os.join_path(vlib_dir, 'v/tests/generics', '${it}_test.v'))
	output := os.join_path(root, 'generic_compat')
	compile := cmdexec.run_in_merged_with_env(@VEXE, ['-gc', 'none', '-no-parallel', '-stats',
		'-skip-running', '-o', output, ...inputs], '', fixture_env)
	assert compile.exit_code == 0, compile.output
	run := cmdexec.run_in_merged_with_env(output, [], '', fixture_env)
	assert run.exit_code == 0, run.output
	// Each fixture has a test named after the file. Check that both ran.
	for name in fixtures {
		assert run.output.contains('test_${name}()'), 'missing ${name}: ${run.output}'
	}
}
