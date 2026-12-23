import os
import v.compiler_tests.method_form

fn test_generic_value_errors_are_reported_before_c_generation() ! {
	dir := os.join_path(os.vtmp_dir(), 'generic_value_errors_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.v')
	program := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'compiler_tests', 'testdata',
		'generic_value_errors.vv'))!
	methods := method_form.of(program) or { panic('missing generic method fixture') }
	expected := [
		'8:7: error: `Point` must be initialized',
		'15:10: error: return type mismatch, it should be `int`, but it is instead `string`',
		'21:6: error: cannot assign to `s`: expected `string`, not `int`',
		'27:7: error: invalid right operand: string += int',
		'27:7: error: cannot assign to `s`: expected `string`, not `int`',
		'32:9: error: operator `+` cannot concatenate `int` and `string`',
		'36:11: error: invalid array element: expected `int`, not `Value`',
		'41:24: error: array_init: no type specified (maybe: `[]Type{}` instead of `[]`)',
		'41:28: error: array_init: no type specified (maybe: `[]Type{}` instead of `[]`)',
		'46:7: error: cannot assign a `none` value to a variable',
		'64:7: error: `string` must be initialized',
	]
	for fixture in [program, methods.source] {
		os.write_file(source, fixture)!
		mut jobs := []thread os.Result{}
		for i, flags in [['-check'], ['-no-parallel', '-check'], []string{}] {
			jobs << spawn os.exec([@VEXE, '-nocolor', '-message-limit', '100', ...flags, '-o',
				os.join_path(dir, 'program_${i}'), source])
		}
		for result in jobs.wait() {
			assert result.exit_code == 1, result.output
			assert !result.output.contains('C compilation error'), result.output
			errors := result.output.split_into_lines().filter(it.contains(': error: ')).map(it.all_after('main.v:'))
			assert errors == expected, result.output
		}
	}
}
