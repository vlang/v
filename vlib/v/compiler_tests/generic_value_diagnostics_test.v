import arrays.parallel
import os
import v.compiler_tests.method_form

fn test_generic_value_errors_are_reported_before_c_generation() ! {
	dir := os.join_path(os.vtmp_dir(), 'generic_value_errors_${os.getpid()}')
	defer { os.rmdir_all(dir) or {} }
	program := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'compiler_tests', 'testdata',
		'generic_value_errors.vv'))!
	// Both forms use the same Point and Value. Leave blank lines in their place
	// in the method file so the diagnostic positions stay identical.
	declarations := program.all_before('fn ')
	method_program := '\n'.repeat(declarations.count('\n')) + program[declarations.len..]
	methods := method_form.of(method_program) or { panic('missing generic method fixture') }
	os.mkdir_all(dir)!
	os.write_file(os.join_path(dir, 'functions.v'), program.replace('fn main()', 'fn check_functions()'))!
	os.write_file(os.join_path(dir, 'methods.v'), methods.source.replace('fn main()', 'fn check_methods()'))!
	os.write_file(os.join_path(dir, 'main.v'), 'fn main() {\n\tcheck_functions()\n\tcheck_methods()\n}\n')!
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
	mut commands := [][]string{}
	for i, flags in [['-check'], ['-no-parallel', '-check'], []string{}] {
		commands << [@VEXE, '-nocolor', '-message-limit', '100', ...flags, '-o',
			os.join_path(dir, 'program_${i}'), dir]
	}
	results := parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 3)
	for result in results {
		assert result.exit_code == 1, result.output
		assert !result.output.contains('C compilation error'), result.output
		errors := result.output.split_into_lines().filter(it.contains(': error: ')).map(os.file_name(it))
		for file in ['functions.v', 'methods.v'] {
			actual := errors.filter(it.starts_with(file + ':')).map(it.all_after(':'))
			assert actual == expected, '${file}\n${result.output}'
		}
		assert errors.len == 2 * expected.len, result.output
	}
}
