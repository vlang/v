module main

import os

fn test_translated_scalar_rules_do_not_leak_into_regular_files() {
	root := os.join_path(os.vtmp_dir(), 'v3_translated_scalars_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	translated_cases := {
		'bitwise':    ['fn check_bitwise() { _ = 3 ^ 1.5 }', 'right type of `^` cannot be non-integer']
		'division':   ['fn check_division() { _ = 3 / 0 }', 'division by zero']
		'containers': [
			'fn check_containers() { mut values := [1]; flags := [true]; values = flags; if values { println(values) }; _ = !values }',
			'expected `[]int`, not `[]bool`',
			'non-bool type `[]int`',
			'can only be used with bool types',
		]
	}
	for name, fixture in translated_cases {
		os.write_file(os.join_path(root, '${name}.v'), '@[translated]\nmodule main\n${fixture[0]}\n')!
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main
enum Code { zero one }
fn numeric(value int) int { return value }
fn main() {
	mut value := int(0)
	value = Code.one
	value = true
	flag := char(0)
	_ = !flag
	if flag && value { println(value) }
	_ = numeric(Code.one)
	_ = 4 - Code.one
	_ = 4 + Code.one
	value += true
	value -= Code.one
	_ = 3 ^ true
	mut state := Code.zero
	state++
	mut character := char(0)
	character--
	mut boolean := false
	boolean++
	check_bitwise()
	check_division()
	check_containers()
}
')!
	mut compiler := [@VEXE]
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') == 'sanitize-address-clang-without-gc' {
			compiler << '-glibc'
		}
	}
	for flags in [[]string{}, ['-no-parallel']] {
		result := os.exec([...compiler, ...flags, '-message-limit', '100', '-check', root])
		assert result.exit_code != 0, result.output
		diagnostics := result.output.split_into_lines().filter(it.contains(': error: '))
		ordinary := diagnostics.filter(it.contains('main.v:'))
		assert ordinary.any(it.contains('expected `int`, not `Code`')), result.output
		assert ordinary.any(it.contains('expected `int`, not `bool`')), result.output
		assert ordinary.any(it.contains('can only be used with bool types')), result.output
		assert ordinary.any(it.contains('left operand for `&&` is not a boolean')), result.output
		assert ordinary.any(it.contains('cannot use `Code` as `int` in argument')), result.output
		assert ordinary.any(it.contains('infix expr: cannot use `Code` (right expression) as `int literal`')), result.output
		assert ordinary.any(it.contains('invalid right operand: int += bool')), result.output
		assert ordinary.any(it.contains('invalid right operand: int -= Code')), result.output
		assert ordinary.any(it.contains('right type of `^` cannot be non-integer type `bool`')), result.output
		assert ordinary.any(it.contains('invalid operation: ++ (non-numeric type `Code`)')), result.output
		assert ordinary.any(it.contains('invalid operation: -- (non-numeric type `char`)')), result.output
		assert ordinary.any(it.contains('invalid operation: ++ (non-numeric type `bool`)')), result.output
		for name, fixture in translated_cases {
			for message in fixture[1..] {
				assert diagnostics.any(it.contains('${name}.v:') && it.contains(message)), result.output
			}
		}
	}
}
