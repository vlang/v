module main

import os

fn voidptr_slot_check(name string, cases [][]string) !os.Result {
	root := os.join_path(os.vtmp_dir(), 'voidptr_slot_${name}_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut calls := []string{cap: cases.len}
	for i, params in cases {
		os.write_file(os.join_path(root, 'case_${i}.v'), voidptr_slot_source(i, params[0],
			params[1]))!
		calls << 'check_${i}()'
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main\nfn main() { ${calls.join('; ')} }\n')!
	return os.exec([@VEXE, '-message-limit', '10000', '-check', root])
}

fn voidptr_slot_source(index int, field_param string, fn_param string) string {
	imports := if field_param == '&os.Result' { 'import os' } else { '' }
	return 'module main
${imports}
struct Hooks${index} {
	hook fn (${field_param}) int
}
fn impl_${index}(slot ${fn_param}) int {
	return 0
}
fn check_${index}() {
	h := Hooks${index}{
		hook: impl_${index}
	}
	_ = h
}
'
}

// C translated by c2v declares a `void (**pxFunc)(...)` parameter as `&voidptr` in a
// function definition and as `&fn (...)` in a struct field: a `&voidptr` parameter
// stands for a pointer to any pointer-sized slot, at the same depth.
fn test_voidptr_slot_parameters_match_pointer_slots() {
	callback_slots := voidptr_slot_check('callback', [['&fn (int) int', '&voidptr'],
		['&voidptr', '&fn (int) int']])!
	assert callback_slots.exit_code == 0, callback_slots.output
	for i, params in [['&&i32', '&voidptr'], ['&&&i32', '&&voidptr'], ['&&fn (int) int', '&&voidptr']] {
		result := voidptr_slot_check('ok${i}', [params])!
		assert result.exit_code == 0, '${params}: ${result.output}'
	}
}

// A `&voidptr` parameter does not stand for a pointer to a value: the callee would store
// a pointer in an `i32` or a struct.
fn test_voidptr_slot_parameters_reject_value_slots() {
	cases := [['&i32', '&voidptr'], ['&voidptr', '&i32'], ['&&i32', '&&voidptr'],
		['&os.Result', '&voidptr'], ['&&&i32', '&voidptr'], ['&voidptr', '&&&i32'],
		['&&&&i32', '&&voidptr'], ['&&voidptr', '&&&&i32'], ['&&fn (int) int', '&voidptr'],
		['&voidptr', '&&fn (int) int']]
	result := voidptr_slot_check('bad', cases)!
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines().filter(it.contains(': error: ')
		&& it.contains('cannot assign to field `hook`'))
	for i, params in cases {
		assert diagnostics.any(it.contains('case_${i}.v:')), '${params}: ${result.output}'
	}
}
