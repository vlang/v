module verify

import os

// Integer to float casts, string if expressions and comparisons of strings of
// unknown length.

fn conversions_config() ?SolverConfig {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		return none
	}
	return SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 10000
	}
}

fn conversion_statuses(program Program, name string, config SolverConfig) ![]Status {
	mut result := []Status{}
	for goal in program.obligations.filter(it.function_name == name
		&& it.description.starts_with('assertion')) {
		result << check(goal, config)!.status
	}
	return result
}

fn test_float_casts_string_branches_and_string_comparisons_are_checked() ! {
	config := conversions_config() or { return }
	program := generate_partial('conversions.v', "fn casts(x int, u u8) {
	y := f64(x)
	if x == 3 {
		assert y == 3.0
	}
	z := f32(u)
	if u == 255 {
		assert z == f32(255)
	}
}
fn branches(b bool) {
	p := if b { '--' } else { '-' }
	if b {
		assert p.len == 2
	} else {
		assert p[0] == `-`
	}
}
fn truncates(x f64) {
	if x >= 0.0 && x < 100.0 {
		n := int(x)
		assert n >= 0 && n < 100
	}
	assert int(-2.7) == -2
}
fn strings(a string, b string) {
	if a == b {
		assert a.len == b.len
	}
}
", 64)!
	for name in ['casts', 'branches', 'truncates', 'strings'] {
		assert program.skipped.all(it.function_name != name), program.skipped.str()
		for status in conversion_statuses(program, name, config)! {
			assert status == .proved, name
		}
	}
}

fn test_rounded_casts_and_unknown_string_bytes_are_not_trusted() ! {
	config := conversions_config() or { return }
	for label, source in {
		'rounding to f32':        'fn check(x int) {
	if x == 16777217 {
		assert f64(f32(x)) == f64(x)
	}
}
'
		'equal lengths':          'fn check(a string, b string) {
	if a.len == b.len {
		assert a == b
	}
}
'
		'unequal strings':        'fn check(a string, b string) {
	assert a != b
}
'
		'branch of other length': "fn check(b bool) {
	p := if b { '--' } else { '-' }
	assert p.len == 2
}
"
	} {
		program := generate_partial('conversions.v', source, 64)!
		assert program.skipped.len == 0, label
		for status in conversion_statuses(program, 'check', config)! {
			assert status != .proved, label
		}
	}
}

fn test_float_to_integer_casts_must_fit() ! {
	config := conversions_config() or { return }
	program := generate_partial('conversions.v', 'fn check(x f64, y f64) {
	_ := int(x)
	if y > -1.0 && y < 4294967296.0 {
		_ := u32(y)
	}
}
', 64)!
	goals := program.obligations.filter(it.description.contains('float conversion'))
	assert goals.len == 2
	assert check(goals[0], config)!.status != .proved
	assert check(goals[1], config)!.status == .proved
}
