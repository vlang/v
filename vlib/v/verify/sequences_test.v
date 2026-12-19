module verify

import os

fn sequence_solver() ?SolverConfig {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	executable := os.getenv(if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' })
	if executable != '' { return SolverConfig{ kind: kind, executable: executable } }
	path := os.find_abs_path_of_executable(kind.str()) or { return none }
	return SolverConfig{ kind: kind, executable: path }
}

fn test_array_and_string_parameter_bounds_are_guarded() ! {
	config := sequence_solver() or { return }
	source := 'fn read(values []int, index int) int
		requires index >= 0 && index < values.len
		ensures result == values[index]
		{ return values[index] }
		fn guarded(text string) bool { return text.len == 0 || text[0] <= u8(255) }
		fn fixed(values [4]u16, index u8) u16
		requires index < 4
		ensures result == values[index]
		{ return values[index] }'
	program := generate('sequences.v', source, 64)!
	assert program.functions == 3
	assert program.obligations.any(it.smtlib.contains('QF_AUFBV'))
	assert program.obligations.any(it.inputs.any(it.name == 'values.len'))
	assert program.obligations.any(it.inputs.any(it.name == 'values[index]'))
	assert program.obligations.all(it.inputs.all(it.type_name !in ['array', 'string']))
	for obligation in program.obligations {
		assert check(obligation, config)!.status == .proved, obligation.description
	}
	negative := generate('array_counterexample.v', 'fn f(values []u8, index int)
		requires index >= 0 && index < values.len
		{ assert values[index] == 0 }', 64)!
	failed := negative.obligations.filter(it.description.starts_with('assertion:'))
	assert failed.len == 1
	result := check(failed[0], config)!
	assert result.status == .disproved
	assert result.detail.contains('values[index] =')
}

fn test_unchecked_index_reports_counterexample_lengths_and_indices() ! {
	config := sequence_solver() or { return }
	program := generate('bounds.v', 'fn unchecked(values []u8, index int) u8 { return values[index] }
		fn fixed(values [3]bool, index u64) bool { return values[index] }', 64)!
	assert program.obligations.len == 2
	for obligation in program.obligations {
		result := check(obligation, config)!
		assert result.status == .disproved
		assert result.detail.contains('index =')
		if obligation.function_name == 'unchecked' {
			assert result.detail.contains('values.len =')
		}
	}
}

fn test_immutable_literals_aliases_and_modular_reads_keep_contents() ! {
	config := sequence_solver() or { return }
	source := 'fn first(values []u8) u8
		requires values.len > 0
		ensures result == values[0]
		{ return values[0] }
		fn client() {
			values := [u8(7), 8, 9]
			alias := values
			assert alias.len == 3
			assert alias[2] == 9
			assert first(values) == 7
			text := "é"
			assert text.len == 2
			assert text[0] == u8(195)
			assert text[1] == u8(169)
		}'
	program := generate('contents.v', source, 64)!
	assert program.obligations.any(it.function_name == 'client' && 'first' in it.dependencies)
	for obligation in program.obligations {
		assert check(obligation, config)!.status == .proved, obligation.description
	}
}

fn test_constant_tables_are_checked_without_assuming_unknown_contents() ! {
	config := sequence_solver() or { return }
	program := generate_partial('table.v', 'const table = [u8(10), 20, 30]!
		const mask = u64(0xff)
		const stored_byte = ~u8(0)
		fn table_value(index u8) u8 {
			if index < 3 { assert table[index] >= 10; return table[index] }
			return 0
		}
		fn mask_value(value u64) u64 { return value & mask }
		fn builtin_limits() { assert max_u64 > u64(9223372036854775807); assert stored_byte == u8(255) }', 64)!
	assert program.skipped.len == 0, '${program.skipped}'
	assert program.functions == 3
	for obligation in program.obligations {
		assert check(obligation, config)!.status == .proved, obligation.description
	}
}

fn test_mutable_aliases_nested_elements_slices_and_effectful_constants_fail_closed() {
	cases := [
		'fn f(mut values []int, other []int) { values[0] = 1 }',
		'fn f() { mut values := [1, 2]; alias := values; values[0] = 0; assert alias[0] == 1 }',
		'fn f(mut values []int) []int { return values }\nfn g() { mut a := [1]; r := f(mut a); a[0] = 2; assert r[0] == 1 }',
		'fn f(values []int) []int { return values }\nfn g() { mut a := [1]; r := f(a); a[0] = 2; assert r[0] == 1 }',
		'fn f(values [][]int) int { return values[0][0] }',
		'fn f(values []int) { other := values[..1]; assert other.len == 1 }',
		'const value = helper()\nfn helper() int {return 1}\nfn f(){assert value == 1}',
		'const value = u16(1) | u16(2)\nfn f(){assert value < 0}',
	]
	for source in cases {
		program := generate_partial('unsupported_container.v', source, 64) or { continue }
		assert program.skipped.len > 0, source
	}
}

fn test_cvc5_accepts_array_queries_and_scalar_element_observations() ! {
	solver_name := os.getenv_opt('CVC5_EXE') or { 'cvc5' }
	executable := os.find_abs_path_of_executable(solver_name) or { return }
	config := SolverConfig{ kind: .cvc5, executable: executable }
	program := generate('array_solver.v', 'fn f(values []u8, index int)
		requires index >= 0 && index < values.len
		{ assert values[index] == values[index] }
		fn literal() { values := [u16(100), 200]; assert values[1] == 200 }', 64)!
	for obligation in program.obligations {
		assert check(obligation, config)!.status == .proved, obligation.description
	}
}

fn test_fixed_array_parameters_have_distinct_symbols_from_scalar_parameters() ! {
	program := generate('fixed_parameters.v', 'fn f(left [2]int, right [2]int, index int)
		requires index >= 0 && index < 2
		{ assert left[index] == left[index]; assert right[index] == right[index] }', 64)!
	query := program.obligations.last().smtlib
	assert query.contains('(declare-fun p0 () (Array')
	assert query.contains('(declare-fun p1 () (Array')
	assert query.contains('(declare-fun p2 () (_ BitVec 64))')
	mut configurations := []SolverConfig{}
	if config := sequence_solver() { configurations << config }
	cvc5_name := os.getenv_opt('CVC5_EXE') or { 'cvc5' }
	if path := os.find_abs_path_of_executable(cvc5_name) {
		configurations << SolverConfig{ kind: .cvc5, executable: path }
	}
	for config in configurations {
		for obligation in program.obligations {
			assert check(obligation, config)!.status == .proved
		}
	}
}
