module verify

import os

fn test_generate_tracks_assertions_and_inputs() ! {
	source := 'module main\n\nfn identity(value int, condition bool) {\n    assert value == value\n    assert condition || !condition\n}\n'
	program := generate('identity.v', source, 32)!
	assert program.functions == 1
	assert program.obligations.len == 2
	first := program.obligations[0]
	assert first.function_name == 'identity'
	assert first.file == 'identity.v'
	assert first.line == 4
	assert first.column == 5
	assert first.description.len > 0
	assert first.inputs.len == 2
	assert first.inputs[0].name == 'value'
	assert first.inputs[0].type_name == 'int'
	assert first.inputs[1].name == 'condition'
	assert first.inputs[1].type_name == 'bool'
	assert first.inputs[0].symbol != first.inputs[1].symbol
	assert first.query().contains('(_ BitVec 32)')
	assert first.query().contains('(check-sat)')
	assert program.obligations[1].line == 5
	assert program.obligations[1].inputs.len == 2
}

fn test_generate_keeps_functions_independent() ! {
	program := generate('separate.v', 'fn first(value int) {
		assert value == value
	}
	fn second(value bool) {
		assert value || !value
	}', 64)!
	assert program.functions == 2
	assert program.obligations.len == 2
	assert program.obligations[0].function_name == 'first'
	assert program.obligations[1].function_name == 'second'
	assert program.obligations[0].inputs[0].type_name == 'int'
	assert program.obligations[1].inputs[0].type_name == 'bool'
	assert program.obligations[0].query().contains('(_ BitVec 64)')
}

fn test_generate_does_not_interpret_comments_as_code() ! {
	source := r'// $if false { @[if disabled ?] #flag @LINE
	/* [translated] __global value int
	   unsafe { assert false } */
	fn identity(value int) {
		// $compile_error("not code")
		assert value == value
	}'
	program := generate('comments.v', source, 64)!
	assert program.functions == 1
	assert program.obligations.len == 1
}

fn test_generate_rejects_parser_transformations_before_they_disappear() {
	cases := [
		r'@[if disabled ?]
		fn hidden() { assert false }
		fn visible() { assert true }',
		r'[if disabled ?]
		fn hidden() { assert false }
		fn visible() { assert true }',
		r'@[translated]
		module main
		fn visible() { assert true }',
		r'fn f() { @[some_attribute] assert true }',
		r'$if false { fn hidden() { assert false } }
		fn visible() { assert true }',
		r'fn f() { $if false { assert false }; assert true }',
		r'#flag -Dvalue=other
		fn f() { assert true }',
		r'#line 900 "different.v"
		fn f() { assert true }',
		r'fn f() { line := @LINE; assert line > 0 }',
		r'fn f() { static value := 1; assert value == 1 }',
		r'fn f() { shared value := 1; assert value == 1 }',
		r'fn f() { atomic value := 1; assert value == 1 }',
		r'fn f() { volatile value := 1; assert value == 1 }',
		r'fn f() { unsafe { assert true } }',
	]
	for source in cases {
		assert generation_rejects(source, 64), source
	}
}

fn test_generate_rejects_unsupported_constructs_in_every_branch() {
	cases := [
		'import os\nfn f() { assert true }',
		'const value = 1\nfn f() { assert value == 1 }',
		'struct Box { value int = 1 + 1 }\nfn f() { assert true }',
		'fn (value int) method() int { return value }\nfn g(x int) int { return x.method() }',
		'fn f() { assert true; if false { again: unsafe { goto again } } }',
		'fn f() { assert true; if false { unsupported() } }',
		'fn f() { assert true; return; unsupported() }',
		'fn f() { assert 1.0 == true }',
	]
	for source in cases {
		assert generation_rejects(source, 64), source
	}
}

fn test_generate_rejects_invalid_scalar_programs() {
	cases := [
		'fn f() { assert missing == 0 }',
		'fn f(value int, value int) { assert true }',
		'fn f() { value := 1; value := 2; assert true }',
		'fn f(value int) { if true { value := 1; assert value == 1 } }',
		'fn f() { value := 1; value = 2; assert value == 2 }',
		'fn f(value int) { value = 1; assert value == 1 }',
		'fn f(value int) { assert value == true }',
		'fn f(value int) { assert value }',
		'fn f(value int) { if value { assert true } }',
		'fn f() bool { assert true; return 1 }',
		'fn f() { assert true; return 1 }',
		'fn f(flag bool) { assert flag + flag == flag }',
		'fn f(flag bool) { if flag { local := 1; assert local == 1 }; assert local == 1 }',
		'fn f(value bool) { assert mut value }',
		'fn f() { assert true }\nfn f() { assert true }',
		'fn f() { assert }',
		'fn f() { assert true',
	]
	for source in cases {
		assert generation_rejects(source, 64), source
	}
}

fn test_generate_rejects_empty_work_and_invalid_word_sizes() {
	assert generation_rejects('', 64)
	empty := generate('empty.v', 'fn empty() {}', 64) or { panic(err) }
	assert empty.functions == 1
	assert empty.obligations.len == 0
	assert generation_rejects('fn f() { assert true }', 16)
	assert generation_rejects('fn f() { assert true }', 0)
}

fn test_generate_accepts_unambiguous_signed_minimum_expressions() ! {
	program32 := generate('min32.v', 'fn f() { assert ~2147483647 < 0 }', 32)!
	program64 := generate('min64.v', 'fn f() { assert ~9223372036854775807 < 0 }', 64)!
	assert program32.obligations.len == 1
	assert program64.obligations.len == 1
}

fn test_generate_rejects_literals_with_different_c_backend_semantics() {
	// These spellings can acquire C's octal, unsigned or 32-bit intermediate
	// semantics before a value is stored in a V int. Do not certify the wider model.
	cases := [
		'fn f() { assert 010 == 10 }',
		'fn f() { assert 0_10 == 10 }',
		'fn f() { assert ~0xffffffff == -4294967296 }',
		'fn f() { assert -1 < 2147483648 }',
		'fn f() { assert ~2147483648 == -2147483649 }',
		'fn f() { assert -2147483648 < 0 }',
		'fn f() { assert ~(-4294967296) > 0 }',
		'fn f() { assert (4294967296 ^ 6442450944) > 0 }',
		'fn f() { assert -9223372036854775808 < 0 }',
		'fn f(value int) { assert value >= -9223372036854775808 }',
		'fn f() { assert (+2147483647) + 1 == 2147483648 }',
		'fn f() { assert (+100000) * 100000 == 10000000000 }',
		'fn f() { assert (2147483647 | 0) + 1 == 2147483648 }',
		'fn f() { assert (2147483647 & 2147483647) + 1 == 2147483648 }',
		'fn f() { assert (2147483647 ^ 0) * 2 == 4294967294 }',
		'fn f() { assert -~2147483647 == 2147483648 }',
		'fn f() { assert (~0) - 2147483647 - 1 == -2147483649 }',
		'fn f() { assert 4294967296 * 4294967296 == 0 }',
	]
	for source in cases {
		assert !certifies(source, 64), source
	}
	assert generation_rejects('fn f() { assert 2147483647 + 1 < 0 }', 32)
	assert !certifies('fn f() { assert -2147483648 < 0 }', 32)
	assert !certifies('fn f() { assert -(-2147483648) == -2147483648 }', 32)
	assert !certifies('fn f() { value := 2147483648; assert value > 0 }', 32)
	assert !certifies('fn f() { value := 9223372036854775808; assert value > 0 }', 64)
	assert generation_rejects('fn f(value int) { assert value + (1 + 2) - value == 3 }',
		32)
}

fn test_generate_accepts_scalar_returns_on_both_paths() ! {
	program := generate('returns.v', 'fn choose(flag bool) int {
		assert flag || !flag
		if flag { return 1 } else { return 2 }
	}', 64)!
	assert program.functions == 1
	assert program.obligations.len == 1
}

fn generation_rejects(source string, bits int) bool {
	generate('rejected.v', source, bits) or { return true }
	return false
}

// certifies reports whether every goal of a program is proved.
fn certifies(source string, bits int) bool {
	program := generate('literals.v', source, bits) or { return false }
	solver := os.find_abs_path_of_executable('z3') or { return false }
	for goal in program.obligations {
		result := check(goal, SolverConfig{ executable: solver, timeout_ms: 5000 }) or {
			return false
		}
		if result.status != .proved { return false }
	}
	return true
}

struct ProofCase {
	name     string
	source   string
	bits     int = 64
	statuses []Status
}

fn test_generated_conditions_with_solver_when_available() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	executable := os.getenv(if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' })
	solver := if executable != '' {
		executable
	} else {
		os.find_abs_path_of_executable(kind.str()) or {
			eprintln('Skipping generated-condition solver tests: install ${kind} or set its executable')
			return
		}
	}
	cases := [
		ProofCase{
			name:     'unambiguous_integer_literals'
			source:   'fn f() {
				assert 0 == 0
				assert 0xff == 255
				assert 0o17 == 15
				assert 0b1010 == 10
				assert 1_000 == 1000
				assert -0x7f == -127
				assert ~9223372036854775807 < 0
			}'
			statuses: [.proved, .proved, .proved, .proved, .proved, .proved, .proved]
		},
		ProofCase{
			name:     'literal_values_stored_as_int'
			source:   'fn f() {
				maximum := 2147483647
				minimum := ~2147483647
				assert maximum + 1 > maximum
				assert minimum - 1 < minimum
				assert -minimum > 0
			}'
			statuses: [.proved, .proved, .proved]
		},
		ProofCase{
			name:     'boolean_laws'
			source:   'fn f(a bool, b bool) {
				assert !(a && b) == (!a || !b)
				assert (a || b) == (b || a)
			}'
			statuses: [.proved, .proved]
		},
		ProofCase{
			name:     'branch_assignment'
			source:   'fn f(value int, flag bool) {
				mut result := value
				if flag { result = value + 1 } else { result = value - 1 }
				assert !flag || result == value + 1
				assert flag || result == value - 1
			}'
			statuses: [.proved, .proved]
		},
		ProofCase{
			name:     'branch_without_else'
			source:   'fn f(value int, flag bool) {
				mut result := value
				if flag { result = value + 1 }
				assert !flag || result == value + 1
				assert flag || result == value
			}'
			statuses: [.proved, .proved]
		},
		ProofCase{
			name:     'nested_early_returns'
			source:   'fn f(value int) {
				if value >= 0 { if value > 10 { return } } else { return }
				assert value >= 0 && value <= 10
			}'
			statuses: [.proved]
		},
		ProofCase{
			name:     'condition_snapshot'
			source:   'fn f(input bool) {
				mut flag := input
				mut result := 0
				if flag { flag = false; result = 1 }
				else { flag = true; result = 2 }
				assert flag != input
				assert (!input && result == 2) || (input && result == 1)
			}'
			statuses: [.proved, .proved]
		},
		ProofCase{
			name:     'returned_assignment'
			source:   'fn f(input int, flag bool) {
				mut result := input
				if flag { result = input + 1; return }
				assert result == input
			}'
			statuses: [.proved]
		},
		ProofCase{
			name:     'wrapping_cancellation'
			source:   'fn f(value int, amount int) {
				mut result := value
				result += amount
				result -= amount
				assert result == value
				assert (value ^ amount) ^ amount == value
				assert ~(~value) == value
			}'
			statuses: [.proved, .proved, .proved]
		},
		ProofCase{
			name:     'false_assertion'
			source:   'fn f() { assert false }'
			statuses: [.disproved]
		},
		ProofCase{
			name:     'assertions_are_obligations'
			source:   'fn f(value int) {
				assert value == 0
				assert value != 0
			}'
			statuses: [.disproved, .disproved]
		},
		ProofCase{
			name:     'overflow32'
			source:   'fn f(value int) { assert value + 1 > value }'
			bits:     32
			statuses: [.disproved]
		},
		ProofCase{
			name:     'overflow64'
			source:   'fn f(value int) { assert value + 1 > value }'
			statuses: [.disproved]
		},
		ProofCase{
			name:     'minimum_negation'
			source:   'fn f(value int) {
				if value < 0 { assert -value > 0 }
			}'
			statuses: [.disproved]
		},
		ProofCase{
			name:     'target_width32'
			source:   'fn f(value int) {
				assert value != 2147483647 || value + 1 < value
			}'
			bits:     32
			statuses: [.proved]
		},
		ProofCase{
			name:     'target_width64'
			source:   'fn f(value int) {
				assert value != 2147483647 || value + 1 < value
			}'
			statuses: [.disproved]
		},
		ProofCase{
			name:     'sibling_scope'
			source:   'fn f(flag bool) {
				if flag { local := 1; assert local == 1 }
				else { local := 2; assert local == 2 }
				assert flag || !flag
			}'
			statuses: [.proved, .proved, .proved]
		},
	]
	for test_case in cases {
		program := generate('${test_case.name}.v', test_case.source, test_case.bits)!
		assertions := program.obligations.filter(it.description.starts_with('assertion:'))
		assert assertions.len == test_case.statuses.len, test_case.name
		for index, obligation in assertions {
			result := check(obligation, SolverConfig{ kind: kind, executable: solver, timeout_ms: 5000 })!
			assert result.status == test_case.statuses[index], '${test_case.name}: ${result}'
		}
	}
}
