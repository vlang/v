module verify

import os

fn expansion_solver() ?SolverConfig {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	executable := os.getenv(if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' })
	solver := if executable != '' {
		executable
	} else {
		os.find_abs_path_of_executable(kind.str()) or {
			eprintln('Skipping expansion solver tests: install ${kind}')
			return none
		}
	}
	return SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 10000
	}
}

// expect_results checks every obligation, expecting failures exactly for the
// descriptions that contain one of `failing`.
fn expect_results(program Program, failing []string) ! {
	config := expansion_solver() or { return }
	for obligation in program.obligations {
		result := check(obligation, config)!
		key := '${obligation.function_name}: ${obligation.description}'
		if failing.any(key.contains(it)) {
			assert result.status == .disproved, key
		} else {
			assert result.status == .proved, key
		}
	}
}

fn test_conditional_loops_expand_with_jumps() ! {
	for bits in [32, 64] {
		program := generate_partial('loops.v', 'fn early(a u32) u32 {
	mut q := a
	mut n := u32(0)
	for q > 0 {
		q = q >> 1
		n++
		if n == 3 {
			break
		}
	}
	assert n <= 3
	assert q == 0 || n == 3
	return n
}
fn odd(limit u8) u8 {
	mut i := u8(0)
	mut count := u8(0)
	for i < 4 {
		i++
		if i & 1 == 0 {
			continue
		}
		count++
	}
	assert count == 2
	return count
}
fn long(a u32) u32 {
	mut q := a
	mut n := u32(0)
	for q > 0 {
		q = q >> 1
		n++
	}
	return n
}
fn down(a u8) u8 {
	mut x := a
	x--
	return x
}
', bits)!
		assert program.functions == 4
		assert program.obligations.any(it.description.starts_with('loop exits within 8 iterations'))
		expect_results(program, ['long: loop exits within', 'down: subtraction does not overflow'])!
	}
	// Jumps outside expanded loops, labels and loops without a condition remain unsupported.
	for source in ['fn f() { for i in 0 .. 3 { if i == 1 { break } } }',
		"fn f(x int) { for x > 0 { assert x > 0, 'invariant'\n break } }", 'fn f() { for {} }',
		'fn f(x int) { outer: for x > 0 { break outer } }'] {
		rejected := generate_partial('jumps.v', source, 64)!
		assert rejected.functions == 0, source
	}
}

fn test_panic_ends_a_path() ! {
	program := generate_partial('panic.v', "fn quotient(y u32) u32
	ensures result <= 10
{
	if y == 0 {
		panic('zero')
	}
	return 10 / y
}
const message = 'never'
fn reached(x int) int {
	if x > 0 {
		panic(message)
	}
	assert x > 0
	return x
}
", 64)!
	assert program.functions == 2
	expect_results(program, ['reached: assertion'])!
}

fn test_unnamed_multiple_returns() ! {
	program := generate_partial('pairs.v', 'fn order(a u32, b u32) (u32, u32) {
	if a < b {
		return a, b
	}
	return b, a
}
fn forward(a u32, b u32) (u32, u32) {
	return order(a, b)
}
fn wide(x u32, y u32) (u64, bool) {
	return u64(x) * u64(y), x < y
}
fn caller(a u32) u32 {
	_, hi := forward(a, 3)
	product, smaller := wide(a, 2)
	assert product <= 8589934590 || smaller
	return hi
}
', 64)!
	assert program.functions == 4
	// Unnamed slots have no contract, so the caller learns nothing about them.
	expect_results(program, ['caller: assertion'])!
}

fn test_literal_comparisons_floats_and_bool_casts() ! {
	program := generate_partial('values.v', 'fn compare(y u16) int {
	if y >= 1 << 8 {
		return 1
	}
	return 0
}
fn floats(x f64) bool {
	assert 2.2250738585072014e-308 > 0.0
	assert 1e-3 == 0.001
	assert 1.5e2 == 150.0
	return x * u64(4) == x + x + x + x
}
fn flag(a u64, b u64) u64 {
	c := u64(a < b)
	assert c <= 1
	assert (c == 1) == (a < b)
	return c
}
', 64)!
	assert program.functions == 3
	// Arithmetic with a composed literal still needs an explicit width.
	mixed := generate_partial('mixed.v', 'fn f(y u16) u16 { return y + (1 << 8) }', 64)!
	assert mixed.functions == 0
	expect_results(program, [])!
}

fn test_invariant_loops_forget_incremented_locals() ! {
	program := generate_partial('havoc.v', "fn count(limit int)
	requires limit >= 0
{
	mut i := 0
	for i < limit {
		assert i >= 0, 'invariant'
		assert i <= limit, 'invariant'
		i++
	}
	assert i == limit
	assert i == 0
}
", 64)!
	assert program.functions == 1
	// `i++` writes `i`, so the loop head and exit must not keep its initial value.
	expect_results(program, ['assert i == 0'])!
}
