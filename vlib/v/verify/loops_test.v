module verify

import os

fn test_literal_range_loop_generation() ! {
	for bits in [32, 64] {
		program := generate('range.v', 'fn f() {
			mut total := 0
			for i in 0 .. 4 {
				local := i
				total += local
				assert total >= 0
			}
			for _ in 2 .. 2 { total = 99 }
			assert total == 6
		}', bits)!
		assert program.functions == 1
		assert program.obligations.filter(it.description.starts_with('assertion:')).len == 5
	}
}

fn test_literal_range_loop_unsupported_forms_fail_closed() {
	cases := [
		'fn f(n int) { for i in 0 .. n { assert i >= 0 } }',
		'fn f() { for i in 0 .. 65 { assert i >= 0 } }',
		'fn f() { for i in 0 .. 1 { break } }',
		'fn f() { for i in 0 .. 1 { continue } }',
		'fn f() { for i in 0 .. 0 { defer { assert false } } }',
		'fn f() { for i in 0 .. 8 { for j in 0 .. 8 { assert i == j } } }',
		'fn f() { for i in 0 .. 1 { assert i == 0 }; assert i == 0 }',
	]
	for source in cases {
		_ := generate('unsupported_range.v', source, 64) or { continue }
		assert false, source
	}
}

fn test_literal_range_loop_solver_when_available() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	executable := os.getenv(if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' })
	solver := if executable != '' {
		executable
	} else {
		os.find_abs_path_of_executable(kind.str()) or {
			eprintln('Skipping range loop solver tests: install ${kind}')
			return
		}
	}
	config := SolverConfig{
		kind: kind
		executable: solver
		timeout_ms: 5000
	}
	for bits in [32, 64] {
		good := generate('range_good.v', 'fn f(flag bool) {
			mut total := 0
			for i in 1 .. 4 {
				local := i
				if flag { total += local }
			}
			for _ in 2 .. 2 { total = 99; assert false }
			assert !flag || total == 6
			assert flag || total == 0
		}', bits)!
		for obligation in good.obligations {
			result := check(obligation, config)!
			assert result.status == .proved, obligation.description
		}
		bad := generate('range_bad.v', 'fn f() {
			mut total := 0
			for i in 0 .. 4 { total += i }
			assert total == 5
		}', bits)!
		last := bad.obligations.last()
		assert check(last, config)!.status == .disproved
		early := generate('range_return.v', 'fn f(flag bool) int {
			for i in 1 .. 3 {
				if flag { assert i == 1; return i }
			}
			return 0
		}', bits)!
		for obligation in early.obligations {
			assert check(obligation, config)!.status == .proved
		}
	}
}
