module verify

import os

const counter_source = "struct Counter {
mut:
	value int
	done bool
}
fn (c Counter) read(limit int) int
{
	if c.value > limit { return limit }
	return c.value
}

fn count(n int, stop bool) int
	requires n >= 0
	ensures result == n
{
	mut c := Counter{}
	initial := c
	for c.value < n {
		assert c.value >= 0, 'invariant'
		assert c.value <= n, 'invariant'
		if stop { return n }
		c.value += 1
	}
	assert !c.done
	assert initial.value == 0
	return c.read(n)
}"

fn test_invariant_struct_and_method_obligations() ! {
	for bits in [32, 64] {
		program := generate('counter.v', counter_source, bits)!
		assert program.functions == 2
		assert program.obligations.filter(it.description.starts_with('loop invariant entry')).len == 2
		assert program.obligations.filter(it.description.starts_with('loop invariant preservation')).len == 2
		assert program.obligations.last().dependencies.len == 0
		assert program.obligations.last().inputs.any(it.name == 'loop c.value')
	}
}

fn test_method_resolution_across_files() ! {
	program := generate_sources([
		SourceFile{
			file:        'use.v'
			module_name: 'app'
			source:      'module app
				fn good() { item := Box{x:1}; assert item.get() == 1 }
				fn bad(other Other) { assert other.get() == 0 }
				fn recursive(b Box) { b.recurse() }'
		},
		SourceFile{
			file:        'defs.v'
			module_name: 'app'
			source:      'module app
				struct Box { x int }
				struct Other { x int }
				fn (b Box) get() int { assert b.x > 0; return b.x }
				fn (b Other) get() int { again: unsafe { goto again }
				return 0 }
				fn (b Box) recurse() { b.recurse() }'
		},
	], 64)!
	// Calls to the skipped method and to the recursive one are abstract, so their
	// callers are checked without depending on them.
	assert program.functions == 5, program.skipped.str()
	assert program.skipped.len == 1
	assert program.skipped[0].function_name == 'app.Other.get'
	// The caller repeats the goals of the body that it expands.
	good := program.obligations.filter(it.function_name == 'app.good')
	assert good.len == 2
	assert good[0].description.contains('b.x > 0')
	assert good.all(it.dependencies.len == 0)
	assert program.obligations.filter(it.function_name == 'app.bad').all(it.dependencies.len == 0)
}

fn test_unsupported_loops_and_struct_operations() {
	for source in [
		"fn f() { for true { assert true, 'invariant'; break } }",
		"fn f() { for true { assert true, 'invariant'; continue } }",
		"fn f() { for false { assert 1, 'invariant' } }",
		"fn f() { for false { assert true, 'invariant'; x := 1 }; assert x == 1 }",
		'struct Box { x int = 1 + 2 }\nfn f() { assert Box{}.x == 0 }',
		'struct Box { x int }\nfn f() { mut b := Box{}; b.x = 2 }',
		'struct Box { x int }\nfn f(b Box) { assert b.y == 0 }',
		'struct Box { x int }\nstruct Other { x int }\nfn f(b Box) Other { return b }',
	] {
		_ := generate('unsupported.v', source, 64) or { continue }
		assert false, source
	}
}

fn test_induction_and_struct_contracts_with_solver() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		eprintln('Skipping invariant tests with ${kind}')
		return
	}
	config := SolverConfig{ kind: kind, executable: solver, timeout_ms: 5000 }
	for bits in [32, 64] {
		for source in [counter_source,
			'struct Pair { left int
				right int }
			fn (p Pair) flipped() Pair {
				return Pair{left:p.right, right:p.left}
			}
			fn (p Pair) choose(first bool) int {
				if first {return p.left}
				return p.flipped().left
			}
			fn check(p Pair) {
				assert p.flipped().choose(false) == p.left
				assert p.choose(true) == p.left
			}',
			'struct Box {
			mut:
				x int
				flag bool
			}
			fn test(flag bool) {
				mut b := make_box()
				saved := b
				if flag { b.x = 3 } else { b = Box{x:4} }
				assert !b.flag
				assert !flag || b.x == 3
				assert flag || b.x == 4
				assert saved.x == 2
			}
			fn make_box() Box
				ensures result.x == 2
				ensures !result.flag
			{ return Box{x:2} }'] {
			program := generate('valid.v', source, bits)!
			for obligation in program.obligations {
				assert check(obligation, config)!.status == .proved, obligation.description
			}
		}
		bad := {
			'loop invariant entry':        "fn f() { for false { assert false, 'invariant' } }"
			'loop invariant preservation': "fn f() { mut i := 0; for i < 2 { assert i == 0, 'invariant'; i += 1 } }"
			'assertion':                   "fn f() { mut i := 0; for i < 5 { assert i <= 5, 'invariant'; if i < 5 { i += 1 } }; assert i == 0 }"
			'precondition of':             'struct Box { x int }\nfn read(b Box) int requires b.x > 0 { return b.x }\nfn f() { b := Box{}; read(b) }'
			'postcondition of':            'struct Box { x int }\nfn (b Box) read() int { return b.x }\nfn check(b Box) int ensures result != b.x { return b.read() }'
		}
		for label, source in bad {
			program := generate('invalid.v', source, bits)!
			goals := program.obligations.filter(it.description.starts_with(label))
			assert goals.len == 1, label
			assert check(goals[0], config)!.status == .disproved, label
		}
	}
}

fn test_method_expansion_budget_and_partial_rollback() ! {
	program := generate_partial('budget.v', 'struct Box { x int }
		fn (b Box) get() int { return b.x }
		fn exact(b Box) { for _ in 0 .. 64 { assert b.get() == b.x } }
		fn over(b Box) { for _ in 0 .. 64 { assert b.get() == b.x }; assert b.get() == b.x }
		fn caller(b Box) { over(b) }', 64)!
	// The last call in `over` has an unknown result: no calls are left to expand.
	assert program.functions == 4, program.skipped.str()
	assert program.skipped.len == 0
	assert program.obligations.filter(it.function_name == 'exact').len == 64
	assert program.obligations.filter(it.function_name == 'over').len == 65
	assert program.obligations.last().inputs.any(it.name.starts_with('result of'))
}
