module verify

import os

fn test_selected_proof_checks_callees_and_rejects_missing_names() ! {
	sources := [SourceFile{
		file:        'focus.v'
		source:      'fn a(x int) int { return x }
fn b(x int) int { return a(x) }
fn other() { assert false }'
		module_name: 'main'
	}]
	program := generate_selected(sources, 64, only: 'b')!
	assert program.checked_names == ['a', 'b']
	assert program.selected_functions == 1
	assert program.skipped.len == 0
	generate_selected(sources, 64, only: 'missing') or {
		assert err.msg().contains('no selected function')
		return
	}
	assert false
}

fn test_strong_policies_fail_closed() ! {
	src := "@[never_panics]
fn unchecked() { external() }
fn external() { panic('oops') }
@[no_io]
fn output() { println('hello') }
@[total]
fn spin(n int) { for n > 0 { assert n >= 0, 'invariant' } }
fn safe() {}"
	program := generate_partial('policies.v', src, 64)!
	assert program.requires_coverage
	assert program.skipped.len == 3, program.skipped.str()
	assert program.skipped.any(it.function_name == 'unchecked' && it.reason.contains('must also guarantee'))
	assert program.skipped.any(it.function_name == 'spin' && it.reason.contains('measure'))
}

fn test_total_rejects_loops_without_an_exit_proof() ! {
	src := '@[total]
fn forever() { for {} }
@[total]
fn wait_for(flag bool) { for flag {} }
fn partial() { for {} }'
	program := generate_partial('forever.v', src, 64)!
	assert program.requires_coverage
	assert program.checked_names == ['partial'], program.str()
	assert program.skipped.len == 2
	assert program.skipped.all(it.reason.contains('termination proof')), program.skipped.str()
}

fn test_proof_attributes_and_loop_descent() ! {
	src := "@[never_panics]
fn broken(x int) { if x == 1 { panic('one') } }
@[never_panics]
fn safe(x int)
	requires x > 1
{
	if x == 1 { panic('one') }
}
@[total]
fn countdown(n int)
	requires n >= 0
{
	mut i := n
	for i > 0 {
		assert i >= 0, 'decreases'
		i--
	}
}
@[total]
fn stuck(n int)
	requires n >= 0
{
	mut i := n
	for i > 0 {
		assert i >= 0, 'decreases'
		i = n
	}
}
@[no_nan]
fn plus(x f64) f64 { return x + x }
@[no_nan]
fn identity(x f64) f64 { return x }"
	program := generate_partial('checks.v', src, 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.obligations.filter(it.description.contains('explicit panic')).len == 2
	assert program.obligations.filter(it.description.contains('loop decreases')).len == 2
	assert program.obligations.any(it.description.contains('not NaN'))
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	for goal in program.obligations {
		result := check(goal, SolverConfig{ executable: solver })!
		if goal.function_name in ['broken', 'plus', 'identity'] || (goal.function_name == 'stuck' && goal.description.contains('loop decreases')) {
			assert result.status == .disproved, goal.description
			assert result.counterexample.len > 0
		} else {
			assert result.status == .proved, result.detail
		}
	}
}

fn test_reference_proof_compares_all_returns() ! {
	sources := [SourceFile{
		file:        'comparison.v'
		module_name: 'main'
		source:      'fn spec_value(y u32) u32 { return y & 3 }
fn fast(x u32) u32 { return 3 & x }
fn broken(x u32) u32 { if x == 0 { return 1 } return x & 3 }'
	}]
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	for name in ['fast', 'broken'] {
		program := generate_selected(sources, 64, only: name, equivalent: 'spec_value')!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.any(it.description.contains('result equals'))
		mut fails := false
		for goal in program.obligations {
			result := check(goal, SolverConfig{ executable: solver })!
			if result.status == .disproved { fails = true }
			assert result.status != .unknown
		}
		assert fails == (name == 'broken')
	}
}

fn test_proof_block_local_bindings_and_open_holes() ! {
	src := "fn proof_steps(x int) {
 \$if v_proof ? {
 nonnegative := x >= 0
 assert nonnegative || x < 0
 assert x == x, 'hole: identity'
 }
 assert x > 0
}"
	program := generate_partial('steps.v', src, 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.obligations.len == 3
	assert program.obligations[1].open_hole, program.obligations.str()
	assert program.obligations[2].path_condition == 'true'
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	result := check(program.obligations[1], SolverConfig{ executable: solver })!
	assert result.status == .unknown
}

fn test_proof_ranges_check_arbitrary_indices() ! {
	program := generate_partial('forall.v', r'fn all_items(a []int) {
 $if v_proof ? {
 for i in 0 .. a.len {
 assert a[i] == a[i]
 assert i < 1000
 }
 }
}', 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.obligations.len == 4, program.obligations.str()
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	for i, goal in program.obligations {
		result := check(goal, SolverConfig{ executable: solver })!
		if i == 3 {
			assert result.status == .disproved
			assert result.counterexample.any(it.name == 'proof index i' && it.value.i64() >= 1000)
		} else {
			assert result.status == .proved, result.detail
		}
	}
}

fn test_agent_context_tracks_conjuncts_and_negated_guards() ! {
	src := 'fn guarded(x int)
	requires x >= 0
{
	if x == 1 { return }
	assert x > 0
}'
	program := generate_selected([SourceFile{ file: 'context.v', source: src, module_name: 'main' }],
		64,
		with_context: true
	)!
	assert program.skipped.len == 0, program.skipped.str()
	goal := program.obligations.last()
	assert goal.known.len == 2, goal.str()
	assert goal.known.any(it.contains('x >= 0')), goal.known.str()
	assert goal.known.any(it.contains('!(x == 1)')), goal.known.str()
}

fn test_total_lemmas_are_checked_dependencies() ! {
	src := r"@[total]
fn lemma(x int)
	requires x >= 0
	ensures x > -1
{}
fn caller(x int) {
	$if v_proof ? {
		lemma(x)
		assert x > -1
	}
	assert x >= 0
}"
	program := generate_selected([SourceFile{ file: 'lemmas.v', source: src, module_name: 'main' }],
		64,
		only: 'caller'
	)!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.checked_names == ['lemma', 'caller']
	goals := program.obligations.filter(it.function_name == 'caller')
	assert goals.len == 3, goals.str()
	assert goals[1].dependencies == ['lemma']
	assert goals.last().path_condition == 'true'
	rejected := generate_partial('bad.v', src.replace('@[total]', ''), 64)!
	assert rejected.skipped.any(it.function_name == 'caller' && it.reason.contains('total function'))
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	for i, goal in goals {
		result := check(goal, SolverConfig{ executable: solver })!
		assert result.status == (if i == 1 { Status.proved } else { Status.disproved }), result.detail
	}
}

fn test_bitwise_certificate_checks_all_rows_and_rejects_other_operators() ! {
	source := 'module main
fn fast(a u32, b u32) u32 { return (a ^ b) & 3 }
fn spec_mask(y u32, x u32) u32 { return ((y | x) & ~(y & x)) & 3 }'
	table := bitwise_certificate('mask.v', source, 'fast', 'spec_mask')!
	assert table.ends_with('u32 2\n0 0\n1 3\n2 3\n3 0\n'), table
	wide := source.replace('u32', 'u64').replace(' & 3', '')
	rows := bitwise_certificate('wide.v', wide, 'fast', 'spec_mask')!
	assert rows.contains('1 18446744073709551615\n')
	for wrong in [source.replace('a ^ b', 'a | b'), source.replace('a ^ b', 'a + b'),
		source.replace('a ^ b', 'a << b'), source.replace('a ^ b', 'a ^ a')] {
		bitwise_certificate('bad.v', wrong, 'fast', 'spec_mask') or { continue }
		assert false, wrong
	}
}
