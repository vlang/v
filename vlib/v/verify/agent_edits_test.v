module verify

import os

fn agent_input(code string) SourceFile {
	return SourceFile{ file: 'agent.v', source: code, module_name: 'main' }
}

fn test_candidate_edits_preserve_the_original_expression() ! {
	source := agent_input("@[total]
fn f(x int) {
	\$if v_proof ? { assert x == x, 'hole: identity' }
	mut i := 0
	for i < x { i++ }
}")
	program := generate_selected([source], 64, with_context: true)!
	edits := program.obligations.filter(it.edit.kind != '').map(it.edit)
	assert edits.len == 2, program.obligations.filter(it.candidate != '').str()
	text := apply_edits(source, edits)!
	assert text.contains('assert x == x }') && text.contains("assert i <= x, 'invariant'"), text
	if _ := apply_edits(source, [edits[0], edits[0]]) {
		assert false
	}
	if _ := apply_edits(agent_input('other'), edits) {
		assert false
	}
}

fn test_loop_repairs_follow_the_counter_without_changing_proofs() ! {
	source := agent_input('fn up(n int) requires n >= 0 {
	mut i := 0
	for i < n { i++ }
	assert i == n
	i = 0
	assert i == n
}
fn down(n int) requires n >= 0 {
	mut i := n
	for i > 0 { i-- }
	assert 0 == i
}
fn larger_step(n int) {
	mut i := 0
	for i < n { i += 2 }
	assert i == n
}')
	for bits in [32, 64] {
		plain := generate_selected([source], bits)!
		context := generate_selected([source], bits, with_context: true)!
		assert context.skipped.len == 0, context.skipped.str()
		assert context.obligations.map(it.query()) == plain.obligations.map(it.query())
		assert plain.obligations.all(it.edit.kind == '')
		checks := context.obligations.filter(it.description.starts_with('assertion:'))
		assert checks.map(it.candidate) == ["assert i <= n, 'invariant'", '',
			"assert i >= 0, 'decreases'", '']
		for i, kind in ['loop', '', 'loop', ''] {
			assert checks[i].edit.kind == kind
		}
	}
}

fn test_inferred_contracts_generate_safety_and_return_goals() ! {
	for body in ['return x + 1', 'return 10 / x', 'assert x > 0; return x', 'return x / x',
		'return x + x', 'return x - 1'] {
		input := agent_input('fn f(x int) int { ${body} }')
		program := generate_selected([input], 64, only: 'f', infer_contracts: true)!
		code := apply_edits(input, program.contracts)!
		assert code.contains('requires ') && code.contains('ensures result =='), code
		rechecked := generate_selected([agent_input(code)], 64)!
		assert rechecked.skipped.len == 0, code + rechecked.skipped.str()
		assert rechecked.obligations.any(it.kind == .precondition_satisfiable)
		solver := os.find_abs_path_of_executable('z3') or { continue }
		for obligation in rechecked.obligations {
			result := check(obligation, SolverConfig{ executable: solver })!
			assert result.status == .proved, code + result.str()
		}
	}
}

fn test_version_comparison_branches_types_and_coverage() ! {
	before := agent_input('fn pick(a int, b int) int { if a > b { return a }; return b }')
	for code in ['fn pick(x int, y int) int { if x < y { return y }; return x }',
		'fn pick(x int, y int) int { if x < y { return x }; return y }'] {
		program := generate_selected([agent_input(code)], 64, only: 'pick', against: [before])!
		assert program.skipped.len == 0
		goal := program.obligations.last()
		assert goal.description.contains('same return value')
		solver := os.find_abs_path_of_executable('z3') or { continue }
		answer := check(goal, SolverConfig{ executable: solver })!
		if code.ends_with('return x }') {
			assert answer.status == .proved, answer.str()
		} else {
			assert answer.status == .disproved && answer.counterexample.len == 2, answer.str()
		}
	}
	for code in ['fn pick(x int) int { return x }',
		'fn pick(x int, y int) int requires x > y { return x }', 'fn pick(x int, y int) int { for {} }'] {
		if _ := generate_selected([agent_input(code)], 64, only: 'pick', against: [before]) {
			assert false, code
		}
	}
}

fn test_contract_preservation_quantifies_over_results_independent_of_body() ! {
	old := agent_input('fn pick(x int) int requires x >= 0 ensures result == x { return x }')
	if _ := generate_selected([old], 64, only: 'pick', preserve_contracts: true) {
		assert false
	}
	for idx, code in [
		'fn pick(y int) int ensures result == y { return y }',
		'fn pick(y int) int requires y > 0 ensures result == y { return y }',
		'fn pick(y int) int requires y >= 0 ensures result >= 0 { return y }',
		'fn pick(y int) int { return y }',
	] {
		program := generate_selected([agent_input(code)], 64,
			only:               'pick'
			against:            [old]
			preserve_contracts: true
		)!
		assert program.obligations.len >= 3
		solver := os.find_abs_path_of_executable('z3') or { continue }
		for goal in program.obligations {
			answer := check(goal, SolverConfig{ executable: solver })!
			fails := (idx == 1 && goal.description.starts_with('accepts all'))
				|| (idx >= 2 && goal.description.starts_with('preserves postconditions'))
			if fails {
				assert answer.status == .disproved, answer.str()
			} else {
				assert answer.status == .proved, answer.str()
			}
		}
	}
}

fn test_sequence_version_comparison_shares_contents_and_length() ! {
	for typ in ['[]u8', 'string'] {
		old := agent_input('fn first(a ${typ}) u8 { if a.len == 0 { return 0 }; return a[0] }')
		for idx, fallback in ['0', '1'] {
			current := agent_input('fn first(b ${typ}) u8 { if b.len > 0 { return b[0] }; return ${fallback} }')
			program := generate_selected([current], 64, only: 'first', against: [old])!
			solver := os.find_abs_path_of_executable('z3') or { continue }
			for goal in program.obligations {
				answer := check(goal, SolverConfig{ executable: solver })!
				if idx == 1 && goal.description.contains('same return value') {
					assert answer.status == .disproved, answer.str()
				} else {
					assert answer.status == .proved, answer.str()
				}
			}
		}
	}
}
