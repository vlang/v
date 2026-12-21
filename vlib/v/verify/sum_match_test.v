module verify

import os

// Matches over sum type values, `none` comparisons of option calls and
// `unsafe { p }` of unmodeled locals.

fn sum_match_config() ?SolverConfig {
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

fn sum_match_statuses(program Program, name string, config SolverConfig) ![]Status {
	mut result := []Status{}
	for goal in program.obligations.filter(it.function_name == name
		&& it.description.starts_with('assertion')) {
		result << check(goal, config)!.status
	}
	return result
}

const sum_match_source = 'struct Null {}
struct Pt {
	x int
}
type Val = Null | Pt | int | string
fn find(x int) ?int {
	if x > 0 {
		return x
	}
	return none
}
fn size(v Val) int {
	return match v {
		Null { 0 }
		Pt { v.x }
		int { v }
		string { v.len }
	}
}
fn narrow(v Val, k int) {
	match v {
		int {
			assert v == v
		}
		string {
			assert v.len >= 0
		}
		else {
			assert k == k
		}
	}
}
fn present(x int) bool {
	k := x
	r := find(x) != none
	assert k == x
	return r
}
fn wrong_arm(v Val) {
	match v {
		int {
			assert v > 0
		}
		else {}
	}
}
fn pick(v Val) int {
	n := match v {
		int { 1 }
		else { 2 }
	}
	assert n == 1
	return n
}
'

fn test_sum_type_matches_bind_the_variant() ! {
	config := sum_match_config() or { return }
	program := generate_partial('sum.v', sum_match_source, 64)!
	for name in ['size', 'narrow', 'present', 'wrong_arm', 'pick'] {
		assert program.skipped.all(it.function_name != name), program.skipped.str()
	}
	for name in ['narrow', 'present'] {
		statuses := sum_match_statuses(program, name, config)!
		assert statuses.len > 0 && statuses.all(it == .proved), name
	}
	// The variant has any value of its type, and any arm can run.
	for name in ['wrong_arm', 'pick'] {
		for status in sum_match_statuses(program, name, config)! {
			assert status != .proved, name
		}
	}
}
