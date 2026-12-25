module verify

import os

fn batch_config() ?SolverConfig {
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

fn goal(name string, line int, holds bool, dependencies []string) &Obligation {
	return &Obligation{
		kind:          .proof
		function_name: name
		file:          'batch.v'
		line:          line
		column:        1
		description:   'goal ${line}'
		smtlib:        '(set-logic QF_BV)\n(assert ${!holds})\n(check-sat)\n'
		dependencies:  dependencies
	}
}

struct Seen {
mut:
	lines []string
}

fn results(goals []&Obligation, config SolverConfig, jobs int) ![]string {
	mut seen := &Seen{}
	check_all(goals, config, jobs, fn [mut seen] (result CheckResult) {
		seen.lines << '${result.obligation.line} ${result.status} ${result.detail.all_before(':')}'
	})!
	return seen.lines
}

fn test_results_keep_their_order_for_any_number_of_jobs() ! {
	config := batch_config() or { return }
	mut goals := []&Obligation{}
	for line in 1 .. 90 { goals << goal('f${line % 7}', line, line % 5 != 0, []) }
	expected := results(goals, config, 1)!
	assert expected.len == goals.len
	for index, line in expected {
		assert line.starts_with('${index + 1} ')
		assert line.contains('proved') && line.contains('disproved') == ((index + 1) % 5 == 0)
	}
	assert results(goals, config, 8)! == expected
	assert results([], config, 8)! == []
}

fn test_dependencies_block_goals_that_use_unproved_contracts() ! {
	config := batch_config() or { return }
	goals := [
		goal('good', 1, true, []),
		goal('bad', 2, true, []),
		goal('bad', 3, false, []),
		goal('user', 4, true, ['good']),
		goal('user', 5, true, ['good', 'bad']),
		goal('outer', 6, true, ['user']),
		// The function that it depends on comes later.
		goal('early', 7, true, ['late']),
		goal('late', 8, true, []),
		goal('other', 9, true, ['unknown name']),
	]
	for jobs in [1, 6] {
		seen := results(goals, config, jobs)!
		assert seen.map(it.all_before_last(' ').split(' ')[1]) == ['proved', 'proved', 'disproved',
			'proved', 'unknown', 'unknown', 'unknown', 'proved', 'proved'], seen.str()
		assert seen[4].contains('depends on unproved contracts in `bad`')
		assert !seen[4].contains('`good`')
		assert seen[5].contains('`user`')
		assert seen[6].contains('`late`')
	}
}

fn test_an_infeasible_precondition_blocks_the_body() ! {
	config := batch_config() or { return }
	infeasible := &Obligation{
		...goal('f', 1, true, [])
		kind: .precondition_satisfiable
	}
	for jobs in [1, 4] {
		seen := results([infeasible, goal('f', 2, true, []), goal('g', 3, true, [])], config,
			jobs)!
		assert seen[0].starts_with('1 disproved')
		assert seen[1] == '2 unknown precondition satisfiability was not established; body proof is blocked'
		assert seen[2].starts_with('3 proved')
	}
}

fn test_the_first_solver_error_ends_the_run() ! {
	config := batch_config() or { return }
	broken := &Obligation{
		...goal('f', 2, true, [])
		smtlib: '(assert (not_a_function 1))\n(check-sat)\n'
	}
	for jobs in [1, 4] {
		mut seen := &Seen{}
		check_all([goal('f', 1, true, []), broken, goal('f', 3, true, [])], config, jobs, fn [mut seen] (result CheckResult) {
			seen.lines << result.obligation.line.str()
		}) or {
			assert err.msg().starts_with('batch.v:2:1: goal 2: '), err.msg()
			assert seen.lines == ['1']
			continue
		}
		assert false, 'expected a solver error'
	}
}

fn test_jobs_share_a_new_proof_cache() ! {
	base := batch_config() or { return }
	directory := os.join_path(os.vtmp_dir(), 'v_verify_batch_cache_${os.getpid()}')
	defer { os.rmdir_all(directory) or {} }
	config := SolverConfig{
		...base
		cache_dir: directory
	}
	// Equal queries reach the cache at the same time.
	mut goals := []&Obligation{}
	for line in 1 .. 60 { goals << goal('f', line, line % 9 != 0, []) }
	statuses := results(goals, base, 1)!.map(it.split(' ')[1])
	assert results(goals, config, 8)!.map(it.split(' ')[1]) == statuses
	again := results(goals, config, 8)!
	assert again.map(it.split(' ')[1]) == statuses
	for index, line in again {
		assert line.contains('reused') == ((index + 1) % 9 != 0), line
	}
}
