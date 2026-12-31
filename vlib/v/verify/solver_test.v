module verify

import os
import rand
import time

fn test_solver_status_accepts_only_exact_successful_answers() ! {
	assert parse_solver_status(SolverOutput{ stdout: 'unsat\n' })! == .proved
	assert parse_solver_status(SolverOutput{ stdout: 'sat\r\n' })! == .disproved
	assert parse_solver_status(SolverOutput{ stdout: 'unknown\n' })! == .unknown
	for response in ['', 'unsat\nsat', 'unsat\n(error "bad query")', 'success\nunsat', 'unsupported',
		'UNSAT'] {
		parse_solver_status(SolverOutput{ stdout: response }) or { continue }
		assert false, 'accepted malformed solver output `${response}`'
	}
	parse_solver_status(SolverOutput{ stdout: 'unsat\n', exit_code: 1 }) or {
		assert err.msg().contains('exited with code 1')
		return
	}
	assert false, 'accepted a failed solver process as proof'
}

fn test_solver_stderr_cannot_be_hidden_by_unsat() {
	parse_solver_status(SolverOutput{ stdout: 'unsat\n', stderr: 'invalid input' }) or {
		assert err.msg().contains('invalid input')
		return
	}
	assert false, 'accepted solver diagnostic as proof'
}

fn test_solver_timeout_cannot_be_hidden_by_unsat() {
	parse_solver_status(SolverOutput{ stdout: 'unsat\n', timed_out: true }) or {
		assert err.msg().contains('timed out')
		return
	}
	assert false, 'accepted a timeout as proof'
}

fn test_counterexample_maps_symbols_to_names_and_signed_values() ! {
	inputs := [
		Input{ name: 'count', symbol: 'p0', type_name: 'int' },
		Input{ name: 'enabled', symbol: 'p1', type_name: 'bool' },
	]
	model := parse_counterexample(SolverOutput{
		stdout: 'sat\n((p0 #xffffffffffffffff)\n (p1 true))\n'
	}, inputs)!
	assert model == 'counterexample:\n  count = -1 (int)\n  enabled = true (bool)'
	minimum := parse_counterexample(SolverOutput{
		stdout: 'sat\n((p0 #x80000000) (p1 false))'
	}, inputs)!
	assert minimum.contains('count = -2147483648 (int)')
	assert minimum.contains('enabled = false (bool)')
	minimum64 := parse_counterexample(SolverOutput{
		stdout: 'sat\n((p0 (_ bv9223372036854775808 64)) (p1 true))'
	}, inputs)!
	assert minimum64.contains('count = -9223372036854775808 (int)')
}

fn test_counterexample_accepts_windows_line_endings() ! {
	inputs := [
		Input{ name: 'count', symbol: 'p0', type_name: 'u32' },
		Input{ name: 'enabled', symbol: 'p1', type_name: 'bool' },
	]
	model := parse_counterexample(SolverOutput{
		stdout: 'sat\r\n((p0 #x00000005)\r\n (p1 true))\r\n'
	}, inputs)!
	assert model == 'counterexample:\n  count = 5 (u32)\n  enabled = true (bool)'
	// A lone CR separates atoms like any other line break; it never joins them.
	lone := parse_counterexample(SolverOutput{
		stdout: 'sat\r((p0\r#x00000005)\r(p1\rtrue))\r'
	}, inputs)!
	assert lone == model
}

fn test_counterexample_preserves_unsigned_u32_values_from_both_solvers() ! {
	inputs := [Input{ name: 'count', symbol: 'p0', type_name: 'u32' }]
	for value in ['#xffffffff', '#b11111111111111111111111111111111', '(_ bv4294967295 32)'] {
		model := parse_counterexample(SolverOutput{
			stdout: 'sat\n((p0 ${value}))'
		}, inputs)!
		assert model == 'counterexample:\n  count = 4294967295 (u32)'
	}
	model := parse_counterexample(SolverOutput{ stdout: 'sat\n((p0 #x80000000))' }, inputs)!
	assert model.contains('count = 2147483648 (u32)')
}

fn test_counterexample_decodes_native_size_integer_types() ! {
	for bits in [32, 64] {
		value := if bits == 32 { '#xffffffff' } else { '#xffffffffffffffff' }
		model := parse_counterexample(SolverOutput{ stdout: 'sat\n((p0 ${value}) (p1 ${value}))' }, [
			Input{ name: 'signed', symbol: 'p0', type_name: 'isize' },
			Input{ name: 'unsigned', symbol: 'p1', type_name: 'usize' },
		])!
		assert model.contains('signed = -1 (isize)')
		expected := if bits == 32 { '4294967295' } else { '18446744073709551615' }
		assert model.contains('unsigned = ${expected} (usize)')
	}
}

fn test_counterexample_rejects_wrong_or_extra_values() {
	inputs := [Input{ name: 'x', symbol: 'p0', type_name: 'int' }]
	for response in ['sat\n((p1 #x00000000))', 'sat\n((p0 true))', 'sat\n((p0 #x00))',
		'sat\n((p0 #x00000000))\nunsat', 'sat\n((p0 #x00000000) (p1 false))',
		'sat\n((p0 (_ bv4294967296 32)))', 'unknown', 'sat\n((p0 #xzzzzzzzz))',
		'sat\r\n((p0 #x0000\r0000))\r\n'] {
		parse_counterexample(SolverOutput{ stdout: response }, inputs) or { continue }
		assert false, 'accepted malformed model `${response}`'
	}
}

fn test_solver_symbol_validation_prevents_smt_command_injection() {
	assert valid_solver_symbol('p0')
	assert valid_solver_symbol('input_value_2')
	for symbol in ['', '0p', 'x)', '(exit)', 'x y', '|x|', 'x\n(exit)'] {
		assert !valid_solver_symbol(symbol)
	}
}

fn test_solver_configuration_rejects_unbounded_timeouts() {
	for timeout in [0, -1, 3_600_001] {
		check(Obligation{}, SolverConfig{ timeout_ms: timeout }) or { continue }
		assert false, 'accepted invalid timeout ${timeout}'
	}
}

fn test_solver_configuration_rejects_unbounded_resource_limits() {
	for limit in [u64(0), u64(4294967296)] {
		check(Obligation{}, SolverConfig{ resource_limit: limit }) or { continue }
		assert false, 'accepted invalid resource limit ${limit}'
	}
}

fn test_solver_budgets_are_resource_based_and_the_watchdog_decides_first() {
	query := solver_query('(check-sat)', SolverConfig{ resource_limit: 123, timeout_ms: 456 })
	assert query.contains('(set-option :rlimit 123)')
	assert !query.contains(':timeout')
	assert solver_arguments('file ; literal.smt2', SolverConfig{}) == ['-smt2', 'file ; literal.smt2',
		'-T:15']
	cvc5 := SolverConfig{ kind: .cvc5, resource_limit: 123, timeout_ms: 456 }
	assert solver_arguments('file ; literal.smt2', cvc5) == ['--lang=smt2', '--rlimit-per=123',
		'--tlimit=11000', 'file ; literal.smt2']
	assert !solver_query('(check-sat)', cvc5).contains(':timeout')
}

// A killed verifier has no watchdog, so the solver has to stop by itself.
fn test_z3_stops_without_its_verifier() ! {
	solver := os.find_abs_path_of_executable('z3') or {
		eprintln('SKIP z3 time limit: install z3 on PATH')
		return
	}
	path := os.join_path(os.temp_dir(), 'v_verify_limit_${rand.uuid_v4()}.smt2')
	os.write_file(path, '(set-logic QF_BV)
(declare-fun a () (_ BitVec 128))
(declare-fun b () (_ BitVec 128))
(assert (= (bvmul a b) #x00000000f000000000000d43f0000001))
(assert (bvugt a #x00000000000000000000000000000001))
(assert (bvugt b #x00000000000000000000000000000001))
(assert (bvult a #x00000000000000010000000000000000))
(assert (bvult b #x00000000000000010000000000000000))
(check-sat)
')!
	defer {
		os.rm(path) or {}
	}
	arguments := solver_arguments(path, SolverConfig{ timeout_ms: 1 })
	limit := arguments.last()
	assert limit == '-T:11'
	// The same option with a shorter time, to keep the test quick.
	result := os.exec([solver, ...arguments[..arguments.len - 1], '-T:1'])
	assert result.output.trim_space() == 'timeout'
	// Even if it were read, such an answer is not a result.
	parse_solver_status(SolverOutput{ stdout: result.output }) or { return }
	assert false, 'accepted a timeout as an answer'
}

fn test_unknown_reason_parser_does_not_accept_proof_or_extra_commands() ! {
	assert parse_unknown_reason(SolverOutput{ stdout: 'unknown\n(:reason-unknown "max. resource limit exceeded")\n' })! == 'max. resource limit exceeded'
	assert parse_unknown_reason(SolverOutput{ stdout: 'unknown\r\n(:reason-unknown resourceout)\r\n' })! == 'resourceout'
	for output in ['unsat\n(:reason-unknown resourceout)', 'unknown',
		'unknown\n(:reason-unknown resourceout)\nunsat',
		'unknown\n(:reason-unknown "resourceout") (exit)', 'unknown\n(:reason-unknown "")'] {
		parse_unknown_reason(SolverOutput{ stdout: output }) or { continue }
		assert false, 'accepted malformed reason `${output}`'
	}
}

fn test_solver_configuration_rejects_missing_absolute_executable() {
	missing := os.abs_path(os.join_path(os.temp_dir(), 'v_verify_missing_${rand.uuid_v4()}'))
	assert_solver_path_rejected(missing)
}

fn assert_solver_path_rejected(path string) {
	check(Obligation{}, SolverConfig{ executable: path }) or {
		assert err.msg().contains('cannot find Z3 executable')
		assert err.msg().contains(path)
		return
	}
	assert false, 'accepted invalid executable path `${path}`'
}

fn test_solver_configuration_rejects_directory_and_nonexecutable_file() ! {
	directory := os.join_path(os.temp_dir(), 'v_verify_config_${rand.uuid_v4()}')
	os.mkdir(directory, mode: 0o700)!
	defer {
		os.rmdir_all(directory) or {}
	}
	assert_solver_path_rejected(directory)
	$if !windows {
		file := os.join_path(directory, 'solver')
		os.write_file(file, '#!/bin/sh\nprintf "unsat\\n"\n')!
		os.chmod(file, 0o600)!
		assert_solver_path_rejected(file)
	}
}

// The wrapper tests do not need Z3 and exercise the actual process boundary.
fn test_solver_process_uses_literal_paths_and_cleans_up_query_files() ! {
	$if windows {
		return
	} $else {
		directory := os.join_path(os.temp_dir(), 'v verify test ${rand.uuid_v4()}')
		os.mkdir(directory, mode: 0o700)!
		defer {
			os.rmdir_all(directory) or {}
		}
		executable := os.join_path(directory, 'solver ; literal')
		marker := os.join_path(directory, 'query-path')
		// The script's own location, passed literally by Process, identifies the marker.
		os.write_file(executable, r'#!/bin/sh
[ "$1" = "-smt2" ] || exit 9
[ "$3" = "-T:15" ] || exit 11
[ "$#" = 3 ] || exit 10
printf "%s" "$2" > "${0%/*}/query-path"
printf "unsat\n"
')!
		os.chmod(executable, 0o700)!
		result := check(Obligation{ smtlib: '(check-sat)' }, SolverConfig{
			executable: executable
		})!
		assert result.status == .proved
		query_path := os.read_file(marker)!
		assert !os.exists(query_path)
		assert !os.exists(os.dir(query_path))
	}
}

fn test_cvc5_process_gets_its_own_protocol_options_and_unsigned_model() ! {
	$if windows {
		return
	} $else {
		directory := os.join_path(os.temp_dir(), 'v verify cvc5 ${rand.uuid_v4()}')
		os.mkdir(directory, mode: 0o700)!
		defer {
			os.rmdir_all(directory) or {}
		}
		executable := os.join_path(directory, 'cvc5 ; literal')
		os.write_file(executable, r'#!/bin/sh
[ "$1" = "--lang=smt2" ] || exit 9
[ "$2" = "--rlimit-per=1000000" ] || exit 10
[ "$3" = "--tlimit=15000" ] || exit 13
[ "$#" = 4 ] || exit 11
model=
while IFS= read -r line; do
  case "$line" in
    *":timeout"*) exit 12 ;;
    *"(get-value"*) model=yes ;;
  esac
done < "$4"
printf "sat\n"
if [ "$model" = yes ]; then
  printf "((p0 #b11111111111111111111111111111111))\n"
fi
')!
		os.chmod(executable, 0o700)!
		result := check(Obligation{
			smtlib: '(set-logic QF_BV)\n(declare-fun p0 () (_ BitVec 32))\n(check-sat)'
			inputs: [Input{ name: 'count', symbol: 'p0', type_name: 'u32' }]
		}, SolverConfig{ kind: .cvc5, executable: executable })!
		assert result.status == .disproved
		assert result.detail.contains('count = 4294967295 (u32)'), result.detail
	}
}

fn test_real_cvc5_proves_and_decodes_bitvector_counterexamples() ! {
	solver_name := os.getenv_opt('CVC5_EXE') or { 'cvc5' }
	solver := os.find_abs_path_of_executable(solver_name) or {
		eprintln('SKIP cvc5 integration: set CVC5_EXE or install cvc5 on PATH')
		return
	}
	config := SolverConfig{ kind: .cvc5, executable: solver }
	proved := check(Obligation{
		smtlib: '(set-logic QF_BV)\n(declare-fun p0 () (_ BitVec 32))\n(assert (not (= p0 p0)))\n(check-sat)'
		inputs: [Input{ name: 'count', symbol: 'p0', type_name: 'u32' }]
	}, config)!
	assert proved.status == .proved, proved.detail
	disproved := check(Obligation{
		smtlib: '(set-logic QF_BV)\n(declare-fun p0 () (_ BitVec 32))\n(assert (= p0 #xffffffff))\n(check-sat)'
		inputs: [Input{ name: 'count', symbol: 'p0', type_name: 'u32' }]
	}, config)!
	assert disproved.status == .disproved
	assert disproved.detail.contains('count = 4294967295 (u32)'), disproved.detail
}

fn test_real_solvers_report_repeatable_resource_exhaustion_and_feasibility() ! {
	for kind in [SolverKind.z3, .cvc5] {
		config := integration_solver_config(kind) or { continue }
		limited := SolverConfig{ ...config, resource_limit: 1 }
		obligation := Obligation{
			smtlib: '(set-logic QF_BV)\n(declare-fun x () (_ BitVec 32))\n(assert (= (bvmul x x) #x00000003))\n(check-sat)'
		}
		for _ in 0 .. 2 {
			result := check(obligation, limited)!
			assert result.status == .unknown
			assert result.detail.contains('resource limit exhausted'), result.detail
			assert !result.cached
		}
		feasible := check(Obligation{
			kind:   .precondition_satisfiable
			smtlib: '(set-logic QF_BV)\n(assert true)\n(check-sat)'
		}, config)!
		assert feasible.status == .proved
		assert !feasible.cached
		infeasible := check(Obligation{
			kind:   .precondition_satisfiable
			smtlib: '(set-logic QF_BV)\n(assert false)\n(check-sat)'
		}, config)!
		assert infeasible.status == .disproved
		assert infeasible.detail.contains('unsatisfiable requires')
	}
}

fn integration_solver_config(kind SolverKind) ?SolverConfig {
	variable := if kind == .z3 { 'Z3_EXE' } else { 'CVC5_EXE' }
	name := os.getenv_opt(variable) or { kind.str() }
	executable := os.find_abs_path_of_executable(name) or {
		eprintln('SKIP ${kind} integration: set ${variable} or install ${kind}')
		return none
	}
	if !os.is_executable(executable) { return none }
	return SolverConfig{ kind: kind, executable: executable }
}

fn test_solver_process_enforces_wall_timeout() ! {
	$if windows {
		return
	} $else {
		directory := os.join_path(os.temp_dir(), 'v_verify_timeout_${rand.uuid_v4()}')
		os.mkdir(directory, mode: 0o700)!
		defer {
			os.rmdir_all(directory) or {}
		}
		executable := os.join_path(directory, 'solver')
		os.write_file(executable, '#!/bin/sh\nsleep 30\n')!
		os.chmod(executable, 0o700)!
		watch := time.new_stopwatch()
		result := check(Obligation{ smtlib: '(check-sat)' }, SolverConfig{
			executable: executable
			timeout_ms: 50
		})!
		assert result.status == .unknown
		assert result.detail.contains('timed out')
		assert watch.elapsed().milliseconds() < 5000
	}
}

fn test_solver_process_rejects_excessive_output_without_blocking() ! {
	$if windows {
		return
	} $else {
		directory := os.join_path(os.temp_dir(), 'v_verify_output_${rand.uuid_v4()}')
		os.mkdir(directory, mode: 0o700)!
		defer {
			os.rmdir_all(directory) or {}
		}
		executable := os.join_path(directory, 'solver')
		os.write_file(executable, '#!/bin/sh\ndd if=/dev/zero bs=4096 count=300 2>/dev/null\n')!
		os.chmod(executable, 0o700)!
		check(Obligation{ smtlib: '(check-sat)' }, SolverConfig{
			executable: executable
			timeout_ms: 5000
		}) or {
			assert err.msg().contains('output exceeded')
			return
		}
		assert false, 'unbounded solver output did not fail'
	}
}
