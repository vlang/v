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

fn test_counterexample_rejects_wrong_or_extra_values() {
	inputs := [Input{ name: 'x', symbol: 'p0', type_name: 'int' }]
	for response in ['sat\n((p1 #x00000000))', 'sat\n((p0 true))', 'sat\n((p0 #x00))',
		'sat\n((p0 #x00000000))\nunsat', 'sat\n((p0 #x00000000) (p1 false))',
		'sat\n((p0 (_ bv4294967296 32)))', 'unknown', 'sat\n((p0 #xzzzzzzzz))'] {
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
[ "$#" = 2 ] || exit 10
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
[ "$2" = "--tlimit-per=5000" ] || exit 10
[ "$#" = 3 ] || exit 11
model=
while IFS= read -r line; do
  case "$line" in
    *":timeout"*) exit 12 ;;
    *"(get-value"*) model=yes ;;
  esac
done < "$3"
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
