module verify

import os
import rand

fn cache_test_directory() !string {
	directory := os.join_path(os.temp_dir(), 'v_verify_cache_test_${rand.uuid_v4()}')
	os.mkdir(directory, mode: 0o700)!
	return directory
}

fn test_proof_cache_keys_include_exact_query_identity_and_configuration() {
	config := SolverConfig{}
	key := proof_cache_key('(check-sat)\n', 'solver build one', config)
	assert key != proof_cache_key('(check-sat)', 'solver build one', config)
	assert key != proof_cache_key('(check-sat)\n', 'solver build two', config)
	assert key != proof_cache_key('(check-sat)\n', 'solver build one', SolverConfig{ kind: .cvc5 })
	assert key != proof_cache_key('(check-sat)\n', 'solver build one', SolverConfig{ resource_limit: 7 })
	assert key != proof_cache_key('(check-sat)\n', 'solver build one', SolverConfig{ timeout_ms: 7 })
	assert hash_cache_parts(['ab', 'c']) != hash_cache_parts(['a', 'bc'])
}

fn test_proof_cache_rejects_corrupt_truncated_and_foreign_records() ! {
	directory := cache_test_directory()!
	defer { os.rmdir_all(directory) or {} }
	cache := ProofCache{ directory: directory, key: proof_cache_key('query', 'identity', SolverConfig{}) }
	assert !cache.contains_proof()
	for record in ['', 'unsat', 'unsat\n', '${proof_cache_schema}\n${cache.key}\nsat\n',
		'${proof_cache_schema}\nwrong-key\nunsat\n', cache.record() + 'garbage', cache.record()[..10],
		cache.record().replace('unsat', 'UNSAT')] {
		os.write_file(cache.path(), record)!
		assert !cache.contains_proof(), record
	}
	os.write_file(cache.path(), cache.record())!
	assert cache.contains_proof()
	$if !windows {
		os.chmod(cache.path(), 0o666)!
		assert !cache.contains_proof()
		os.chmod(cache.path(), 0o600)!
		os.rm(cache.path())!
		other := os.join_path(directory, 'other')
		os.write_file(other, cache.record())!
		os.symlink(other, cache.path())!
		assert !cache.contains_proof()
	}
}

fn test_proof_cache_stores_the_exact_record_bytes_on_every_platform() ! {
	// store_proof only stats the solver, so any regular file stands in for it.
	directory := cache_test_directory()!
	defer { os.rmdir_all(directory) or {} }
	executable := os.join_path(directory, 'solver')
	os.write_file(executable, 'stand-in solver')!
	cache := ProofCache{
		directory: directory
		key:       proof_cache_key('query', 'identity', SolverConfig{})
		snapshot:  os.stat(executable)!
		context:   solver_cache_context()
	}
	cache.store_proof(executable)!
	// Text-mode writes on Windows would turn each record newline into CRLF.
	assert os.read_bytes(cache.path())! == cache.record().bytes()
	assert cache.contains_proof()
}

fn test_proof_cache_replaces_an_invalid_regular_record() ! {
	directory := cache_test_directory()!
	defer { os.rmdir_all(directory) or {} }
	executable := os.join_path(directory, 'solver')
	os.write_file(executable, 'stand-in solver')!
	cache := ProofCache{
		directory: directory
		key:       proof_cache_key('query', 'identity', SolverConfig{})
		snapshot:  os.stat(executable)!
		context:   solver_cache_context()
	}
	// Older Windows builds wrote the record in text mode, with CRLF line endings.
	for stale in [cache.record().replace('\n', '\r\n'), cache.record()[..10]] {
		os.write_file(cache.path(), stale)!
		assert !cache.contains_proof()
		// One writer: on Windows a replace fails while another handle reads the file,
		// and a later store of the same proof tries again.
		cache.store_proof(executable)!
		assert cache.contains_proof()
		assert os.read_bytes(cache.path())! == cache.record().bytes()
		assert os.ls(directory)!.len == 2
	}
}

fn test_proof_cache_leaves_a_valid_record_in_place() ! {
	directory := cache_test_directory()!
	defer { os.rmdir_all(directory) or {} }
	executable := os.join_path(directory, 'solver')
	os.write_file(executable, 'stand-in solver')!
	cache := ProofCache{
		directory: directory
		key:       proof_cache_key('query', 'identity', SolverConfig{})
		snapshot:  os.stat(executable)!
		context:   solver_cache_context()
	}
	cache.store_proof(executable)!
	// A replaced record would carry the time of the second store, not this one.
	os.utime(cache.path(), 1_000_000_000, 1_000_000_000)!
	cache.store_proof(executable)!
	assert os.file_last_mod_unix(cache.path()) == 1_000_000_000
	assert os.ls(directory)!.len == 2
}

fn test_proof_cache_rejects_a_hard_linked_record() ! {
	directory := cache_test_directory()!
	defer { os.rmdir_all(directory) or {} }
	cache := ProofCache{ directory: directory, key: proof_cache_key('query', 'identity', SolverConfig{}) }
	os.write_file(cache.path(), cache.record())!
	assert cache.contains_proof()
	// A second name lets another path change the record behind the cache.
	os.link(cache.path(), os.join_path(directory, 'second name'))!
	assert !cache.contains_proof()
}

fn test_proof_cache_rejects_a_record_owned_by_another_account() ! {
	$if windows {
		return
	}
	// Only root can give a file to another account; CI containers often run as root.
	if os.geteuid() != 0 {
		eprintln('skipped: needs root to create a file owned by another account')
		return
	}
	directory := cache_test_directory()!
	defer { os.rmdir_all(directory) or {} }
	cache := ProofCache{ directory: directory, key: proof_cache_key('query', 'identity', SolverConfig{}) }
	os.write_file(cache.path(), cache.record())!
	os.chmod(cache.path(), 0o600)!
	assert cache.contains_proof()
	os.chown(cache.path(), 65534, 65534)!
	assert !cache.contains_proof()
}

fn test_proof_cache_refuses_to_store_under_a_changed_solver_context() ! {
	directory := cache_test_directory()!
	defer { os.rmdir_all(directory) or {} }
	executable := os.join_path(directory, 'solver')
	os.write_file(executable, 'stand-in solver')!
	cache := ProofCache{
		directory: directory
		key:       proof_cache_key('query', 'identity', SolverConfig{})
		snapshot:  os.stat(executable)!
		context:   solver_cache_context() + ' changed'
	}
	cache.store_proof(executable) or {
		assert err.msg().contains('solver identity changed')
		assert !os.exists(cache.path())
		return
	}
	assert false, 'store_proof accepted a changed solver context'
}

fn test_proof_cache_leaves_a_directory_at_the_record_path() ! {
	directory := cache_test_directory()!
	defer { os.rmdir_all(directory) or {} }
	executable := os.join_path(directory, 'solver')
	os.write_file(executable, 'stand-in solver')!
	cache := ProofCache{
		directory: directory
		key:       proof_cache_key('query', 'identity', SolverConfig{})
		snapshot:  os.stat(executable)!
		context:   solver_cache_context()
	}
	os.mkdir(cache.path())!
	cache.store_proof(executable)!
	assert os.is_dir(cache.path())
	// `os.rename` moves a file into a directory that holds the target name.
	assert os.ls(cache.path())!.len == 0
	assert !cache.contains_proof()
	assert os.ls(directory)!.len == 2
}

fn cache_test_solver(directory string) !string {
	executable := os.join_path(directory, 'solver ; literal')
	os.write_file(executable, r'#!/bin/sh
case "$1" in
  -version|--version) printf "version\n" >> "${0%/*}/versions"; printf "cache test solver version 1\n"; exit 0 ;;
esac
printf "run\n" >> "${0%/*}/calls"
answer=unsat
if [ -f "${0%/*}/answer" ]; then read -r answer < "${0%/*}/answer"; fi
if [ "$answer" = error ]; then printf "unsat\n(error broken)\n"; exit 1; fi
printf "%s\n" "$answer"
query=$2
[ "$1" = "--lang=smt2" ] && query=$3
if [ "$answer" = unknown ]; then
  while IFS= read -r line; do
    case "$line" in *"get-info :reason-unknown"*) printf "(:reason-unknown resourceout)\n" ;; esac
  done < "$query"
fi
')!
	os.chmod(executable, 0o700)!
	return executable
}

fn cache_solver_calls(directory string) int {
	return (os.read_file(os.join_path(directory, 'calls')) or { '' }).split_into_lines().len
}

fn test_proof_cache_reuses_only_exact_unsat_queries_and_invalidates_changed_solver() ! {
	$if windows {
		return
	}
	directory := cache_test_directory()!
	defer { os.rmdir_all(directory) or {} }
	executable := cache_test_solver(directory)!
	config := SolverConfig{ executable: executable, cache_dir: os.join_path(directory, 'cache') }
	obligation := Obligation{ smtlib: '(set-logic QF_BV)\n(assert false)\n(check-sat)' }
	first := check(obligation, config)!
	assert first.status == .proved && !first.cached
	assert cache_solver_calls(directory) == 1
	second := check(obligation, config)!
	assert second.status == .proved && second.cached
	assert cache_solver_calls(directory) == 1
	// Same path and reported version, changed executable bytes: never reuse the old answer.
	os.write_file(executable, os.read_file(executable)! + '\n# changed executable build\n')!
	os.chmod(executable, 0o700)!
	assert !check(obligation, config)!.cached
	assert cache_solver_calls(directory) == 2
	assert !check(Obligation{ ...obligation, smtlib: obligation.smtlib + '\n' }, config)!.cached
	assert cache_solver_calls(directory) == 3
	assert !check(obligation, SolverConfig{ ...config, resource_limit: 123 })!.cached
	assert cache_solver_calls(directory) == 4
}

fn test_proof_cache_never_records_sat_unknown_errors_or_feasibility_goals() ! {
	$if windows {
		return
	}
	directory := cache_test_directory()!
	defer { os.rmdir_all(directory) or {} }
	executable := cache_test_solver(directory)!
	cache_directory := os.join_path(directory, 'cache')
	config := SolverConfig{ executable: executable, cache_dir: cache_directory }
	obligation := Obligation{ smtlib: '(check-sat)' }
	for answer in ['sat', 'unknown', 'error'] {
		os.write_file(os.join_path(directory, 'answer'), answer)!
		for _ in 0 .. 2 {
			result := check(obligation, config) or {
				assert answer == 'error'
				continue
			}
			assert answer != 'error'
			assert result.status == if answer == 'sat' { Status.disproved } else { Status.unknown }
			assert !result.cached
		}
		assert os.ls(cache_directory)!.len == 0
	}
	os.write_file(os.join_path(directory, 'answer'), 'sat')!
	for _ in 0 .. 2 {
		result := check(Obligation{ ...obligation, kind: .precondition_satisfiable }, config)!
		assert result.status == .proved && !result.cached
	}
	assert os.ls(cache_directory)!.len == 0
}

fn test_solver_session_reuses_identity_and_refreshes_changed_installation() ! {
	$if windows {
		return
	}
	directory := cache_test_directory()!
	defer { os.rmdir_all(directory) or {} }
	executable := cache_test_solver(directory)!
	config := SolverConfig{ executable: executable, cache_dir: os.join_path(directory, 'cache') }
	mut solver := new_solver(config)!
	obligation := Obligation{ smtlib: '(set-logic QF_BV)\n(assert false)\n(check-sat)' }
	assert !solver.check(obligation)!.cached
	assert solver.check(obligation)!.cached
	assert os.read_file(os.join_path(directory, 'versions'))!.split_into_lines().len == 1
	os.write_file(executable, os.read_file(executable)! + '\n# changed solver installation\n')!
	os.chmod(executable, 0o700)!
	assert !solver.check(obligation)!.cached
	assert os.read_file(os.join_path(directory, 'versions'))!.split_into_lines().len == 2
	assert solver.check(obligation)!.cached
	mut fresh := new_solver(config)!
	assert fresh.check(obligation)!.cached
	assert os.read_file(os.join_path(directory, 'versions'))!.split_into_lines().len == 3
	assert cache_solver_calls(directory) == 2
}

fn test_proof_cache_publishes_complete_records_and_ignores_abandoned_temporaries() ! {
	$if windows {
		return
	}
	directory := cache_test_directory()!
	defer { os.rmdir_all(directory) or {} }
	executable := cache_test_solver(directory)!
	config := SolverConfig{ executable: executable, cache_dir: os.join_path(directory, 'cache') }
	cache := prepare_proof_cache(executable, '(check-sat)', config)!
	abandoned := os.join_path(cache.directory, '${cache.key}.abandoned.tmp')
	os.write_file(abandoned, cache.record())!
	assert !cache.contains_proof()
	mut threads := []thread bool{}
	for _ in 0 .. 4 { threads << spawn cache_test_store(cache, executable) }
	results := threads.wait()
	assert results.all(it)
	assert cache.contains_proof()
	assert os.read_file(cache.path())! == cache.record()
	assert os.ls(cache.directory)!.len == 2
}

fn cache_test_store(cache ProofCache, executable string) bool {
	cache.store_proof(executable) or { return cache.contains_proof() }
	return cache.contains_proof()
}

fn test_proof_cache_record_is_written_byte_exact() ! {
	directory := cache_test_directory()!
	defer { os.rmdir_all(directory) or {} }
	path := os.join_path(directory, 'record.proof')
	record := '${proof_cache_schema}\nkey\nunsat\n'
	write_proof_record(path, record)!
	// On Windows a text-mode write would store CRLF and be three bytes longer.
	assert os.file_size(path) == record.len
	assert os.read_file(path)! == record
	// Exclusive creation: a second write never truncates the published record.
	write_proof_record(path, 'other') or {}
	assert os.read_file(path)! == record
}

fn test_proof_cache_rejects_shared_writable_and_symlink_directories() ! {
	$if windows {
		return
	}
	directory := cache_test_directory()!
	defer { os.rmdir_all(directory) or {} }
	executable := cache_test_solver(directory)!
	shared := os.join_path(directory, 'shared')
	os.mkdir(shared)!
	os.chmod(shared, 0o777)!
	prepare_proof_cache(executable, '(check-sat)', SolverConfig{ cache_dir: shared }) or {
		assert err.msg().contains('not writable by other users')
		link := os.join_path(directory, 'link')
		os.symlink(shared, link)!
		prepare_proof_cache(executable, '(check-sat)', SolverConfig{ cache_dir: link }) or {
			assert err.msg().contains('symbolic link')
			return
		}
		assert false, 'accepted a symlink as the proof cache directory'
		return
	}
	assert false, 'accepted a shared writable proof cache directory'
}

fn test_real_solvers_reuse_only_proofs_from_the_exact_query() ! {
	directory := cache_test_directory()!
	defer { os.rmdir_all(directory) or {} }
	for kind in [SolverKind.z3, .cvc5] {
		base := cache_integration_solver_config(kind) or { continue }
		config := SolverConfig{ ...base, cache_dir: os.join_path(directory, kind.str()) }
		mut solver := new_solver(config)!
		proof := Obligation{
			smtlib: '(set-logic QF_BV)\n(declare-fun x () (_ BitVec 32))\n(assert (not (= (bvxor x x) #x00000000)))\n(check-sat)'
		}
		first := solver.check(proof)!
		assert first.status == .proved && !first.cached
		second := solver.check(proof)!
		assert second.status == .proved && second.cached
		for _ in 0 .. 2 {
			counterexample := solver.check(Obligation{
				smtlib: '(set-logic QF_BV)\n(declare-fun x () (_ BitVec 32))\n(assert (= x #xffffffff))\n(check-sat)'
			})!
			assert counterexample.status == .disproved && !counterexample.cached
		}
		assert os.ls(config.cache_dir)!.len == 1
	}
}

fn cache_integration_solver_config(kind SolverKind) ?SolverConfig {
	variable := if kind == .z3 { 'Z3_EXE' } else { 'CVC5_EXE' }
	name := os.getenv_opt(variable) or { kind.str() }
	executable := os.find_abs_path_of_executable(name) or {
		eprintln('SKIP ${kind} cache integration: set ${variable} or install ${kind}')
		return none
	}
	if !os.is_executable(executable) { return none }
	return SolverConfig{ kind: kind, executable: executable }
}
