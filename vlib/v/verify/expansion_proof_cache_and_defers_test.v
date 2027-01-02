module verify

import os
import rand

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

fn test_empty_loops_check_the_fallible_condition() ! {
	source := "fn read(n int) !bool {
		if n < 0 { return error('negative') }
		return n > 0
	}
	fn unchecked(a []int) ! {
		for read(a[0])! {}
	}
	fn propagate(n int) ! {
		for read(n)! {}
		assert n == 0
		assert n > 0
	}
	struct Reader { mut: left int }
	fn (mut r Reader) next() !bool {
		if r.left < 0 { return error('negative') }
		if r.left == 0 { return false }
		r.left--
		return true
	}
	fn drain(mut r Reader) ! {
		r.left = 3
		for r.next()! {}
		assert r.left == 3
	}
	fn poll(n int) ?bool {
		if n < 0 { return none }
		return n > 0
	}
	fn wait_for_zero(n int) ? {
		for poll(n)? {}
		assert n == 0
		assert n > 0
	}"
	for bits in [32, 64] {
		program := generate_partial('empty.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.description.starts_with('assertion')).len == 5
		assert program.obligations.any(it.function_name == 'unchecked'
			&& it.description.starts_with('element index is in bounds'))
		expect_results(program, ['unchecked: element index is in bounds', 'assert r.left == 3',
			'assert n > 0'])!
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
fn range_with_break() {
	mut visited := 0
	for i in 0 .. 3 {
		if i == 1 { break }
		visited++
	}
	assert visited == 1
}
fn long(a u32) u32 {
	mut q := a
	mut n := u32(0)
	for q != 0 {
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
		assert program.functions == 5
		assert program.obligations.any(it.description.starts_with('loop exits within 8 iterations'))
		expect_results(program, ['long: loop exits within', 'down: subtraction does not overflow'])!
	}
	// Jumps to a label leave or continue the labelled loop.
	labelled := generate_partial('labels.v', 'fn leave() int {
	mut n := 0
	outer: for i in 0 .. 3 {
		for j in 0 .. 3 {
			if j == 1 {
				break outer
			}
			n += 1
		}
		n += 100
	}
	assert n == 1
	assert n == 101
	return n
}
fn next() int {
	mut n := 0
	outer: for i in 0 .. 3 {
		for j in 0 .. 3 {
			if j == 1 {
				continue outer
			}
			n += 1
		}
		n += 100
	}
	assert n == 3
	assert n == 303
	return n
}
', 64)!
	assert labelled.functions == 2, labelled.skipped.str()
	expect_results(labelled, ['assert n == 101', 'assert n == 303'])!
	// Other uses of labels remain unsupported.
	rejected := generate_partial('jumps.v', 'fn f() { again: unsafe { goto again } }', 64)!
	assert rejected.functions == 0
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
	// The width of arithmetic with a composed literal is not known.
	mixed := generate_partial('mixed.v', 'fn f(y u16) u16 { return y + (1 << 8) }', 64)!
	assert mixed.functions == 1
	assert mixed.obligations.any(it.description.starts_with('the result fits its type'))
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
	assert os.ls(cache.path())!.len == 0
	assert !cache.contains_proof()
	assert os.ls(directory)!.len == 2
}

fn prepare_proof_cache(executable string, query string, config SolverConfig) !ProofCache {
	mut solver := Solver{ executable: executable, config: config }
	return solver.proof_cache(query)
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
[ "$1" = "--lang=smt2" ] && query=$4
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
	assert !check(Obligation{ ...obligation, smtlib: obligation.query() + '\n' }, config)!.cached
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

fn test_proof_cache_store_preserves_another_writers_temporary() ! {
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
	other := os.join_path(directory, '${rand.uuid_v4()}.tmp')
	os.write_file(other, 'in progress')!
	cache.store_proof(executable)!
	assert os.read_file(other)! == 'in progress'
	assert cache.contains_proof()
	assert os.ls(directory)!.len == 3
}

fn test_proof_cache_record_is_written_byte_exact() ! {
	directory := cache_test_directory()!
	defer { os.rmdir_all(directory) or {} }
	path, mut file := os.create_temp_file(directory)!
	record := '${proof_cache_schema}\nkey\nunsat\n'
	write_proof_record(mut file, record)!
	// On Windows a text-mode write would store CRLF and be three bytes longer.
	assert os.file_size(path) == record.len
	assert os.read_file(path)! == record
	// A second writer gets a different file and leaves the first one intact.
	second, mut other := os.create_temp_file(directory)!
	write_proof_record(mut other, 'other')!
	assert second != path
	assert os.read_file(second)! == 'other'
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

fn test_function_defer_generation() ! {
	program := generate('defer.v', 'fn f() {
		mut value := 0
		defer { assert value == 1 }
		value = 1
	}', 64)!
	assert program.functions == 1
	assert program.obligations.len == 1
	assert !program.obligations[0].query().contains('(assert false)')
	assert program.obligations[0].description.starts_with('assertion:')
}

fn test_function_wide_defer_generation() ! {
	program := generate('defer.v', 'fn f() { defer(fn) { assert true } }', 64)!
	assert program.functions == 1
	assert program.obligations.len == 1
}

fn test_unsupported_defers_fail_closed() ! {
	cases := [
		'fn f() { defer { return } }',
		'fn f() { return; defer { return } }',
	]
	// A loop without a bound verifies one arbitrary iteration, as outside of a defer.
	assert generate('endless.v', 'fn f() { defer { for {} } }', 64)!.functions == 1
	for source in cases {
		_ := generate('unsupported_defer.v', source, 64) or { continue }
		assert false, source
	}
}

fn test_function_defer_solver_when_available() ! {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	executable := os.getenv(if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' })
	solver := if executable != '' {
		executable
	} else {
		os.find_abs_path_of_executable(kind.str()) or {
			eprintln('Skipping defer solver tests: install ${kind}')
			return
		}
	}
	config := SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 5000
	}
	for bits in [32, 64] {
		good := generate('defer_good.v', 'fn f(flag bool) int
			ensures result == 1 || result == 2
		{
			if flag { return 1 }
			mut value := 2
			defer { assert value == 9 }
			defer { value = 9 }
			return value
		}', bits)!
		for obligation in good.obligations {
			result := check(obligation, config)!
			assert result.status == .proved, obligation.description
		}
		late := generate('defer_late.v', 'fn f(flag bool) {
			mut value := 0
			defer { assert value == 1 }
			value = 1
			if flag { return }
			value = 2
			defer { assert value == 2; value = 1 }
		}', bits)!
		assert late.obligations.len == 3
		for obligation in late.obligations {
			result := check(obligation, config)!
			assert result.status == .proved, obligation.description
		}
		late_bad := generate('defer_late_bad.v', 'fn f(flag bool) {
			mut value := 0
			defer { assert value == 1 }
			value = 1
			if flag { return }
			value = 2
			defer { assert value == 3; value = 1 }
		}', bits)!
		assert late_bad.obligations.len == 3
		assert check(late_bad.obligations[0], config)!.status == .proved
		assert check(late_bad.obligations[1], config)!.status == .disproved
		assert check(late_bad.obligations[2], config)!.status == .proved

		call := defer_call_program(bits)!
		last := call.obligations.last()
		assert last.inputs.filter(it.name.starts_with('result of identity')).len == 1
		result_call := check(last, config)!
		assert result_call.status == .disproved
		assert result_call.detail.contains('result of identity')

		combined := generate('defer_range_match.v', 'fn f(flag bool) {
			mut value := 0
			defer {
				for i in 0 .. 2 { value += i }
				assert value == 1
			}
			value = match flag {
				true { 1 }
				else { 1 }
			}
			value = value - 1
		}', bits)!
		assert combined.obligations.filter(it.description.starts_with('assertion:')).len == 1
		for obligation in combined.obligations {
			assert check(obligation, config)!.status == .proved, obligation.description
		}

		// Every exit must snapshot the return value before the two defers run.
		source := 'fn choose(stop bool) int
			ensures !stop || result == 1
			ensures stop || result == 3
		{
			mut total := 0
			defer { assert total == 9 }
			defer { total = 9 }
			for i in 1 .. 3 {
				total += i
				match stop {
					true { return total }
					else {}
				}
			}
			return total
		}'
		exits := generate_partial('exits.v', source, bits)!
		assert exits.skipped.len == 0, exits.skipped.str()
		assert exits.obligations.filter(it.description.starts_with('postcondition')).len == 6
		assert exits.obligations.filter(it.description.starts_with('assertion:')).len == 3
		for obligation in exits.obligations {
			assert check(obligation, config)!.status == .proved, obligation.description
		}
		changed := generate_partial('changed.v', source.replace('total = 9', 'total += 8'), bits)!
		assert changed.skipped.len == 0, changed.skipped.str()
		checks := changed.obligations.filter(it.description.starts_with('assertion:'))
		assert checks.len == 3
		assert check(checks[0], config)!.status == .proved
		assert check(checks[1], config)!.status == .proved
		assert check(checks[2], config)!.status == .disproved

		bad := generate('defer_bad.v', 'fn f() {
			mut value := 0
			defer { assert value == 1 }
			value = 2
		}', bits)!
		result := check(bad.obligations.last(), config)!
		assert result.status == .disproved
	}
}

fn defer_call_program(bits int) !Program {
	return generate('defer_call.v', 'fn identity(x int) int
		ensures result == x
		{ return x }
		fn f(x int) {
			defer { assert identity(x) == 0 }
		}', bits)
}

fn test_defer_validation_does_not_emit_call_results() ! {
	for bits in [32, 64] {
		program := defer_call_program(bits)!
		assert program.functions == 2
		assert program.obligations.len == 2
		last := program.obligations.last()
		assert last.function_name == 'f'
		assert last.inputs.len == 2
		assert last.inputs.filter(it.name.starts_with('result of identity')).len == 1
		assert last.query().count('(declare-fun c') == 1
		assert 'identity' in last.dependencies
	}
}

fn test_defer_validation_keeps_constant_initializer_checks() ! {
	for bits in [32, 64] {
		program := generate_partial('defer_constant.v', 'const table = [10, 20]
			const selected = table[1]
			fn unreachable() {
				return
				defer { assert selected == 20 }
			}
			fn reachable() {
				defer { assert selected == 20 }
			}', bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.functions == 2
		unreachable := program.obligations.filter(it.function_name == 'unreachable')
		assert unreachable.len == 1
		assert unreachable[0].description.contains('element index is in bounds')
		assert unreachable[0].query().contains('(assert true)')
		reachable := program.obligations.filter(it.function_name == 'reachable')
		assert reachable.len == 2
		assert reachable[0].description.contains('element index is in bounds')
		assert reachable[1].description.starts_with('assertion:')
		assert reachable[1].query().contains('(set-logic QF_AUFBV)')
	}
}

fn test_defer_range_expansion_shares_function_budget() ! {
	for bits in [32, 64] {
		boundary := generate('defer_range_boundary.v', 'fn f() {
			defer {
				for i in 0 .. 32 { assert i >= 0 }
			}
		}', bits)!
		assert boundary.functions == 1
		// 32 validation steps and 32 execution steps; only execution
		// contributes obligations.
		assert boundary.obligations.len == 32
		program := generate_partial('defer_range_over_budget.v', 'fn bad() {
			assert true
			defer {
				for i in 0 .. 33 { assert i >= 0 }
			}
		}
		fn good() { assert true }', bits)!
		// Beyond the budget, one arbitrary iteration stands for every one.
		assert program.functions == 2
		assert program.skipped.len == 0
		assert program.obligations.len == 3
		assert program.obligations.filter(it.function_name == 'good').len == 1
	}
}
