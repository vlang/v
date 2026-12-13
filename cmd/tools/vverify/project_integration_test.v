module main

import os
import rand

fn project_test_directory() string {
	directory := os.join_path(os.vtmp_dir(), 'vverify_project_test_${rand.uuid_v4()}')
	os.mkdir_all(directory) or { panic(err) }
	return directory
}

fn project_verify(args []string) os.Result {
	compiler := os.getenv_opt('VEXE') or { @VEXE }
	mut command := [compiler, 'verify']
	command << args
	return os.exec(command)
}

fn test_project_cli_reports_incomplete_coverage_and_never_passes_empty_work() {
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	directory := project_test_directory()
	defer { os.rmdir_all(directory) or {} }
	path := os.join_path(directory, 'mixed.v')
	os.write_file(path, 'module mixed\nstruct Box { value f64 }\nfn safe(x int) { assert x == x }\nfn unsupported(x Box) f64 { return x.value }')!
	result := project_verify(['--solver', solver, path])
	assert result.exit_code == 3, result.output
	assert result.output.contains('proved assertion'), result.output
	assert result.output.contains('skipped `unsupported`'), result.output
	assert result.output.contains('1 functions checked; 1 skipped'), result.output
	allowed := project_verify(['--allow-skips', '--solver', solver, path])
	assert allowed.exit_code == 0, allowed.output
	os.write_file(path, 'fn unsupported() { for {} }')!
	empty := project_verify(['--allow-skips', '--solver', 'missing-solver', path])
	assert empty.exit_code == 3, empty.output
	assert empty.output.contains('0 functions checked'), empty.output
	assert !empty.output.contains('cannot find'), empty.output
	dependency := os.join_path(directory, 'helpers')
	os.mkdir_all(dependency)!
	os.write_file(os.join_path(dependency, 'helpers.v'), 'module helpers\npub fn ok() { assert true }')!
	os.write_file(path, 'import helpers\nfn unsupported() { helpers.ok(); for {} }')!
	dependencies_only := project_verify(['--allow-skips', '--solver', 'missing-solver', path])
	assert dependencies_only.exit_code == 3, dependencies_only.output
	assert dependencies_only.output.contains('0 functions checked from the selection'), dependencies_only.output
	assert !dependencies_only.output.contains(': proved '), dependencies_only.output
}

fn test_project_cli_follows_public_contracts_across_files_and_modules() {
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	directory := project_test_directory()
	defer { os.rmdir_all(directory) or {} }
	module_dir := os.join_path(directory, 'limits')
	os.mkdir_all(module_dir)!
	os.write_file(os.join_path(directory, 'client.v'), 'module client\nimport limits as lim\npub fn use_limit(x u32) u32\nensures result == x\n{ return helper(lim.identity(x)) }')!
	os.write_file(os.join_path(directory, 'helper.v'), 'module client\nfn helper(x u32) u32\nensures result == x\n{ return x }')!
	callee := os.join_path(module_dir, 'limits.v')
	os.write_file(callee, 'module limits\npub fn identity(x u32) u32\nensures result == x\n{ return x }\nfn unsupported() { for {} }')!
	proof := project_verify(['--solver', solver, directory])
	assert proof.exit_code == 0, proof.output
	assert proof.output.contains('3 functions checked; 0 skipped'), proof.output
	assert proof.output.contains('`limits.identity`'), proof.output
	assert proof.output.contains('`use_limit`'), proof.output
	// A broken imported body must block the caller, including after a cached success.
	os.write_file(callee, 'module limits\npub fn identity(x u32) u32\nensures result > x\n{ return x }')!
	failure := project_verify(['--solver', solver, directory])
	assert failure.exit_code == 1, failure.output
	assert failure.output.contains('depends on unproved contracts in `limits.identity`'), failure.output
	assert !failure.output.contains('proved postcondition of `use_limit`'), failure.output
}

fn test_project_cli_reports_unsatisfiable_requires_and_blocks_vacuous_body() {
	directory := project_test_directory()
	defer { os.rmdir_all(directory) or {} }
	path := os.join_path(directory, 'impossible.v')
	os.write_file(path, 'module impossible\npub fn vacuous(x int) int\nrequires x > 0\nx < 0\nensures result > x\n{ return x }\npub fn caller(x int) int { return vacuous(x) }')!
	for kind in ['z3', 'cvc5'] {
		env_name := if kind == 'z3' { 'Z3_EXE' } else { 'CVC5_EXE' }
		solver := os.find_abs_path_of_executable(os.getenv_opt(env_name) or { kind }) or { continue }
		result := project_verify(['--solver-kind', kind, '--solver', solver, path])
		assert result.exit_code == 1, result.output
		assert result.output.contains('unsatisfiable'), result.output
		assert result.output.contains('body proof is blocked'), result.output
		assert result.output.contains('depends on unproved contracts in `vacuous`'), result.output
		assert !result.output.contains(': proved '), result.output
	}
}

fn test_project_cli_cache_reuses_only_unchanged_proof_queries() {
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	directory := project_test_directory()
	defer { os.rmdir_all(directory) or {} }
	path := os.join_path(directory, 'identity.v')
	cache := os.join_path(directory, 'proof-cache')
	os.write_file(path, 'fn identity(x u32) { assert x == x }')!
	first := project_verify(['--solver', solver, '--cache-dir', cache, path])
	assert first.exit_code == 0, first.output
	assert first.output.contains('0 cached'), first.output
	second := project_verify(['--solver', solver, '--cache-dir', cache, path])
	assert second.exit_code == 0, second.output
	assert second.output.contains('1 cached'), second.output
	os.write_file(path, 'fn identity(x u32) { assert x > x }')!
	changed := project_verify(['--solver', solver, '--cache-dir', cache, path])
	assert changed.exit_code == 1, changed.output
	assert changed.output.contains('0 cached'), changed.output
}

fn test_project_cli_checks_struct_methods_and_loop_invariants() {
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	directory := project_test_directory()
	defer { os.rmdir_all(directory) or {} }
	path := os.join_path(directory, 'counter.v')
	source := "struct Counter {
	mut:
		value int
	}
	fn (c Counter) read() int { return c.value }
	fn count(limit int) int
		requires limit >= 0
		ensures result == limit
	{
		mut counter := Counter{}
		for counter.value < limit {
			assert counter.value <= limit, 'invariant'
			counter.value += 1
		}
		return counter.read()
	}"
	os.write_file(path, source)!
	proof := project_verify(['--solver', solver, path])
	assert proof.exit_code == 0, proof.output
	assert proof.output.contains('proved loop invariant preservation'), proof.output
	assert proof.output.contains('2 functions checked; 0 skipped'), proof.output
	os.write_file(path, source.replace('+= 1', '+= 2'))!
	failure := project_verify(['--solver', solver, path])
	assert failure.exit_code == 1, failure.output
	assert failure.output.contains('loop invariant preservation:'), failure.output
	assert failure.output.contains('loop counter.value ='), failure.output
}

fn test_project_cli_checks_heap_aliases_channel_capacity_and_wait() {
	directory := project_test_directory()
	defer { os.rmdir_all(directory) or {} }
	path := os.join_path(directory, 'resources.v')
	source := 'struct Cell {
	mut:
		value int
	}
	fn echo(x int) int { return x }
	fn check(n int) {
		mut a := &Cell{value: n}
		alias := a
		a.value = 4
		c := chan int{cap: 1}
		c <- alias.value
		x := <-c
		t := spawn echo(x)
		y := t.wait()
		assert y == 4
	}'
	for kind in ['z3', 'cvc5'] {
		env_name := if kind == 'z3' { 'Z3_EXE' } else { 'CVC5_EXE' }
		solver := os.find_abs_path_of_executable(os.getenv_opt(env_name) or { kind }) or { continue }
		args := ['--solver-kind', kind, '--solver', solver, path]
		os.write_file(path, source)!
		proof := project_verify(args)
		assert proof.exit_code == 0, proof.output
		assert proof.output.contains('2 functions checked; 0 skipped'), proof.output
		assert proof.output.contains('proved channel receive has data'), proof.output
		assert proof.output.contains('proved thread has not been joined'), proof.output
		os.write_file(path, source.replace('c <- alias.value', 'c <- alias.value\n c <- n'))!
		failure := project_verify(args)
		assert failure.exit_code == 1, failure.output
		assert failure.output.contains('channel send has space'), failure.output
		assert failure.output.contains('can fail in `check`'), failure.output
	}
}

fn test_project_cli_checks_reference_snapshots_with_value_methods() {
	directory := project_test_directory()
	defer { os.rmdir_all(directory) or {} }
	path := os.join_path(directory, 'snapshots.v')
	source := 'struct Cell {
	mut:
		value int
	}
	fn (c Cell) get() int { return c.value }
	fn read_snapshot(p &Cell) int {
		snapshot := *p
		return snapshot.get()
	}
	fn check(n int) {
		mut p := &Cell{value: n}
		alias := p
		snapshot := *alias
		p.value = 9
		assert snapshot.get() == n
		assert read_snapshot(alias) == 9
	}'
	for kind in ['z3', 'cvc5'] {
		env_name := if kind == 'z3' { 'Z3_EXE' } else { 'CVC5_EXE' }
		solver := os.find_abs_path_of_executable(os.getenv_opt(env_name) or { kind }) or { continue }
		args := ['--solver-kind', kind, '--solver', solver, path]
		os.write_file(path, source)!
		proof := project_verify(args)
		assert proof.exit_code == 0, proof.output
		assert proof.output.contains('3 functions checked; 0 skipped'), proof.output
		os.write_file(path, source.replace('assert snapshot.get() == n', 'assert snapshot.get() == 9'))!
		failure := project_verify(args)
		assert failure.exit_code == 1, failure.output
		assert failure.output.contains('can fail in `check`'), failure.output
	}
}

fn test_map_option_and_result_paths_in_project() {
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	directory := project_test_directory()
	defer { os.rmdir_all(directory) or {} }
	os.write_file(os.join_path(directory, 'lookup.v'), 'module lookup
		fn lookup(key int) ?int {
			values := {1: 7}
			value := values[key] or { return none }
			return value
		}
		fn require_value(key int) !int {
			value := lookup(key) or { return error("missing") }
			return value
		}')!
	path := os.join_path(directory, 'check.v')
	source := 'module lookup
		fn check(key int) {
			value := require_value(key) or { 0 }
			assert key != 1 || value == 7
			assert key == 1 || value == 0
		}'
	os.write_file(path, source)!
	valid := project_verify(['--solver', solver, directory])
	assert valid.exit_code == 0, valid.output
	assert valid.output.contains('3 functions checked; 0 skipped'), valid.output
	os.write_file(path, source.replace('value == 0', 'value == 7'))!
	bad := project_verify(['--solver', solver, directory])
	assert bad.exit_code == 1, bad.output
	assert bad.output.contains('can fail in `check`'), bad.output
}
