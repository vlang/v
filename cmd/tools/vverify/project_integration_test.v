module main

import os
import rand
import v.verify

fn project_test_directory() string {
	directory := os.join_path(os.vtmp_dir(), 'vverify_project_test_${rand.uuid_v4()}')
	os.mkdir_all(directory) or { panic(err) }
	return directory
}

fn project_verify(args []string) os.Result {
	compiler := os.getenv_opt('VEXE') or { @VEXE }
	mut command := [compiler, '-no-prod-options', 'verify']
	command << args
	return os.exec(command)
}

// Keep the two projects independent so both CLI runs can read their sources concurrently.
fn project_verify_pair(path string, source string, changed string, args []string) !(os.Result, os.Result) {
	other := project_test_directory()
	defer { os.rmdir_all(other) or {} }
	changed_path := os.join_path(other, os.file_name(path))
	os.write_file(path, source)!
	os.write_file(changed_path, changed)!
	worker := spawn project_verify([...args, changed_path])
	result := project_verify([...args, path])
	return result, worker.wait()
}

fn test_project_cli_reports_incomplete_coverage_and_never_passes_empty_work() {
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	directory := project_test_directory()
	defer { os.rmdir_all(directory) or {} }
	path := os.join_path(directory, 'mixed.v')
	os.write_file(path, 'module mixed\nfn safe(x int) { assert x == x }\nfn unsupported(x int) int {\nagain: unsafe { goto again }\nreturn x\n}')!
	result := project_verify(['--solver', solver, path])
	assert result.exit_code == 3, result.output
	assert result.output.contains('proved assertion'), result.output
	assert result.output.contains('skipped `unsupported`'), result.output
	assert result.output.contains('1 functions checked; 1 skipped'), result.output
	allowed := project_verify(['--allow-skips', '--solver', solver, path])
	assert allowed.exit_code == 0, allowed.output
	os.write_file(path, 'fn unsupported() { again: unsafe { goto again } }')!
	empty := project_verify(['--allow-skips', '--solver', 'missing-solver', path])
	assert empty.exit_code == 3, empty.output
	assert empty.output.contains('0 functions checked'), empty.output
	assert !empty.output.contains('cannot find'), empty.output
	dependency := os.join_path(directory, 'helpers')
	os.mkdir_all(dependency)!
	os.write_file(os.join_path(dependency, 'helpers.v'), 'module helpers\npub fn ok() { assert true }')!
	os.write_file(path, 'import helpers\nfn unsupported() { helpers.ok(); again: unsafe { goto again } }')!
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
	os.write_file(callee, 'module limits\npub fn identity(x u32) u32\nensures result == x\n{ return x }\nfn unsupported() { again: unsafe { goto again } }')!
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
	proof, failure := project_verify_pair(path, source, source.replace('+= 1', '+= 2'), [
		'--solver',
		solver,
	])!
	assert proof.exit_code == 0, proof.output
	assert proof.output.contains('proved loop invariant preservation'), proof.output
	assert proof.output.contains('2 functions checked; 0 skipped'), proof.output
	assert failure.exit_code == 1, failure.output
	assert failure.output.contains('loop invariant preservation:'), failure.output
	assert failure.output.contains('loop counter.value ='), failure.output
}

fn test_explicit_specializations_and_interface_method_dispatch() {
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	directory := project_test_directory()
	defer { os.rmdir_all(directory) or {} }
	source := 'interface Getter { get() int }
		struct Counter { value int }
		fn (c Counter) get() int { return c.value }
		fn identity[T](x T) T { return x }
		fn check(n int) {
			c := Counter{value:n}
			view := Getter(c)
			assert identity[int](view.get()) == n
			assert identity[f64](0.5) + 0.25 == 0.75
		}'
	path := os.join_path(directory, 'types.v')
	valid, failed := project_verify_pair(path, source, source.replace('return x', 'assert x == x; return x'), [
		'--solver',
		solver,
	])!
	assert valid.exit_code == 0, valid.output
	assert valid.output.contains('3 functions checked; 0 skipped'), valid.output
	// The int instance succeeds. The f64 instance fails on NaN, even though the
	// only call here uses a finite input. The caller expands the body for that
	// input, so its own goals are proved.
	assert failed.exit_code == 1, failed.output
	assert failed.output.contains('can fail in `identity`'), failed.output
	assert !failed.output.contains('can fail in `check`'), failed.output
	assert !failed.output.contains('depends on unproved contracts'), failed.output
}

fn test_recursive_descent_guards_sequence_caller() {
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	directory := project_test_directory()
	defer { os.rmdir_all(directory) or {} }
	path := os.join_path(directory, 'count.v')
	source := 'fn count(n int) int
		requires n >= 0
		ensures result == n
	{
		if n == 0 { return 0 }
		return count(n - 1) + 1
	}
	fn caller() {
		mut values := []int{len:2}
		values[1] = count(2)
		mut text := "v"
		text += "!"
		assert values[1] == text.len
	}'
	valid, invalid := project_verify_pair(path, source, source.replace('count(n - 1) + 1', 'count(n)'), [
		'--solver',
		solver,
	])!
	assert valid.exit_code == 0, valid.output
	assert valid.output.contains('proved recursive call decreases'), valid.output
	assert valid.output.contains('2 functions checked; 0 skipped'), valid.output
	assert invalid.exit_code == 1, invalid.output
	assert invalid.output.contains('can fail in `count`'), invalid.output
	assert invalid.output.contains('depends on unproved contracts in `count`'), invalid.output
}

fn test_project_cli_checks_scalar_sizes_c_abs_and_printed_backend_function() {
	directory := project_test_directory()
	defer { os.rmdir_all(directory) or {} }
	path := os.join_path(directory, 'target.c.v')
	for kind in ['z3', 'cvc5'] {
		env_name := if kind == 'z3' { 'Z3_EXE' } else { 'CVC5_EXE' }
		solver := os.find_abs_path_of_executable(os.getenv_opt(env_name) or { kind }) or { continue }
		args := ['--solver-kind', kind, '--solver', solver]
		source := 'module main
		fn C.abs(x i32) i32
		fn magnitude(x i32) {
			assert sizeof(i32) == 4
			if x == min_i32 { return }
			y := C.abs(x)
			assert y >= 0
		}'
		proof, failure := project_verify_pair(path, source, source.replace('if x == min_i32 { return }', ''), args)!
		assert proof.exit_code == 0, proof.output
		assert proof.output.contains('proved C.abs argument is not INT_MIN'), proof.output
		assert proof.output.contains('3 proved, 0 disproved, 0 unknown; 1 functions checked; 0 skipped'), proof.output
		assert failure.exit_code == 1, failure.output
		assert failure.output.contains('x = -2147483648'), failure.output
		query := os.join_path(directory, '${kind}.smt2')
		os.write_file(path, 'module main\nfn mix(x u32, y u32, z u32) u32 { return (x ^ y) & ~z }')!
		backend := project_verify(['--check-c-backend', '--emit-smt', query, ...args, path])
		assert backend.exit_code == 0, backend.output
		assert backend.output.contains('proved C backend bitwise equivalence in `mix`'), backend.output
		smt := os.read_file(query)!
		assert smt.contains('bvxor') && smt.contains('bvand') && smt.contains('bvnot'), smt
		os.write_file(path, 'fn inc(x u32) u32 { return x + 1 }')!
		unsupported := project_verify(['--check-c-backend', ...args, path])
		assert unsupported.exit_code == 2, unsupported.output
		assert unsupported.output.contains('only bitwise expressions'), unsupported.output
	}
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
		args := ['--solver-kind', kind, '--solver', solver]
		proof, failure := project_verify_pair(path, source, source.replace('c <- alias.value', 'c <- alias.value\n c <- n'), args)!
		assert proof.exit_code == 0, proof.output
		assert proof.output.contains('2 functions checked; 0 skipped'), proof.output
		assert proof.output.contains('proved channel receive has data'), proof.output
		assert proof.output.contains('proved thread has not been joined'), proof.output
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
		args := ['--solver-kind', kind, '--solver', solver]
		proof, failure := project_verify_pair(path, source, source.replace('assert snapshot.get() == n', 'assert snapshot.get() == 9'), args)!
		assert proof.exit_code == 0, proof.output
		assert proof.output.contains('3 functions checked; 0 skipped'), proof.output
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

fn test_explicit_files_cannot_bypass_host_source_selection() ! {
	created := os.join_path(os.vtmp_dir(), 'vverify_selection_${rand.uuid_v4()}')
	os.mkdir_all(created)!
	defer { os.rmdir_all(created) or {} }
	// The project reports resolved paths (macOS's /tmp is a link to /private/tmp).
	directory := os.real_path(created)
	valid := os.join_path(directory, 'valid.v')
	os.write_file(valid, 'module checked\npub fn valid() { assert true }')!
	foreign := $if windows { 'foreign_linux.c.v' } $else { 'foreign_windows.c.v' }
	for name in ['excluded_test.v', 'excluded_d_verify_missing_feature.v', foreign] {
		path := os.join_path(directory, name)
		// A directory check would silently omit this invalid function. Discovery
		// must reject it before any obligations for the other file can succeed.
		os.write_file(path, 'module checked\npub fn invalid() int { return true }')!
		load_verification_project([valid, path]) or {
			assert err.msg().contains('not selected by the host C backend'), err.msg()
			assert err.msg().contains(path), err.msg()
			continue
		}
		assert false, 'explicit file escaped host source selection: ${name}'
	}
	project := load_verification_project([directory])!
	assert project.inputs().len == 1
	assert project.inputs()[0].file == valid
}

fn test_project_checker_uses_loaded_bytes_for_roots_and_reachable_imports() ! {
	directory := os.join_path(os.vtmp_dir(), 'vverify_snapshot_${rand.uuid_v4()}')
	os.mkdir_all(directory)!
	defer { os.rmdir_all(directory) or {} }
	library := os.join_path(directory, 'helpers')
	os.mkdir(library)!
	client := os.join_path(directory, 'client.v')
	helper := os.join_path(library, 'helper.v')
	os.write_file(client, 'module client\nimport helpers\npub fn identity(value int) int { return helpers.identity(value) }')!
	os.write_file(helper, 'module helpers\npub fn identity(value int) int { return value }')!
	project := load_verification_project([directory])!
	assert project.inputs().len == 2
	// Changes after discovery must not replace any source bytes sent to the checker.
	os.write_file(client, 'this is no longer valid V source')!
	os.write_file(helper, 'neither is this imported file')!
	os.write_file(os.join_path(directory, 'new_sibling.v'), 'invalid sibling added after discovery')!
	check_project_sources(project)!
}

fn test_project_checker_does_not_accept_live_repairs_to_a_bad_snapshot() ! {
	directory := os.join_path(os.vtmp_dir(), 'vverify_bad_snapshot_${rand.uuid_v4()}')
	os.mkdir_all(directory)!
	defer { os.rmdir_all(directory) or {} }
	client := os.join_path(directory, 'client.v')
	os.write_file(client, 'module client\npub fn identity(value int) int { return true }')!
	project := load_verification_project([client])!
	os.write_file(client, 'module client\npub fn identity(value int) int { return value }')!
	check_project_sources(project) or {
		assert err.msg().contains('V type checking failed'), err.msg()
		assert err.msg().contains(client), err.msg()
		return
	}
	assert false, 'type checking used the repaired live file instead of the discovered snapshot'
}

fn test_edited_vlib_root_checks_candidate_bytes_with_module_siblings() ! {
	file := os.join_path(vlib_directory(), 'math', 'cbrt.v')
	project := load_verification_project([file])!
	root := project.sources[0]
	mut sources := project.sources.clone()
	// cbrt uses is_nan and other functions from siblings outside this selection.
	sources[0] = verify.SourceFile{ ...root, source: root.source + '\nfn candidate() int { return 1 }' }
	compile_project_snapshot(VerificationProject{ ...project, sources: sources }, '', '',
		original_root: root
	)!
	assert os.read_file(file)! == root.source
	sources[0] = verify.SourceFile{ ...root, source: root.source + '\nfn candidate() int { return true }' }
	compile_project_snapshot(VerificationProject{ ...project, sources: sources }, '', '',
		original_root: root
	) or {
		assert err.msg().contains('V type checking failed'), err.msg()
		assert err.msg().contains(file), err.msg()
		assert os.read_file(file)! == root.source
		return
	}
	assert false, 'type checking accepted an invalid edit to a valid vlib file'
}

fn test_builtin_and_modules_that_use_yaml_pass_the_type_check() ! {
	vlib := vlib_directory()
	project := load_verification_project([os.join_path(vlib, 'builtin')])!
	// V accepts more in `builtin` than in a program; a function with a real type
	// error keeps it, so that the verifier skips the function.
	errors := project.sources.map(it.type_errors.len).filter(it > 0)
	assert errors.len > 0
	for source in project.sources {
		for problem in source.type_errors {
			assert problem.line > 0
			assert !is_builtin_privilege(problem.message), problem.message
		}
	}
	check_project_sources(project)!
	check_project_sources(load_verification_project([os.join_path(vlib, 'yaml')])!)!
}

fn test_builtin_privileges_do_not_hide_type_errors() {
	for message in ['struct name `array` must begin with capital letter',
		'pointer indexing is only allowed in `unsafe` blocks',
		'cannot use `u64` as `int` in argument 1 to `vcalloc`'] {
		assert is_builtin_privilege(message), message
	}
	for message in ['mismatched types `string` and `int`',
		'cannot use `string` as type `int` in return argument',
		'cannot use `string` as `int` in argument 1 to `f`', 'undefined ident: `x`'] {
		assert !is_builtin_privilege(message), message
	}
}
