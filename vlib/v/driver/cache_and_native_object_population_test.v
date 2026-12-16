module driver

import os
import time
import v.cmdexec
import v.flat
import v.modulecache
import v.pref
import v.tempname
import v.transform
import v.types

const population_helper_mode_env = 'V3_TEST_POPULATION_LOCK_HELPER'
const population_helper_dir_env = 'V3_TEST_POPULATION_LOCK_DIR'

fn testsuite_begin() {
	if os.getenv(population_helper_mode_env) != '' {
		run_population_lock_helper()
	}
	if root := os.getenv_opt('V_NATIVE_OBJECT_POPULATION_TEST') {
		run_native_object_population_helper(root)
	}
}

// run_population_lock_helper is the other build: `hold` takes the lock and keeps
// it until its release file appears, then exits without releasing it; `try`
// reports in its exit code whether it got the lock.
fn run_population_lock_helper() {
	dir := os.getenv(population_helper_dir_env)
	match os.getenv(population_helper_mode_env) {
		'hold' {
			if acquire_v3_cache_population_lock(dir) != .acquired {
				exit(2)
			}
			println('locked')
			os.flush()
			release_wait := time.new_stopwatch()
			for release_wait.elapsed() < 30 * time.second {
				if os.exists(os.join_path(dir, 'release')) {
					break
				}
				time.sleep(time.millisecond)
			}
			exit(0)
		}
		'try' {
			exit(match acquire_v3_cache_population_lock(dir) {
				.acquired { 0 }
				.held_elsewhere { 1 }
				.unusable { 4 }
			})
		}
		'instance-check' {
			os.setenv(instance_check_child_env, '1', true)
			os.setenv(v3_internal_cache_population_wait_env, '1', true)
			wait_for_v3_cache_population(dir)
			exit(0)
		}
		'handoff-parent' {
			if acquire_v3_cache_population_lock(dir) != .acquired {
				exit(31)
			}
			os.setenv(population_helper_mode_env, 'handoff-child', true)
			exit_with_child_build(os.executable(), []string{})
		}
		'handoff-child' {
			if acquire_v3_cache_population_lock(dir) != .acquired {
				exit(34)
			}
			os.write_file(os.join_path(dir, 'child-executed'), '23') or { exit(35) }
			release_v3_cache_population_lock()
			exit(23)
		}
		else {
			exit(3)
		}
	}
}

fn new_population_lock_helper(dir string, mode string) &os.Process {
	mut p := os.new_process(os.executable())
	mut env := os.environ()
	env[population_helper_mode_env] = mode
	env[population_helper_dir_env] = dir
	p.set_environment(env)
	p.set_redirect_stdio()
	return p
}

fn other_build_gets_population_lock(dir string) bool {
	mut p := new_population_lock_helper(dir, 'try')
	p.run()
	p.wait()
	code := p.code
	p.close()
	assert code in [0, 1], 'the helper could not use the lock: exit ${code}'
	return code == 0
}

fn population_test_state(root string, cold_modules []string, module_sources map[string][]string) V3ModuleCacheState {
	old_v3cache := os.getenv_opt('V3CACHE')
	os.setenv('V3CACHE', root, true)
	manager := modulecache.new_manager(@VEXEROOT, 'population lock test', true, '', '')
	if value := old_v3cache {
		os.setenv('V3CACHE', value, true)
	} else {
		os.unsetenv('V3CACHE')
	}
	mut state := V3ModuleCacheState{
		manager:        manager
		module_sources: module_sources
	}
	for name in cold_modules {
		state.parsed_from_source[name] = true
	}
	return state
}

fn test_large_cache_population_is_bounded() ! {
	root := os.join_path(os.vtmp_dir(), 'v3_population_gate_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		release_v3_cache_population_lock()
		os.rmdir_all(root) or {}
	}
	small := os.join_path(root, 'small.v')
	os.write_file(small, 'module small\n')!
	sources := {
		'small': [small]
		'again': [small]
	}
	limit := large_cold_cache_population_node_limit
	compiler_limit := compiler_tree_large_cold_cache_node_limit
	large := scoped_large_cold_cache_node_limit
	// A graph beyond the scoped limit may populate the cache within these bounds.
	warm := population_test_state(root, [], sources)
	assert v3_large_cache_population(false, warm, large) == .populate
	// Existing cache hits are not limited by cold-population bounds.
	assert v3_large_cache_population(false, warm, limit) == .populate
	assert v3_large_cache_population(true, warm, compiler_limit) == .populate
	assert v3_large_cache_population(false, warm, limit - 1) == .populate
	assert v3_large_cache_population(true, warm, compiler_limit - 1) == .populate
	// Nothing to publish: no lock is needed.
	assert !os.exists(os.join_path(warm.manager.dir, v3_cache_population_lock_name))

	// A native bridge with no builtin bundle uses the bounded whole-program path.
	mut bridge := population_test_state(root, ['builtin', 'small'], sources)
	bridge.native_bridge = true
	assert v3_large_cache_population(false, bridge, large) == .bypass
	assert !os.exists(os.join_path(bridge.manager.dir, v3_cache_population_lock_name))
	bridge.bundle_valid = true
	bridge.parsed_from_source.delete('builtin')
	assert v3_large_cache_population(false, bridge, large) == .populate
	release_v3_cache_population_lock()

	cold := population_test_state(root, ['small'], sources)
	assert v3_large_cache_population(false, cold, large) == .populate
	assert v3_large_cache_population(false, cold, limit - 1) == .populate
	// Cold population above the bound keeps the bypass.
	assert v3_large_cache_population(false, cold, limit) == .bypass
	assert v3_large_cache_population(true, cold, compiler_limit) == .bypass
	assert os.exists(os.join_path(cold.manager.dir, v3_cache_population_lock_name))
	// Asking again keeps the lock this build already holds. (On POSIX a process can
	// take its own record lock again anyway; Windows refuses a second handle.)
	assert v3_large_cache_population(false, cold, limit - 1) == .populate

	// The sources of every imported module count, cached or not, each file once.
	huge := os.join_path(root, 'huge.v')
	os.write_file(huge, 'x')!
	mut huge_sources := sources.clone()
	huge_sources['huge'] = [huge]
	too_large := population_test_state(root, ['small'], huge_sources)
	os.truncate(huge, u64(large_cold_cache_population_source_limit + 1 - os.file_size(small)))!
	assert v3_cache_module_source_bytes(too_large) == large_cold_cache_population_source_limit + 1
	assert v3_large_cache_population(false, too_large, limit - 1) == .bypass
	// The limit itself is admitted.
	os.truncate(huge, u64(large_cold_cache_population_source_limit - os.file_size(small)))!
	assert v3_cache_module_source_bytes(too_large) == large_cold_cache_population_source_limit
	assert v3_large_cache_population(false, too_large, limit - 1) == .populate
	// Compiler-module tests retain lower node and source bounds.
	os.truncate(huge, u64(compiler_tree_large_cold_cache_source_limit + 1 - os.file_size(small)))!
	assert v3_large_cache_population(true, too_large, limit - 1) == .bypass
	os.truncate(huge, u64(compiler_tree_large_cold_cache_source_limit - os.file_size(small)))!
	assert v3_large_cache_population(true, too_large, compiler_limit - 1) == .populate
	// The builtin bundle counts too.
	bundled := V3ModuleCacheState{
		manager:        too_large.manager
		module_sources: sources
		bundle_sources: [small, huge]
	}
	assert v3_cache_module_source_bytes(bundled) == os.file_size(small) + os.file_size(huge)
}

fn test_large_cache_population_keeps_the_bypass_without_a_usable_lock() ! {
	$if windows {
		// Windows has no portable way here to make a file unwritable to its owner.
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v3_population_readonly_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		release_v3_cache_population_lock()
		os.chmod(root, 0o755) or {}
		os.rmdir_all(root) or {}
	}
	state := population_test_state(root, ['types'], map[string][]string{})
	os.mkdir_all(state.manager.dir)!
	os.chmod(state.manager.dir, 0o555)!
	defer {
		os.chmod(state.manager.dir, 0o755) or {}
	}
	if os.is_writable(state.manager.dir) {
		// Running as root: permissions do not stop it.
		return
	}
	assert acquire_v3_cache_population_lock(state.manager.dir) == .unusable
	assert v3_large_cache_population(true, state, scoped_large_cold_cache_node_limit) == .bypass
}

fn test_one_build_at_a_time_holds_the_population_lock() {
	root := os.join_path(os.vtmp_dir(), 'v3_population_lock_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		release_v3_cache_population_lock()
		os.rmdir_all(root) or {}
	}
	state := population_test_state(root, ['types'], map[string][]string{})
	dir := state.manager.dir
	assert acquire_v3_cache_population_lock(dir) == .acquired
	assert !other_build_gets_population_lock(dir)
	// Releasing it lets the build that this one waits for take it.
	release_v3_cache_population_lock()
	assert other_build_gets_population_lock(dir)

	mut holder := new_population_lock_helper(dir, 'hold')
	holder.run()
	mut output := ''
	lock_wait := time.new_stopwatch()
	for lock_wait.elapsed() < 5 * time.second {
		if holder.is_pending(.stdout) {
			output += holder.stdout_read()
		}
		if output.contains('locked') || !holder.is_alive() {
			break
		}
		time.sleep(time.millisecond)
	}
	assert output.contains('locked')
	assert acquire_v3_cache_population_lock(dir) == .held_elsewhere
	assert v3_large_cache_population(true, state, scoped_large_cold_cache_node_limit) == .contended
	// The process that checks the instances of a build's generics follows its
	// build, which holds the lock.
	os.setenv(instance_check_child_env, '1', true)
	child_decision := v3_large_cache_population(true, state, scoped_large_cold_cache_node_limit)
	os.unsetenv(instance_check_child_env)
	assert child_decision == .populate
	// The holder exits without releasing the lock: the system releases it.
	os.write_file(os.join_path(dir, 'release'), '')!
	holder.wait()
	holder.close()
	assert acquire_v3_cache_population_lock(dir) == .acquired
}

fn test_instance_check_process_does_not_wait_for_its_parents_population_lock() ! {
	root := os.join_path(os.vtmp_dir(), 'v3_population_instance_check_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		release_v3_cache_population_lock()
		os.rmdir_all(root) or {}
	}
	assert acquire_v3_cache_population_lock(root) == .acquired
	mut child := new_population_lock_helper(root, 'instance-check')
	child.run()
	defer {
		if child.is_alive() {
			child.signal_kill()
		}
		child.close()
	}
	exit_wait := time.new_stopwatch()
	for exit_wait.elapsed() < 3 * time.second {
		if !child.is_alive() {
			break
		}
		time.sleep(time.millisecond)
	}
	assert !child.is_alive(), 'the checker waited for the lock held by its parent'
	child.wait()
	assert child.code == 0
}

fn test_child_build_releases_the_population_lock() ! {
	root := os.join_path(os.vtmp_dir(), 'v3_population_child_handoff_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut parent := new_population_lock_helper(root, 'handoff-parent')
	parent.run()
	parent.wait()
	code := parent.code
	output := parent.stdout_read() + parent.stderr_read()
	parent.close()
	assert code == 23, 'the child build status was not forwarded: ${code}: ${output}'
	assert os.read_file(os.join_path(root, 'child-executed'))! == '23'
}

fn run_native_object_population_helper(root string) {
	index := os.getenv('V_NATIVE_OBJECT_POPULATION_INDEX')
	os.write_file(os.join_path(root, 'ready_${index}'), '') or { panic(err) }
	mut ready := false
	start_wait := time.new_stopwatch()
	for start_wait.elapsed() < 10 * time.second {
		if os.is_file(os.join_path(root, 'start')) {
			ready = true
			break
		}
		time.sleep(time.millisecond)
	}
	if !ready {
		exit(2)
	}
	mut stats := CObjectCacheStats{}
	// Exercise the cache's lock and publication protocol with an instrumented compiler.
	object := compile_c_object_with_manifest(os.join_path(root, 'probe.o'), os.join_path(root,
		'probe.c'), os.join_path(root, 'cc'), ['-std=c11', '-w', '-x', 'c'], pref.host_target(),
		root, '', false, mut stats) or {
		eprintln(err)
		exit(1)
	}
	os.write_file(os.join_path(root, 'object_${index}'), object) or { panic(err) }
	exit(0)
}

fn run_native_object_population_wave(root string) ![]int {
	os.rm(os.join_path(root, 'start')) or {}
	mut processes := []&os.Process{}
	defer {
		for mut process in processes {
			if process.is_alive() {
				process.signal_kill()
			}
			process.wait()
			process.close()
		}
	}
	for index in 0 .. 3 {
		os.rm(os.join_path(root, 'ready_${index}')) or {}
		os.rm(os.join_path(root, 'object_${index}')) or {}
		mut environment := os.environ()
		environment['V_NATIVE_OBJECT_POPULATION_TEST'] = root
		environment['V_NATIVE_OBJECT_POPULATION_INDEX'] = index.str()
		environment['VTMP'] = os.join_path(root, 'tmp')
		mut process := os.new_process(os.executable())
		process.set_environment(environment)
		process.set_redirect_stdio()
		process.run()
		processes << process
	}
	mut ready := false
	ready_wait := time.new_stopwatch()
	for ready_wait.elapsed() < 10 * time.second {
		if [0, 1, 2].all(os.is_file(os.join_path(root, 'ready_${it}'))) {
			ready = true
			break
		}
		time.sleep(time.millisecond)
	}
	assert ready, 'native object helpers did not reach the start gate'
	os.write_file(os.join_path(root, 'start'), '')!
	mut codes := []int{}
	for mut process in processes {
		process.wait()
		codes << process.code
		if process.code != 0 {
			eprintln(process.stdout_slurp() + process.stderr_slurp())
		}
	}
	return codes
}

fn test_concurrent_native_objects_reuse_builds_and_recover_after_changes_and_failure() ! {
	$if windows {
		return // The counting compiler wrapper below uses a POSIX shell.
	}
	clang := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'native_object_population_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	log := os.join_path(root, 'compiles')
	fail_next := os.join_path(root, 'fail-next')
	os.write_file(os.join_path(root, 'cc'), '#!/bin/sh
for arg do
    if [ "$arg" = -c ]; then
        printf "compile\\n" >> ${os.quoted_path(log)}
        sleep 0.2
        if [ -f ${os.quoted_path(fail_next)} ]; then
            rm ${os.quoted_path(fail_next)}
            exit 42
        fi
    fi
done
exec ${os.quoted_path(clang)} "$@"
')!
	os.chmod(os.join_path(root, 'cc'), 0o755)!
	os.write_file(os.join_path(root, 'probe.c'), '#include "value.h"\nint probe(void) { return VALUE; }\n')!
	os.write_file(os.join_path(root, 'main.c'), 'int probe(void); int main(void) { return probe() != EXPECTED; }\n')!
	for wave, value in [77, 88, 99] {
		os.write_file(os.join_path(root, 'value.h'), '#define VALUE ${value}\n')!
		if wave == 2 {
			os.write_file(fail_next, '')!
		}
		codes := run_native_object_population_wave(root)!
		assert codes.filter(it == 0).len == if wave == 2 { 2 } else { 3 }, codes.str()
		assert codes.filter(it == 1).len == if wave == 2 { 1 } else { 0 }, codes.str()
		expected_compiles := if wave == 2 { 4 } else { wave + 1 }
		compiles := os.read_lines(log)!.len
		assert compiles == expected_compiles, 'expected ${expected_compiles} native compiles, got ${compiles}'
		object := os.read_file(os.join_path(root, 'object_${codes.index(0)}'))!
		for index, code in codes {
			if code == 0 {
				assert os.read_file(os.join_path(root, 'object_${index}'))! == object
			}
		}
		program := os.join_path(root, 'program')
		linked := cmdexec.run(clang, ['-DEXPECTED=${value}', os.join_path(root, 'main.c'), object,
			'-o', program])
		assert linked.exit_code == 0, linked.output
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, run.output
	}
	assert run_native_object_population_wave(root)! == [0, 0, 0]
	assert os.read_lines(log)!.len == 4, 'warm reuse must not compile a native object'
}

fn test_native_manifest_waiter_refreshes_dependency_digests() ! {
	root := os.join_path(os.vtmp_dir(), 'native_object_waiter_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	object := os.join_path(root, 'probe.o')
	header := os.join_path(root, 'value.h')
	manifest := os.join_path(root, 'probe.manifest')
	// Object contents are checked by the compile/link regression above.
	os.write_file(object, 'object')!
	os.write_file(header, '#define VALUE 1\n')!
	mut writer := CObjectCacheStats{}
	write_c_object_manifest(manifest, object, &CObjectDependencies{ files: [header] }, mut writer)!
	mut waiter := CObjectCacheStats{}
	assert valid_c_object_manifest(manifest, mut waiter) != none
	os.write_file(header, '#define VALUE 2\n')!
	assert valid_c_object_manifest_refreshed(manifest, true, mut waiter) == none
}

fn test_c_object_cache_detects_input_change_during_compile() ! {
	$if windows {
		return
	}
	clang := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'native_object_input_race_${os.getpid()}')
	cache := os.join_path(root, 'cache')
	os.mkdir_all(cache)!
	defer { os.rmdir_all(root) or {} }
	header := os.join_path(root, 'value.h')
	source := os.join_path(root, 'helper.c')
	compiler := os.join_path(root, 'cc')
	os.write_file(header, '#define RACE_VALUE 1\n')!
	os.write_file(source, '#include "value.h"\nint race_value(void) { return RACE_VALUE; }\n')!
	// The wrapper changes the dependency only after the object has been built.
	os.write_file(compiler, '#!/bin/sh
${os.quoted_path(clang)} "$@" || exit $?
for arg do
	if [ "$arg" = "-c" ]; then
		printf "#define RACE_VALUE 7\\n" > ${os.quoted_path(header)}
	fi
done
')!
	os.chmod(compiler, 0o755)!
	mut stats := CObjectCacheStats{}
	object := compile_c_object_with_manifest(os.join_path(root, 'helper.o'), source, compiler,
		['-x', 'c'], pref.host_target(), root, cache, false, mut stats)!
	assert stats.input_snapshot_races == 1
	assert os.dir(object) == root
	assert os.walk_ext(cache, '.o').len == 0
	main := os.join_path(root, 'main.c')
	out := os.join_path(root, 'program')
	os.write_file(main, 'int race_value(void); int main(void) { return race_value() != 1; }\n')!
	linked := cmdexec.run(clang, [main, object, '-o', out])
	assert linked.exit_code == 0, linked.output
	ran := cmdexec.run(out, [])
	assert ran.exit_code == 0, ran.output
}

fn test_cached_collision_identity_requires_a_valid_header_for_the_same_sources() {
	root := os.join_path(os.vtmp_dir(), 'v3_cache_collision_identity_${os.getpid()}')
	saved := os.getenv_opt('V3CACHE')
	os.setenv('V3CACHE', os.join_path(root, 'cache'), true)
	defer {
		if value := saved {
			os.setenv('V3CACHE', value, true)
		} else {
			os.unsetenv('V3CACHE')
		}
		os.rmdir_all(root) or {}
	}
	for mode in ['valid', 'disabled', 'missing', 'corrupt', 'stale', 'other_directory'] {
		source := os.join_path(root, mode, 'first', 'internal', 'internal.v')
		other := os.join_path(root, mode, 'second', 'internal', 'internal.v')
		os.mkdir_all(os.dir(source))!
		os.mkdir_all(os.dir(other))!
		os.write_file(source, 'module internal\npub fn value() int { return 1 }\n')!
		os.write_file(other, 'module internal\npub fn value() int { return 2 }\n')!
		writer := modulecache.new_manager(root, mode, true, '', '')
		entry := writer.write_header('internal', [source], 'module internal\npub fn value() int\n')!
		if mode == 'missing' {
			os.rm(entry.header)!
		} else if mode == 'corrupt' {
			os.write_file(entry.header, 'not a cached interface')!
		} else if mode == 'stale' {
			os.write_file(source, 'module internal\npub fn different() string { return "changed" }\n')!
		}
		reader := modulecache.new_manager(root, mode, mode != 'disabled', '', '')
		files := if mode == 'other_directory' { [other] } else { [source] }
		assert v3_cached_collision_identity(&reader, 'first.internal', 'internal', files) == if mode == 'valid' {
			'internal'
		} else {
			'first.internal'
		}, mode
		// A module already using its full name never adopts another identity.
		assert v3_cached_collision_identity(&reader, 'first.internal', 'first.internal', files) == 'first.internal'
	}
}

fn legacy_merge_monomorph_cache_specs(cached []transform.MonomorphCacheSpec, generated []transform.MonomorphCacheSpec) []transform.MonomorphCacheSpec {
	mut by_key := map[string]transform.MonomorphCacheSpec{}
	for specs in [cached, generated] {
		for spec in specs {
			key := '${spec.decl_key}\x00${spec.module}\x00${spec.args_text().join('\x1f')}'
			by_key[key] = spec
		}
	}
	mut keys := by_key.keys()
	keys.sort()
	mut merged := []transform.MonomorphCacheSpec{}
	for key in keys {
		merged << by_key[key]
	}
	return merged
}

fn test_merge_monomorph_cache_specs_uses_numeric_identity_and_legacy_output_order() {
	// Deliberately intern in the opposite order from the emitted spelling order.
	z_type := flat.source_type_id('SpecMergeZ')
	a_type := flat.source_type_id('SpecMergeA')
	mut specs := []transform.MonomorphCacheSpec{}
	for name in ['z', 'a'] {
		for mod in ['second', 'first'] {
			for ids in [[z_type], [a_type], [a_type, z_type], []u32{}] {
				specs << transform.MonomorphCacheSpec{
					decl_key: name
					module:   mod
					args:     flat.TypeTextList{ ids: ids }
				}
			}
		}
	}
	cached := specs.clone()
	mut generated := specs.clone()
	generated.reverse_in_place()
	assert merge_monomorph_cache_specs(cached, generated) == legacy_merge_monomorph_cache_specs(cached, generated)
	assert merge_monomorph_cache_specs([], []) == []transform.MonomorphCacheSpec{}
}

fn test_merge_monomorph_cache_specs_preserves_serialized_key_last_writer() {
	// The old output-key delimiter can also occur inside an interned spelling.
	// Preserve its last-writer rule at the serialization boundary.
	joined := transform.MonomorphCacheSpec{
		decl_key: 'same'
		module:   'same'
		args:     flat.TypeTextList.from_names(['SpecMergeA\x1fSpecMergeB'])
	}
	split := transform.MonomorphCacheSpec{
		decl_key: 'same'
		module:   'same'
		args:     flat.TypeTextList.from_names(['SpecMergeA', 'SpecMergeB'])
	}
	for specs in [[joined, split, joined], [split, joined, split]] {
		cached := specs[..2]
		generated := specs[2..]
		assert merge_monomorph_cache_specs(cached, generated) == legacy_merge_monomorph_cache_specs(cached, generated)
	}
}

// The object of a cached module is found under the implementer lists that the
// code of the module can depend on. These tests give module_signature() the
// signature of a program and the modules that the code of one module can name.

const scope_signature = [
	'IError=Error,MessageError,io.Eof,MyErr',
	'Shape=Circle,Square',
	'io.Reader=io.BufferedReader,os.File,Feed',
	'io.Writer=os.File',
	'log.Logger=log.Log',
	'#module Circle=main',
	'#module Error=builtin',
	'#module Feed=main',
	'#module IError=builtin',
	'#module MessageError=builtin',
	'#module MyErr=main',
	'#module Shape=main',
	'#module Square=main',
].join('\n')

fn test_interface_scope_module_facts_keep_exact_numeric_names_and_last_value() {
	short_id := flat.source_type_id('DriverScopeNumeric')
	generic_id := flat.source_type_id('DriverScopeNumeric[int]')
	scopes := parse_v3_interface_scopes('#module DriverScopeNumeric=first\n#module DriverScopeNumeric=second\n#module DriverScopeNumeric[int]=generic\n#module EmptyOwner=')
	assert scopes.modules[short_id] == 'second'
	assert scopes.modules[generic_id] == 'generic'
	assert scopes.declaring_module(short_id) == 'second'
	assert scopes.declaring_module(generic_id) == 'generic'
	assert scopes.declaring_module(flat.source_type_id('EmptyOwner')) == ''
	assert scopes.declaring_module(flat.source_type_id('UnknownDriverScopeNumeric')) == '?'
}

fn visible_modules(names ...string) map[string]bool {
	mut visible := map[string]bool{}
	visible['builtin'] = true
	for name in names {
		visible[name] = true
	}
	return visible
}

fn test_module_signature_holds_the_interfaces_of_the_visible_modules() {
	scopes := parse_v3_interface_scopes(scope_signature)
	assert flat.TypeTextList{ ids: scopes.names }.names() == ['IError', 'Shape', 'io.Reader',
		'io.Writer', 'log.Logger']
	// `builtin` sees its own interface, and neither those of the modules that it
	// does not import nor the one of the program.
	assert scopes.module_signature(visible_modules()) == 'IError=Error,MessageError,io.Eof,MyErr'
	assert scopes.module_signature(visible_modules('io')) == [
		'IError=Error,MessageError,io.Eof,MyErr',
		'io.Reader=io.BufferedReader,os.File,Feed',
		'io.Writer=os.File',
	].join('\n')
	assert scopes.module_signature(visible_modules('io', 'os', 'log')) == [
		'IError=Error,MessageError,io.Eof,MyErr',
		'io.Reader=io.BufferedReader,os.File,Feed',
		'io.Writer=os.File',
		'log.Logger=log.Log',
	].join('\n')
}

fn test_module_signature_does_not_change_with_the_interfaces_of_the_program() {
	scopes := parse_v3_interface_scopes(scope_signature)
	other := parse_v3_interface_scopes(scope_signature.replace('Shape=Circle,Square', 'Shape=Circle,Square,Triangle') +
		'\nPlugin=Circle\n#module Plugin=main\n#module Triangle=main')
	for visible in [visible_modules(), visible_modules('io'), visible_modules('io', 'os', 'log')] {
		assert scopes.module_signature(visible) == other.module_signature(visible)
	}
}

fn test_module_signature_changes_with_an_implementer_of_a_visible_interface() {
	scopes := parse_v3_interface_scopes(scope_signature)
	other := parse_v3_interface_scopes(scope_signature.replace('io.Writer=os.File', 'io.Writer=os.File,Sink') +
		'\n#module Sink=main')
	assert scopes.module_signature(visible_modules()) == other.module_signature(visible_modules())
	assert scopes.module_signature(visible_modules('io')) != other.module_signature(visible_modules('io'))
}

fn test_builtin_object_signature_does_not_depend_on_error_implementers() {
	signature := scope_signature + '\n#reach MyErr=Shape'
	scopes := parse_v3_interface_scopes(signature)
	other := parse_v3_interface_scopes(signature.replace('IError=Error,MessageError,io.Eof,MyErr',
		'IError=Error,MessageError,io.Eof,OtherErr').replace('Shape=Circle,Square',
		'Shape=Circle,Square,Triangle') + '\n#module OtherErr=main\n#reach OtherErr=Shape')
	assert scopes.object_signature(visible_modules(), true) == '#builtin IError=Error=1938660593,MessageError=71273906'
	assert scopes.object_signature(visible_modules(), true) == other.object_signature(visible_modules(), true)
	// Imported module objects can inspect error payloads and retain their scope.
	assert scopes.module_signature(visible_modules()) != other.module_signature(visible_modules())
	// Other visible interfaces still affect the bundle's generated helpers.
	changed_reader := parse_v3_interface_scopes(signature.replace('io.Reader=io.BufferedReader,os.File,Feed',
		'io.Reader=io.BufferedReader,os.File,Feed,OtherReader'))
	assert scopes.object_signature(visible_modules('io'), true) != changed_reader.object_signature(visible_modules('io'), true)
	// A project module named `hash` is not the builtin bundle.
	state := V3ModuleCacheState{}
	assert v3_cached_object_alias_signature('', scopes, state, ['hash'], []) != v3_cached_object_alias_signature('', other, state, [
		'hash',
	], [])
}

fn test_builtin_object_signature_retains_error_dispatch_collisions() {
	// These names have the same dispatch hashes as Error, MessageError and None__.
	for builtin_name, colliding_name in {
		'Error':        'ABuecGy'
		'MessageError': 'A8n7fFM'
		'None__':       'AH8ogMV'
	} {
		builtin_id := flat.source_type_id(builtin_name)
		collision_id := flat.source_type_id(colliding_name)
		ids := types.stable_interface_type_ids([collision_id, builtin_id])
		assert ids[builtin_id] != types.stable_interface_type_ids([builtin_id])[builtin_id]
		original := 'IError=${builtin_name}\n#module ${builtin_name}=builtin\n#module IError=builtin'
		scopes := parse_v3_interface_scopes(original)
		changed := parse_v3_interface_scopes(original.replace('IError=${builtin_name}',
			'IError=${colliding_name},${builtin_name}') + '\n#module ${colliding_name}=main')
		assert scopes.object_signature(visible_modules(), true) != changed.object_signature(visible_modules(), true)
		assert changed.object_signature(visible_modules(), true) == changed.module_signature(visible_modules())
	}
	unknown := parse_v3_interface_scopes('IError=Mystery\n#module IError=builtin')
	assert unknown.object_signature(visible_modules(), true) == 'IError=Mystery'
}

// An implementer that the module cannot name brings the interfaces among its fields
// with it: the code that tells the implementers of `io.Reader` apart, to compare or
// to print them, handles the `Shape` inside a `Feed` as well.
fn test_module_signature_follows_the_fields_of_implementers_from_outside() {
	signature := scope_signature + '\n#reach Feed=Shape\n#reach io.BufferedReader=io.Reader\n#reach os.File=log.Logger'
	scopes := parse_v3_interface_scopes(signature)
	assert flat.TypeTextList{ ids: scopes.reach[flat.source_type_id('Feed')] }.names() == ['Shape']
	// `os.File` is not visible from `io`, so its `log.Logger` counts too.
	assert scopes.module_signature(visible_modules('io')) == [
		'IError=Error,MessageError,io.Eof,MyErr',
		'Shape=Circle,Square',
		'io.Reader=io.BufferedReader,os.File,Feed',
		'io.Writer=os.File',
		'log.Logger=log.Log',
	].join('\n')
	// From a module that imports `os`, the fields of `os.File` have types that the
	// module sees anyway; `log` is not among its imports here.
	assert scopes.module_signature(visible_modules('io', 'os')) == [
		'IError=Error,MessageError,io.Eof,MyErr',
		'Shape=Circle,Square',
		'io.Reader=io.BufferedReader,os.File,Feed',
		'io.Writer=os.File',
	].join('\n')
	// `builtin` reaches none of this: no implementer of `IError` holds an interface.
	assert scopes.module_signature(visible_modules()) == 'IError=Error,MessageError,io.Eof,MyErr'
}

fn test_module_signature_adds_an_interface_that_implements_a_visible_one() {
	signature := [
		'IError=Error',
		'Stream=Feed',
		'io.Reader=os.File,Stream',
		'#module Error=builtin',
		'#module Feed=main',
		'#module IError=builtin',
		'#module Stream=main',
	].join('\n')
	scopes := parse_v3_interface_scopes(signature)
	assert scopes.module_signature(visible_modules('io')) == [
		'IError=Error',
		'Stream=Feed',
		'io.Reader=os.File,Stream',
	].join('\n')
}

fn test_module_signature_keeps_every_list_when_a_fact_is_missing() {
	// Nothing says which module declares `Mystery`: every module may see it.
	unknown_owner := parse_v3_interface_scopes('IError=Error\nMystery=Thing\n#module Error=builtin\n#module IError=builtin')
	assert unknown_owner.module_signature(visible_modules()) == 'IError=Error\nMystery=Thing'
	// An implementer reaches an interface that has no list.
	signature := 'IError=Error,MyErr\nShape=Circle\n#module Circle=main\n#module Error=builtin\n#module IError=builtin\n#module MyErr=main\n#module Shape=main\n#reach MyErr=Missing'
	unknown_reach := parse_v3_interface_scopes(signature)
	assert unknown_reach.module_signature(visible_modules()) == signature
}

fn test_interface_scopes_split_generic_names_at_the_right_commas() {
	assert flat.TypeTextList{ ids: v3_split_type_names('a,b[c, d],e[f[g,h]],i') }.names() == [
		'a',
		'b[c, d]',
		'e[f[g,h]]',
		'i',
	]
	assert v3_split_type_names('') == []u32{}
	assert flat.source_type_name(v3_interface_line_name('Box[map[string]int]=Crate')) == 'Box[map[string]int]'
	assert flat.source_type_name(v3_interface_line_name('#module Box=main')) == '#module Box'
	scopes := parse_v3_interface_scopes('lists.Seq[K, V]=lists.Pair[K, V],Mine[int, string]\n#module Mine[int, string]=main\n#reach Mine[int, string]=lists.Seq[K, V]')
	assert flat.TypeTextList{ ids: scopes.names }.names() == ['lists.Seq[K, V]']
	assert scopes.modules[flat.source_type_id('Mine[int, string]')] == 'main'
	assert scopes.declaring_module(flat.source_type_id('lists.Seq[K, V]')) == 'lists'
	assert scopes.module_signature(visible_modules('lists')) == 'lists.Seq[K, V]=lists.Pair[K, V],Mine[int, string]'
	assert scopes.module_signature(visible_modules()) == ''
}

// The object itself is named by the C generated for the module, whatever program
// that C was generated for.
fn test_cached_object_content_signature_depends_on_the_generated_c_only() {
	base := v3_cached_object_compile_signature(V3CachedObjectCompiler{}, 'c11', '', '', '', []string{},
		false, '')
	assert v3_cached_object_content_signature(base, 'aa') != v3_cached_object_content_signature(base,
		'ab')
	prod := v3_cached_object_compile_signature(V3CachedObjectCompiler{}, 'c11', '-O2', '', '',
		[]string{}, false, '')
	assert v3_cached_object_content_signature(base, 'aa') != v3_cached_object_content_signature(prod,
		'aa')
}

fn test_cached_module_objects_keep_implicit_runtimes_and_their_dependencies() {
	mut a := flat.FlatAst.new()
	tc := types.TypeChecker.new(&a)
	state := V3ModuleCacheState{
		module_sources:      {
			'builtin':         [@FILE]
			'builtin.closure': [@FILE]
			'sync':            [@FILE]
			'v.embed_file':    [@FILE]
			'os':              [@FILE]
			'support':         [@FILE]
			'unused':          [@FILE]
		}
		bundle_source_paths: {
			a.real_source_path(@FILE): true
		}
		module_dependencies: {
			'builtin.closure': ['support']
		}
	}
	objects := {
		'builtin':         'builtin.o'
		'builtin.closure': 'closure.o'
		'sync':            'sync.o'
		'v.embed_file':    'embed.o'
		'os':              'os.o'
		'support':         'support.o'
		'unused':          'unused.o'
	}
	// Only os is called by the program. Its cached object can also refer to runtime
	// helpers from functions that are absent from the program's used-function set.
	selected := cache_used_object_paths(objects, &map[string]bool{}, 'os__getwd();', tc,
		&state)
	assert selected == ['builtin.o', 'closure.o', 'os.o', 'support.o', 'sync.o', 'embed.o']
}

fn test_cached_program_prefix_keeps_only_its_reachable_wrappers() ! {
	root := os.join_path(os.vtmp_dir(), 'cached_program_wrappers_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	mut state := V3ModuleCacheState{
		manager:      modulecache.Manager{
			dir:     root
			enabled: true
		}
		bundle_valid: true
	}
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	used := map[string]bool{}
	generated := 'int main_target(int value);
int specialization_target(int value);
int support_target(int value);
int prefix_target(int value);
int imported_target(int value);
/* V3CACHE_PROGRAM_WRAPPERS */
static int main_adapter(int value) { return main_target(value); }
static int specialization_adapter(int value) { return specialization_target(value); }
static int support_adapter(int value) { return support_target(value); }
static int prefix_adapter(int value) { return prefix_target(value); }
static int imported_adapter(int value) { return imported_target(value); }
typedef void (*__v3_callback_identity_fn)(void);
static __v3_callback_identity_fn __v3_callback_identity(__v3_callback_identity_fn __v3_identity_candidate) {
	if (__v3_identity_candidate == (__v3_callback_identity_fn)main_adapter) { return (__v3_callback_identity_fn)main_target; }
	if (__v3_identity_candidate == (__v3_callback_identity_fn)imported_adapter) { return (__v3_callback_identity_fn)imported_target; }
	return __v3_identity_candidate;
}
/* V3CACHE_PROGRAM_WRAPPERS_END */
static int (*prefix_callback)(int) = prefix_adapter;
static int prefix_helper(int value) { return prefix_callback(value); }
/* V3CACHE_BODY_BEGIN */
/* V3CACHE_MODULE __v3_program_specializations */
int specialization(void) { return specialization_adapter(2); }
/* V3CACHE_MODULE __v3_program_support */
int support(void) { return support_adapter(3); }
/* V3CACHE_MODULE main */
int main(void) {
	__v3_callback_identity((__v3_callback_identity_fn)main_adapter);
	return main_adapter(1) + specialization() + support() + prefix_helper(4);
}
/* V3CACHE_MODULE imported */
int imported(void) { return imported_adapter(5); }
/* V3CACHE_BODY_END */
'
	prepared := prepare_v3_module_cache(generated, &used, &used, &tc, '-std=gnu11', '',
		'', '', []string{}, false, '', 'wrappers', unsafe { nil }, mut state)!
	// The executable, saved prefix and declaration plans must agree. A cached
	// module owns imported_adapter; no program unit may retain its stale target.
	for source in [prepared.main_source, prepared.program_prefix_source, prepared.program_declarations,
		prepared.tcc_program_declarations, prepared.tcc_main_source] {
		assert !source.contains('imported_adapter'), source
		for name in ['main_adapter', 'specialization_adapter', 'support_adapter', 'prefix_adapter'] {
			assert source.contains('static int ${name}(int value)'), source
		}
		assert source.contains('static int (*prefix_callback)(int) = prefix_adapter;'), source
		assert source.contains('static int prefix_helper(int value)'), source
		assert source.contains('(__v3_callback_identity_fn)main_adapter) { return'), source
		assert source.contains('\treturn __v3_identity_candidate;'), source
	}
}

const shared_object_probe_dir = os.join_path(os.vtmp_dir(),
	'shared_object_probe_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(shared_object_probe_dir) or {}
}

fn test_shared_compiler_identity_survives_different_v_build_hashes() ! {
	cc := os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'shared_compiler_identity_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'identity.v')
	os.write_file(source, 'import os\nimport v.modulecache\nfn main() { println(modulecache.file_metadata_signature(os.args[1])) }\n')!
	mut identities := []string{}
	for build_hash in ['object_pool_old_build', 'object_pool_new_build'] {
		mut environment := os.environ()
		environment['V_MACOS_V3_VCURRENT_HASH'] = build_hash
		environment['V_MACOS_V3_VHASH'] = build_hash
		environment['VEXE'] = @VEXE
		helper := os.join_path(root, build_hash)
		mut process := os.new_process(@VEXE)
		process.set_environment(environment)
		process.set_args(['-nocache', '-gc', 'none', '-o', helper, source])
		process.set_redirect_stdio()
		process.wait()
		output := process.stdout_slurp() + process.stderr_slurp()
		code := process.code
		process.close()
		assert code == 0, output
		result := os.exec([helper, cc])
		assert result.exit_code == 0, result.output
		metadata := result.output.trim_space()
		assert metadata.starts_with(build_hash + ':'), metadata
		identities << v3_shared_file_metadata_identity(metadata)
	}
	assert identities[0] == identities[1], identities.str()
}

fn test_shared_file_identity_checks_contents_without_metadata() ! {
	root := os.join_path(os.vtmp_dir(), 'shared_compiler_no_metadata_${os.getpid()}')
	os.mkdir_all(root)!
	file := os.join_path(root, 'compiler')
	previous := os.getenv_opt('V3_TEST_NO_FILE_METADATA')
	defer {
		if value := previous {
			os.setenv('V3_TEST_NO_FILE_METADATA', value, true)
		} else {
			os.unsetenv('V3_TEST_NO_FILE_METADATA')
		}
		os.rmdir_all(root) or {}
	}
	os.setenv('V3_TEST_NO_FILE_METADATA', file, true)
	os.write_file(file, 'old compiler')!
	before := v3_shared_file_identity(file)
	os.write_file(file, 'new compiler')!
	assert before != v3_shared_file_identity(file)
}

fn test_module_objects_are_reused_across_compiler_configurations() ! {
	cc := os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'shared_module_objects_${os.getpid()}')
	for name in ['old_compiler', 'new_compiler'] { os.mkdir_all(os.join_path(root, name))! }
	defer { os.rmdir_all(root) or {} }
	old := modulecache.Entry{
		object:   os.join_path(root, 'old_compiler', 'sample.o')
		c_source: os.join_path(root, 'old_compiler', 'sample.c')
	}
	updated := modulecache.Entry{
		object:   os.join_path(root, 'new_compiler', 'sample.o')
		c_source: os.join_path(root, 'new_compiler', 'sample.c')
	}
	compiler := V3CachedObjectCompiler{ path: cc }
	state := V3ModuleCacheState{ silent: true }
	source := '#ifndef VALUE\n#define VALUE 42\n#endif\nint shared_value(void) { return VALUE; }\n'
	assert compile_v3_cached_object(compiler, old, source, '', '', '', '', [], false, {
		os.join_path(root, 'old_compiler', 'sample.vh'): 'same interface'
	}, &state, 'sample')!
	assert !compile_v3_cached_object(compiler, updated, source, '', '', '', '', [], false, {
		os.join_path(root, 'new_compiler', 'sample.vh'): 'same interface'
	}, &state, 'sample')!
	assert os.read_file(old.object)! == os.read_file(updated.object)!
	assert_shared_object_value(cc, root, updated.object, 42)!
	// Identical C with different macro flags must be compiled separately.
	assert compile_v3_cached_object(compiler, updated, source, '', '', '', '', ['-DVALUE=17'], false, {}, &state, 'sample')!
	assert_shared_object_value(cc, root, updated.object, 17)!
	// The objects were hard links of one file; the other configuration keeps its object.
	assert_shared_object_value(cc, root, old.object, 42)!
	// Updated generated code also gets a new object.
	assert compile_v3_cached_object(compiler, updated, 'int shared_value(void) { return 23; }\n', '', '', '', '', [], false, {}, &state, 'sample')!
	assert_shared_object_value(cc, root, updated.object, 23)!
}

fn test_shared_module_objects_validate_native_inputs_and_corruption() ! {
	cc := os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'shared_module_native_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'configuration'))!
	defer { os.rmdir_all(root) or {} }
	// A native header's extension does not make it a generated V interface.
	header := os.join_path(root, 'native.vh')
	os.write_file(header, '#define NATIVE_VALUE 42\n')!
	entry := modulecache.Entry{
		object:   os.join_path(root, 'configuration', 'sample.o')
		c_source: os.join_path(root, 'configuration', 'sample.c')
	}
	compiler := V3CachedObjectCompiler{ path: cc }
	state := V3ModuleCacheState{ silent: true }
	source := '#include "${header}"\nint shared_value(void) { return NATIVE_VALUE; }\n'
	mut dependencies := {
		header: modulecache.file_signature(header)
	}
	assert compile_v3_cached_object(compiler, entry, source, '', '', '', '', [], false, dependencies, &state, 'sample')!
	assert !compile_v3_cached_object(compiler, entry, source, '', '', '', '', [], false, dependencies, &state, 'sample')!
	os.write_file(header, '#define NATIVE_VALUE 17\n')!
	dependencies[header] = modulecache.file_signature(header)
	assert compile_v3_cached_object(compiler, entry, source, '', '', '', '', [], false, dependencies, &state, 'sample')!
	assert_shared_object_value(cc, root, entry.object, 17)!
	pooled := v3_shared_module_object(entry, compiler, v3_cached_c_unit_source(source, false), v3_cached_object_compile_signature(compiler, '', '', '', '', [], false, ''), dependencies)
	os.write_file(pooled.object, 'broken object')!
	assert compile_v3_cached_object(compiler, entry, source, '', '', '', '', [], false, dependencies, &state, 'sample')!
	assert_shared_object_value(cc, root, entry.object, 17)!
	os.write_file(pooled.c_source, 'broken C source')!
	assert compile_v3_cached_object(compiler, entry, source, '', '', '', '', [], false, dependencies, &state, 'sample')!
	assert_shared_object_value(cc, root, entry.object, 17)!
}

fn test_shared_module_objects_ignore_unused_build_hash_literals() ! {
	cc := os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'shared_module_literals_${os.getpid()}')
	for name in ['old_compiler', 'new_compiler'] { os.mkdir_all(os.join_path(root, name))! }
	defer { os.rmdir_all(root) or {} }
	old := modulecache.Entry{
		object:   os.join_path(root, 'old_compiler', 'sample.o')
		c_source: os.join_path(root, 'old_compiler', 'sample.c')
	}
	updated := modulecache.Entry{
		object:   os.join_path(root, 'new_compiler', 'sample.o')
		c_source: os.join_path(root, 'new_compiler', 'sample.c')
	}
	compiler := V3CachedObjectCompiler{ path: cc }
	state := V3ModuleCacheState{ silent: true }
	prefix := 'typedef struct { const char *str; int len; int is_lit; } string;\n'
	old_literal := 'static const string _v3_lit_old = { "old hash", 8, 1 };\n'
	new_literal := 'static const string _v3_lit_new = { "new hash", 8, 1 };\n'
	body := 'int shared_value(void) { return 42; }\n'
	assert compile_v3_cached_object(compiler, old, prefix + old_literal + body, '', '', '', '', [], false, {}, &state, 'sample')!
	assert !compile_v3_cached_object(compiler, updated, prefix + new_literal + body, '', '', '', '', [], false, {}, &state, 'sample')!
	assert os.read_file(old.c_source)! == os.read_file(updated.c_source)!
	assert_shared_object_value(cc, root, updated.object, 42)!
	// A module that actually returns the build hash must retain the new literal.
	assert compile_v3_cached_object(compiler, updated, prefix + new_literal + 'int shared_value(void) { return _v3_lit_new.str[0]; }\n', '', '', '', '', [], false, {}, &state, 'sample')!
	assert_shared_object_value(cc, root, updated.object, int(`n`))!
	assert compile_v3_cached_object(compiler, updated, prefix + old_literal + 'int shared_value(void) { return _v3_lit_old.str[0]; }\n', '', '', '', '', [], false, {}, &state, 'sample')!
	assert_shared_object_value(cc, root, updated.object, int(`o`))!
}

fn shared_object_probe(cc string) !string {
	object := os.join_path(shared_object_probe_dir, 'probe.o')
	if os.is_file(object) {
		return object
	}
	os.mkdir_all(shared_object_probe_dir)!
	source := os.join_path(shared_object_probe_dir, 'probe.c')
	os.write_file(source, '#include <stdio.h>\nint shared_value(void);\nint main(void) { printf("%d\\n", shared_value()); return 0; }\n')!
	build := cmdexec.run(cc, ['-c', source, '-o', object])
	assert build.exit_code == 0, build.output
	return object
}

fn assert_shared_object_value(cc string, root string, object string, expected int) ! {
	probe := shared_object_probe(cc)!
	program := os.join_path(root, 'program')
	build := cmdexec.run(cc, [probe, object, '-o', program])
	assert build.exit_code == 0, build.output
	run := os.exec([program])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == expected.str(), run.output
}

// The bundled TinyCC answers `--version` the same while its file is unchanged, so
// the answer is recorded; the compiler identity is the one that asking gives.
fn test_bundled_tinycc_version_is_recorded_with_its_identity() {
	tcc := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	if !os.is_executable(tcc) {
		return
	}
	path := os.real_path(tcc)
	asked := cmdexec.run(path, ['--version'])
	if asked.exit_code != 0 {
		return
	}
	first := v3_c_compiler_version(path, @VEXEROOT)
	second := v3_c_compiler_version(path, @VEXEROOT)
	assert first.exit_code == 0 && second.exit_code == 0
	assert first.output == asked.output
	assert second.output == asked.output
	marker := v3_tcc_probe_marker('version', path, ['--version'], @VEXEROOT)
	if marker.len > 0 {
		assert os.read_file(marker) or { '' } == '0\n${asked.output}'
	}
}

fn test_cache_file_placement_replaces_files_and_reports_failures() ! {
	root := os.join_path(os.vtmp_dir(), 'cache_file_placement_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	destination := os.join_path(root, 'sample.o')
	os.write_file(destination, 'old object')!
	link := os.join_path(root, 'shared.o')
	os.link(destination, link)!
	temporary := os.join_path(root, 'sample.o.tmp')
	os.write_file(temporary, 'new object')!
	v3_place_cache_file(temporary, destination)!
	assert os.read_file(destination)! == 'new object'
	assert !os.exists(temporary)
	// The destination gets another file: a hard link of the old one keeps its contents.
	assert os.read_file(link)! == 'old object'
	// A move that fails does not leave another file in place as if it were the new one.
	mut failed := false
	v3_place_cache_file(os.join_path(root, 'missing.o'), destination) or { failed = true }
	assert failed
}
