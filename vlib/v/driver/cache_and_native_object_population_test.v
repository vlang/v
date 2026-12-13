module driver

import os
import time
import v.cmdexec
import v.modulecache
import v.pref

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
			for _ in 0 .. 3000 {
				if os.exists(os.join_path(dir, 'release')) {
					break
				}
				time.sleep(10 * time.millisecond)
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
	for _ in 0 .. 500 {
		if holder.is_pending(.stdout) {
			output += holder.stdout_read()
		}
		if output.contains('locked') || !holder.is_alive() {
			break
		}
		time.sleep(10 * time.millisecond)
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
	for _ in 0 .. 300 {
		if !child.is_alive() {
			break
		}
		time.sleep(10 * time.millisecond)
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
	for _ in 0 .. 1000 {
		if os.is_file(os.join_path(root, 'start')) {
			ready = true
			break
		}
		time.sleep(10 * time.millisecond)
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
	for _ in 0 .. 1000 {
		if [0, 1, 2].all(os.is_file(os.join_path(root, 'ready_${it}'))) {
			ready = true
			break
		}
		time.sleep(10 * time.millisecond)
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
