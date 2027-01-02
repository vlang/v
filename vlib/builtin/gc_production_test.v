// vtest build: linux || macos
import os
import v.cmdexec

const production_gc_dir = os.join_path(os.vtmp_dir(), 'gc_production_${os.getpid()}')
const production_gc_probe = os.join_path(production_gc_dir, 'gc_probe')
// CI runs s390x and riscv64 under QEMU, where each `-prod` build with GCC takes many minutes.
// There, only the shared probe is built, and each fork probe runs once.
const production_gc_emulated = $if s390x || rv64 { true } $else { false }
const production_gc_fork_runs = if production_gc_emulated { 1 } else { 5 }

// A probe takes seconds. One that hangs is reported by its name after this time, instead of
// keeping the whole test busy until the limit of the test runner, which is an hour under QEMU.
const production_gc_probe_timeout_ms = if production_gc_emulated { 600_000 } else { 180_000 }

fn run_production_gc_probe(program string, args ...string) os.Result {
	result := cmdexec.run_with_timeout(program, args, production_gc_probe_timeout_ms)
	return os.Result{
		exit_code: result.exit_code
		output:    '${os.file_name(program)} ${args}: ${result.output}'
	}
}

fn build_production_gc_probe(program string, extra_flags []string) {
	fixture := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'testdata', 'gc_production')
	// Keep the nested production builds in a cache separate from the test runner's.
	build := os.exec(['env', 'V3CACHE=${production_gc_dir}', @VEXE, '-prod', '-cc', 'cc', '-gc',
		'boehm', '-d', 'use_bundled_libgc', ...extra_flags, '-o', program, fixture])
	assert build.exit_code == 0, build.output
}

fn testsuite_begin() {
	// Each probe starts a fresh collector in its own process.
	os.mkdir_all(production_gc_dir) or { panic(err) }
	build_production_gc_probe(production_gc_probe, [])
}

fn testsuite_end() {
	os.rmdir_all(production_gc_dir) or {}
}

fn test_deferred_initial_collection() {
	result := run_production_gc_probe(production_gc_probe, 'first-collection')
	assert result.exit_code == 0, result.output
}

// The bundled `gc.c` amalgamation only has `HANDLE_FORK` through the `-DHANDLE_FORK=1` flag in
// builtin_d_gcboehm.c.v. Without it, a child forked from a program with other threads aborts in
// its first collection (`pthread_kill failed at suspend`).
fn test_forked_child_of_a_multi_threaded_program_can_collect() {
	for run in 0 .. production_gc_fork_runs {
		result := run_production_gc_probe(production_gc_probe, 'fork')
		assert result.exit_code == 0, 'run ${run}: exit code ${result.exit_code}\n${result.output}'
		assert result.output.contains('child ok'), result.output
	}
}

fn test_production_bundled_gc_returns_free_pages() {
	result := run_production_gc_probe(production_gc_probe, 'unmap')
	assert result.exit_code == 0, result.output
}

// A production build may retain live pointers in misaligned stack slots (#30995).
fn test_production_bundled_gc_scans_misaligned_stack_slots() {
	result := run_production_gc_probe(production_gc_probe, 'misaligned-stack')
	assert result.exit_code == 0, result.output
}

// The bundled `gc.c` amalgamation only has `PARALLEL_MARK` through the `-DPARALLEL_MARK=1`
// flag that `-d gc_parallel_mark` adds in builtin_d_gcboehm.c.v, on Linux and macOS.
fn test_production_bundled_gc_parallel_mark_opt_in() {
	result := run_production_gc_probe(production_gc_probe, 'parallel-mark')
	assert result.exit_code == 0, result.output
	if production_gc_emulated {
		return
	}

	parallel_probe := os.join_path(production_gc_dir, 'gc_parallel_probe')
	build_production_gc_probe(parallel_probe, ['-d', 'gc_parallel_mark'])
	parallel_result := run_production_gc_probe(parallel_probe, 'parallel-mark')
	assert parallel_result.exit_code == 0, parallel_result.output
}

// A C library may fork on a thread it created itself, which the collector never registered
// (libdbus autolaunching the session bus on a libmpv thread). The fork handler then has no
// thread table entry for the forking thread; the child must still reach its exec or _exit.
fn test_fork_from_a_thread_the_collector_does_not_know() {
	if production_gc_emulated {
		return
	}
	test_dir := os.join_path(os.vtmp_dir(), 'gc_fork_unregistered_${os.getpid()}')
	os.mkdir_all(test_dir)!
	defer {
		os.rmdir_all(test_dir) or {}
	}
	program := os.join_path(test_dir, 'fork_unregistered')
	fixture := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'testdata',
		'gc_fork_unregistered_thread.c.v')
	build := os.exec([@VEXE, '-prod', '-cc', 'cc', '-gc', 'boehm', '-d', 'use_bundled_libgc', '-o',
		program, fixture])
	assert build.exit_code == 0, build.output
	for run in 0 .. 5 {
		result := run_production_gc_probe(program)
		assert result.exit_code == 0, 'run ${run}: exit code ${result.exit_code}\n${result.output}'
		assert result.output.contains('child ok'), result.output
	}
}

// HANDLE_FORK is only passed with GC threads. On macOS it would otherwise make a collector
// without threads refuse incremental mode, and print a `GC Warning` at startup.
fn test_incremental_mode_without_gc_threads() {
	$if !macos {
		return
	}
	test_dir := os.join_path(os.vtmp_dir(), 'gc_incremental_no_threads_${os.getpid()}')
	os.mkdir_all(test_dir)!
	defer {
		os.rmdir_all(test_dir) or {}
	}
	program := os.join_path(test_dir, 'incremental_no_threads')
	fixture := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'testdata',
		'gc_incremental_no_threads.c.v')
	// `-prod` with cc compiles the bundled `gc.c`. (`-d use_bundled_libgc` without `-prod` does
	// not link with `-d no_gc_threads`: V's helpers still call GC_pthread_create.)
	build := os.exec([@VEXE, '-prod', '-cc', 'cc', '-gc', 'boehm_incr', '-d', 'no_gc_threads',
		'-o', program, fixture])
	assert build.exit_code == 0, build.output
	result := run_production_gc_probe(program)
	assert result.exit_code == 0, result.output
	assert result.output.contains('incremental=1'), result.output
	assert !result.output.contains('GC Warning'), result.output
}
