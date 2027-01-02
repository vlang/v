module workers

import os
import time

fn test_pool_size_limit_is_process_local_and_only_lowers_future_pool_sizes() {
	legacy_env_name := 'V3_INTERNAL_POOL_SIZE_LIMIT'
	old_value := os.getenv_opt(legacy_env_name)
	old_limit := v_pool_size_limit
	defer {
		v_pool_size_limit = old_limit
		if value := old_value {
			os.setenv(legacy_env_name, value, true)
		} else {
			os.unsetenv(legacy_env_name)
		}
	}
	os.setenv(legacy_env_name, 'caller-value', true)
	limit_pool_size(2)
	limit_pool_size(4)
	assert os.getenv(legacy_env_name) == 'caller-value'
	mut pool := new(5)
	assert pool.stats().launch_attempts == 2
	pool.close()
}

struct PoolTestArg {
mut:
	value int
	// work absorbs a small spin so a task's measured run time is above the
	// 100 ns resolution of the Windows monotonic clock; otherwise the
	// worker_run_ns/utilization_ppm assertions below can see a zero sample.
	work u64
}

fn pool_test_task(arg voidptr) voidptr {
	$if prealloc {
		scope := unsafe { prealloc_scope_begin() }
		defer {
			unsafe {
				prealloc_scope_end(scope)
			}
		}
	}
	mut a := unsafe { &PoolTestArg(arg) }
	mut acc := u64(0)
	for i in 0 .. 20000 {
		acc = acc * 6364136223846793005 + u64(i)
	}
	a.work = acc
	a.value++
	return unsafe { nil }
}

fn test_pool_preserves_recursive_phase_stack_size() {
	assert compiler_worker_stack_size == 64 * 1024 * 1024
}

fn test_worker_stack_size_env_override_and_clamp() {
	os.unsetenv('V3_WORKER_STACK_MB')
	assert worker_stack_size() == uint(compiler_worker_stack_size)

	os.setenv('V3_WORKER_STACK_MB', '16', true)
	assert worker_stack_size() == uint(16 * 1024 * 1024)

	// Below the floor is clamped up to min_worker_stack_size.
	os.setenv('V3_WORKER_STACK_MB', '1', true)
	assert worker_stack_size() == uint(min_worker_stack_size)

	// Non-numeric / non-positive values fall back to the default.
	os.setenv('V3_WORKER_STACK_MB', 'not-a-number', true)
	assert worker_stack_size() == uint(compiler_worker_stack_size)
	os.setenv('V3_WORKER_STACK_MB', '0', true)
	assert worker_stack_size() == uint(compiler_worker_stack_size)

	// Large values must be clamped before narrowing to uint, never wrapping to
	// a tiny stack (4097 MiB wraps to 1 MiB when truncated to 32 bits).
	os.setenv('V3_WORKER_STACK_MB', '4097', true)
	assert worker_stack_size() == uint(1024 * 1024 * 1024)
	os.setenv('V3_WORKER_STACK_MB', '100000', true)
	assert worker_stack_size() == uint(1024 * 1024 * 1024)

	os.unsetenv('V3_WORKER_STACK_MB')
}

fn test_pool_runs_persistent_batches_and_sync_fallbacks() {
	mut pool := new(2)
	mut args := []&PoolTestArg{cap: 4}
	mut tasks := []Task{cap: 4}
	for idx in 0 .. 4 {
		args << &PoolTestArg{}
		tasks << Task{
			run:        pool_test_task
			arg:        voidptr(args[idx])
			force_sync: idx == 3
		}
	}
	pool.run(tasks)
	pool.run(tasks)
	assert args.map(it.value) == [2, 2, 2, 2]
	assert pool.tasks_run() == 8
	stats := pool.stats()
	assert stats.tasks_run == 8
	assert stats.async_tasks == 6
	assert stats.forced_sync_tasks == 2
	assert stats.fallback_tasks == 0
	assert stats.launch_attempts == 2
	assert stats.launch_failures == 0
	// The waiting caller may run queued tasks itself, so the work can land on
	// either side of the split.
	assert stats.worker_run_ns + stats.caller_run_ns > 0
	pool.close()
	if stats.worker_run_ns > 0 {
		assert pool.stats().utilization_ppm > 0
	}
}

fn test_caller_run_time_is_excluded_from_worker_utilization() {
	mut batch := BatchStats{}
	batch.record_completion(Completion{ queue_wait_ns: 5, run_ns: 7, on_worker: true })
	batch.record_completion(Completion{ queue_wait_ns: 3, run_ns: 60_000_000_000, on_worker: false })
	assert batch.worker_run_ns == 7
	assert batch.caller_run_ns == 60_000_000_000
	assert batch.queue_wait_ns == 8
	// One persistent worker, one second old: a minute of caller-run work must
	// not count as worker utilization.
	mut pool := &Pool{
		launched_thread_count: 1
		started_at_ns:         time.sys_mono_now() - 1_000_000_000
	}
	pool.merge_batch_stats(batch)
	stats := pool.stats()
	assert stats.worker_run_ns == 7
	assert stats.caller_run_ns == 60_000_000_000
	assert stats.utilization_ppm <= 1_000_000
}

fn test_pool_falls_back_for_every_failed_launch_index() {
	old_failure := os.getenv_opt('V3_TEST_PTHREAD_CREATE_FAIL')
	defer {
		if value := old_failure {
			os.setenv('V3_TEST_PTHREAD_CREATE_FAIL', value, true)
		} else {
			os.unsetenv('V3_TEST_PTHREAD_CREATE_FAIL')
		}
	}
	for failure in ['pool:0', 'pool:1', 'pool:2', 'pool:all'] {
		os.setenv('V3_TEST_PTHREAD_CREATE_FAIL', failure, true)
		mut pool := new(3)
		mut args := []&PoolTestArg{cap: 6}
		mut tasks := []Task{cap: 6}
		for _ in 0 .. 6 {
			args << &PoolTestArg{}
			tasks << Task{
				run: pool_test_task
				arg: voidptr(args.last())
			}
		}
		pool.run(tasks)
		assert args.all(it.value == 1), failure
		stats := pool.stats()
		assert stats.launch_attempts == 3
		if failure == 'pool:all' {
			assert stats.launch_failures == 3
			assert stats.fallback_tasks == 6
		} else {
			assert stats.launch_failures == 1
			assert stats.async_tasks == 6
		}
		pool.close()
	}
}

fn test_pool_drains_fast_completions_while_submitting_large_batch() {
	mut pool := new(1)
	mut args := []&PoolTestArg{cap: 256}
	mut tasks := []Task{cap: 256}
	for _ in 0 .. 256 {
		args << &PoolTestArg{}
		tasks << Task{
			run: pool_test_task
			arg: voidptr(args.last())
		}
	}
	assert pool.run(tasks)
	assert args.all(it.value == 1)
	stats := pool.stats()
	assert stats.tasks_run == 256
	assert stats.async_tasks == 256
	pool.close()
}

struct ConcurrentPoolRun {
mut:
	pool &Pool = unsafe { nil }
	args []&PoolTestArg
}

fn concurrent_pool_run_thread(arg voidptr) voidptr {
	mut run := unsafe { &ConcurrentPoolRun(arg) }
	mut tasks := []Task{cap: run.args.len}
	for i, a in run.args {
		tasks << Task{
			run:        pool_test_task
			arg:        voidptr(a)
			force_sync: i == 0
		}
	}
	run.pool.run(tasks)
	return unsafe { nil }
}

fn test_concurrent_batches_account_only_their_own_tasks() {
	// The caller of a batch drains queued tasks while it waits, and may run a
	// task queued by another batch. Every task must still run exactly once and
	// each batch must return only after all of its own tasks finished.
	mut pool := new(3)
	for _ in 0 .. 20 {
		mut first := &ConcurrentPoolRun{
			pool: pool
		}
		mut second := &ConcurrentPoolRun{
			pool: pool
		}
		for _ in 0 .. 40 {
			first.args << &PoolTestArg{}
			second.args << &PoolTestArg{}
		}
		t1 := spawn concurrent_pool_run_thread(voidptr(first))
		t2 := spawn concurrent_pool_run_thread(voidptr(second))
		t1.wait()
		t2.wait()
		for a in first.args {
			assert a.value == 1
		}
		for a in second.args {
			assert a.value == 1
		}
	}
	// Each batch merges its own counters, so concurrent batches lose no updates:
	// 20 rounds of 2 batches, each with 1 caller-run and 39 queued tasks.
	stats := pool.stats()
	assert stats.tasks_run == 20 * 2 * 40
	assert stats.async_tasks == 20 * 2 * 39
	assert stats.forced_sync_tasks == 20 * 2
	assert pool.tasks_run() == 20 * 2 * 40
	pool.close()
}

fn tiny_pool_test_task(arg voidptr) voidptr {
	mut a := unsafe { &PoolTestArg(arg) }
	a.value++
	return unsafe { nil }
}

struct PushOrderArg {
	ran chan bool
}

fn push_order_task(arg voidptr) voidptr {
	a := unsafe { &PushOrderArg(arg) }
	a.ran <- true
	return unsafe { nil }
}

fn test_queued_task_releases_its_batch_only_after_the_completion_push() {
	// Fill the batch channel so the completion push blocks: the task must keep
	// counting as in flight until that push has returned.
	done := chan Completion{cap: 1}
	done <- Completion{}
	mut pushes_in_flight := u32(1)
	arg := &PushOrderArg{
		ran: chan bool{cap: 1}
	}
	worker := spawn run_queued_task(Task{
		run:              push_order_task
		arg:              voidptr(arg)
		done:             done
		pushes_in_flight: &pushes_in_flight
	}, true)
	_ := <-arg.ran
	time.sleep(20 * time.millisecond)
	// The push is still blocked, so the worker must not have touched the count.
	assert pushes_in_flight == 1
	_ := <-done
	wait_for_completion_pushes(&pushes_in_flight)
	worker.wait()
	assert done.len == 1
	assert pushes_in_flight == 0
}

fn batch_scope_begin() voidptr {
	$if prealloc {
		return unsafe { prealloc_scope_begin() }
	} $else {
		return unsafe { nil }
	}
}

fn batch_scope_end(scope voidptr) {
	$if prealloc {
		unsafe { prealloc_scope_end(scope) }
	}
}

fn test_batches_in_disposable_scopes_outlive_their_completion_pushes() {
	// Like the compiler stages, run every batch inside a disposable arena that
	// is released as soon as Pool.run returns. The batch's `done` channel lives
	// in that arena, so a worker still inside its completion push when run
	// returns would touch released memory.
	mut pool := new(4)
	mut args := []&PoolTestArg{cap: 8}
	for _ in 0 .. 8 {
		args << &PoolTestArg{}
	}
	rounds := 3000
	for round in 0 .. rounds {
		scope := batch_scope_begin()
		mut tasks := []Task{cap: args.len}
		for i, a in args {
			tasks << Task{
				run:        tiny_pool_test_task
				arg:        voidptr(a)
				force_sync: i == 0 && round % 2 == 0
			}
		}
		pool.run(tasks)
		batch_scope_end(scope)
	}
	for a in args {
		assert a.value == rounds
	}
	assert pool.tasks_run() == u64(rounds * args.len)
	pool.close()
}

fn open_pool_is_registered(pool &Pool) bool {
	for i in 0 .. v_open_pools_len {
		if v_open_pools[i] == voidptr(pool) {
			return true
		}
	}
	return false
}

fn test_exit_hook_closes_pools_left_open() {
	mut closed := new(1)
	mut left_open := new(1)
	assert open_pool_is_registered(closed)
	assert open_pool_is_registered(left_open)
	closed.close()
	assert !open_pool_is_registered(closed)
	// `exit()` skips deferred Pool.close calls; the exit hook must still join the
	// workers before the arena holding their job channel is freed.
	close_open_pools_at_exit()
	assert left_open.is_closed
	assert left_open.threads.len == 0
	assert !open_pool_is_registered(left_open)
}

struct CurrentWorkerProbe {
mut:
	pool    &Pool = unsafe { nil }
	matches int
}

fn current_worker_probe_task(arg voidptr) voidptr {
	mut probe := unsafe { &CurrentWorkerProbe(arg) }
	// Hold each task long enough that the caller cannot steal the whole batch.
	time.sleep(20 * time.millisecond)
	for worker in probe.pool.threads {
		if worker_thread_is_current(worker) {
			probe.matches++
		}
	}
	return unsafe { nil }
}

// worker_thread_is_current holds on a worker for exactly its own entry, and
// never on the caller.
fn test_worker_thread_is_current_matches_only_the_running_worker() {
	mut pool := new(2)
	defer {
		pool.close()
	}
	mut probes := []&CurrentWorkerProbe{cap: 8}
	mut tasks := []Task{cap: 8}
	for idx in 0 .. 8 {
		probes << &CurrentWorkerProbe{
			pool: pool
		}
		tasks << Task{
			run:        current_worker_probe_task
			arg:        voidptr(probes[idx])
			force_sync: idx == 0
		}
	}
	assert pool.run(tasks)
	for worker in pool.threads {
		assert !worker_thread_is_current(worker)
	}
	// The forced-sync task runs on the caller, which is no worker.
	assert probes[0].matches == 0
	for probe in probes {
		assert probe.matches in [0, 1]
	}
	assert probes.any(it.matches == 1)
}

// A program using the pool must link with the tcc bundled for Windows, whose
// kernel32 import list lacks some newer Win32 functions. A failed tcc build is
// retried with another C compiler, even under `-cc tcc`, so turn the retry off
// to see the failure itself.
fn test_pool_links_with_the_bundled_tcc_on_windows() {
	$if !windows {
		return
	}
	vexe := @VEXE
	if !os.exists(os.join_path(os.dir(vexe), 'thirdparty', 'tcc', 'tcc.exe')) {
		eprintln('skipping: ${vexe} has no bundled tcc')
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'v_workers_tcc_link_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'pool_main.v')
	os.write_file(source, "import v.workers\n\nfn main() {\n\tmut pool := workers.new(1)\n\tpool.close()\n\tprintln('pool closed')\n}\n")!
	exe := os.join_path(dir, 'pool_main.exe')
	build := os.exec([vexe, '-cc', 'tcc', '-no-retry-compilation', '-o', exe, source])
	assert build.exit_code == 0, build.output
	run := os.exec([exe])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'pool closed'
}

fn test_fork_revival_precedes_temporary_phase_storage() {
	$if prealloc {
		mut pool := new(0)
		pool.threads << WorkerThread{}
		register_open_pool(pool)
		note_fork()
		scope := unsafe { prealloc_scope_begin() }
		mut arg := PoolTestArg{}
		tasks := [Task{ run: pool_test_task, arg: voidptr(&arg) }]
		pool.run(tasks)
		assert arg.value == 1
		assert !unsafe { prealloc_scope_owns(scope, pool.jobs) }
		assert !unsafe { prealloc_scope_owns(scope, pool.threads.data) }
		unsafe { prealloc_scope_end(scope) }
		assert !pool.has_current_worker()
		pool.close()
	}
}
