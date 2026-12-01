module main

import os

// Use a deferred queue so this test exercises the wrapper ABI without requiring
// Photon to be installed in CI.
const photon_stub = '
#include <stdlib.h>
typedef void* (*start_fn)(void*);
static struct { start_fn start; void* arg; } queued[32];
static int head;
static int tail;

int photon_init_default(void) { return 0; }
void photon_set_log_output_null(void) {}
void photon_thread_create(start_fn start, void* arg) {
	if (tail >= 32) abort();
	queued[tail].start = start;
	queued[tail++].arg = arg;
}
void photon_sleep_ms(int ms) {
	(void)ms;
	while (head < tail) {
		int i = head++;
		queued[i].start(queued[i].arg);
	}
}
'

const coroutine_program = '
import coroutines as co
import time

struct Job {
	done chan int
}

fn (j Job) send(value int) {
	j.done <- value
}

fn start_nested(done chan int) {
	go Job{done: done}.send(42)
}

fn no_args() {
	println("ran no-arg coroutine")
}

fn thread_id() u64 {
	return v_gettid()
}

fn send_native_id(done chan u64) {
	done <- thread_id()
}

fn native_go(done chan u64) {
	go send_native_id(done)
}

fn main() {
	owner := thread_id()
	done := chan int{cap: 2}
	go no_args()
	go start_nested(done)
	_ = go Job{done: done}.send(7)
	assert done.len == 0
	co.sleep(time.millisecond)
	assert done.len == 2
	assert <-done == 7
	assert <-done == 42

	joinable := go thread_id()
	assert joinable.wait() != owner
	native_done := chan u64{cap: 1}
	parent := spawn native_go(native_done)
	parent.wait()
	assert <-native_done != owner
}
'

const coroutine_recover_program = '
import coroutines as co
import time

fn worker() {
	panic("detached worker panic")
}

fn main() {
	defer {
		if msg := recover() {
			println("scheduler recovered: " + msg)
		}
	}
	go worker()
	co.sleep(0)
	time.sleep(5 * time.second)
}
'

const coroutine_arena_program = '
import arena
import coroutines as co
import time

fn worker(seen chan bool) {
	seen <- arena.active()
}

fn main() {
	seen := chan bool{cap: 1}
	mut scope := arena.new()
	scope.push()
	go worker(seen)
	co.sleep(0)
	select {
		worker_inherited_arena := <-seen {
			assert !worker_inherited_arena
		}
		5 * time.second {
			panic("detached worker did not run")
		}
	}
	scope.pop()
	scope.free()
}
'

fn test_detached_go_uses_photon_when_thread_local_state_allows_it() ! {
	$if macos || linux {
		dir := os.join_path(os.vtmp_dir(), 'photon_coroutines_${os.getpid()}')
		os.mkdir_all(dir)!
		defer { os.rmdir_all(dir) or {} }
		library_source := os.join_path(dir, 'photon.c')
		library := os.join_path(dir, 'photon.so')
		program := os.join_path(dir, 'main.v')
		os.write_file(library_source, photon_stub)!
		os.write_file(program, coroutine_program)!
		built := os.exec(['cc', '-shared', '-fPIC', '-o', library, library_source])
		assert built.exit_code == 0, built.output
		run := os.exec(['env', 'V_PHOTON_LIBRARY=${library}', @VEXE, '-cc', 'cc', '-use-coroutines',
			'run', program])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'ran no-arg coroutine', run.output

		os.write_file(program, coroutine_recover_program)!
		panic_run := os.exec(['env', 'V_PHOTON_LIBRARY=${library}', @VEXE, '-cc', 'cc',
			'-use-coroutines', 'run', program])
		assert panic_run.exit_code != 0, panic_run.output
		assert panic_run.output.contains('V panic: detached worker panic'), panic_run.output
		assert !panic_run.output.contains('scheduler recovered'), panic_run.output

		os.write_file(program, coroutine_arena_program)!
		arena_run := os.exec(['env', 'V_PHOTON_LIBRARY=${library}', @VEXE, '-cc', 'cc',
			'-use-coroutines', 'run', program])
		assert arena_run.exit_code == 0, arena_run.output
	}
}

fn test_use_coroutines_loads_its_runtime_without_an_explicit_import() ! {
	$if macos || linux {
		dir := os.join_path(os.vtmp_dir(), 'photon_codegen_${os.getpid()}')
		os.mkdir_all(dir)!
		defer { os.rmdir_all(dir) or {} }
		program := os.join_path(dir, 'main.v')
		generated := os.join_path(dir, 'main.c')
		os.write_file(program, 'fn work() {}\nfn main() { go work(); spawn work() }\n')!
		built := os.exec([@VEXE, '-use-coroutines', '-o', generated, program])
		assert built.exit_code == 0, built.output
		code := os.read_file(generated)!
		assert code.contains('coroutines__init();')
		assert code.contains('__v_coroutine_spawn(work_thread_wrapper_detached, (void*)(NULL), NULL)')
		assert code.contains('__v_thread_spawn_detached(work_thread_wrapper_detached, (void*)(NULL), NULL)')

		prealloc := os.exec([@VEXE, '-use-coroutines', '-prealloc', '-o', generated, program])
		assert prealloc.exit_code == 0, prealloc.output
		prealloc_code := os.read_file(generated)!
		assert !prealloc_code.contains('__v_coroutine_spawn(')
		assert prealloc_code.contains('__v_thread_spawn_detached(work_thread_wrapper_detached, (void*)(NULL), NULL)')
	}
}
