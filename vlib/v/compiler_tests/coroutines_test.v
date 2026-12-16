module main

import os

const coroutine_program = '
import coroutines as co
import goroutines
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

fn delayed(done chan int) {
	co.sleep(5 * time.millisecond)
	done <- 3
}

fn send_native_id(done chan u64) {
	done <- thread_id()
}

fn native_go(done chan u64) {
	go send_native_id(done)
}

fn receive_from_thread(input &goroutines.Chan, done chan int) {
	mut value := 0
	received, ok := goroutines.chan_recv(input, &value, true)
	assert received && ok
	done <- value
}

fn send_to_coroutine(input &goroutines.Chan) {
	value := 99
	assert goroutines.chan_send(input, &value, true)
}

fn main() {
	owner := thread_id()
	done := chan int{cap: 2}
	go no_args()
	go start_nested(done)
	_ = go Job{done: done}.send(7)
	assert done.len == 0
	co.sleep(0)
	co.sleep(0)
	assert done.len == 2
	first := <-done
	second := <-done
	assert first == 7
	assert second == 42

	go delayed(done)
	co.sleep(0)
	assert done.len == 0
	co.sleep(20 * time.millisecond)
	co.sleep(0)
	assert done.len == 1
	delayed_value := <-done
	assert delayed_value == 3

	joinable := go thread_id()
	joined := joinable.wait()
	assert joined != owner
	native_done := chan u64{cap: 1}
	parent := spawn native_go(native_done)
	parent.wait()
	native_id := <-native_done
	assert native_id != owner

	input := goroutines.chan_make(int(sizeof(int)), 0)
	go receive_from_thread(input, done)
	co.sleep(0)
	assert done.len == 0
	worker := spawn send_to_coroutine(input)
	worker.wait()
	co.sleep(0)
	assert done.len == 1
	from_thread := <-done
	assert from_thread == 99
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

const coroutine_lifetime_program = '
import builtin.closure
import coroutines as co

type Callback = fn () int

fn make_callback(value int) Callback {
	return fn [value] () int {
		return value
	}
}

fn worker(done chan Callback, owner u64, value int) {
	assert v_gettid() == owner
	mut lifetime := closure.new_lifetime()
	lifetime.frame(fn [value] () {
		cb := make_callback(value)
		co.sleep(0)
		assert cb() == value
	}) or { panic(err) }
	lifetime.dispose() or { panic(err) }
	done <- make_callback(value)
}

fn main() {
	done := chan Callback{cap: 2}
	go worker(done, v_gettid(), 17)
	go worker(done, v_gettid(), 42)
	mut lifetime := closure.new_lifetime()
	lifetime.frame(fn () {
		cb := make_callback(23)
		co.sleep(0)
		co.sleep(0)
		assert cb() == 23
	}) or { panic(err) }
	lifetime.dispose() or { panic(err) }
	assert done.len == 2
	first := <-done
	second := <-done
	assert first() == 17
	assert second() == 42
}
'

fn test_detached_go_uses_coroutines_when_thread_local_state_allows_it() ! {
	$if macos || linux {
		dir := os.join_path(os.vtmp_dir(), 'native_coroutines_${os.getpid()}')
		os.mkdir_all(dir)!
		defer { os.rmdir_all(dir) or {} }
		program := os.join_path(dir, 'main.v')
		os.write_file(program, coroutine_program)!
		args := [@VEXE, '-cc', 'cc', '-use-coroutines', 'run', program]
		run := os.exec(args)
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'ran no-arg coroutine', run.output

		os.write_file(program, coroutine_recover_program)!
		panic_run := os.exec(args)
		assert panic_run.exit_code != 0, panic_run.output
		assert panic_run.output.contains('V panic: detached worker panic'), panic_run.output
		assert !panic_run.output.contains('scheduler recovered'), panic_run.output

		os.write_file(program, coroutine_arena_program)!
		arena_run := os.exec(args)
		assert arena_run.exit_code == 0, arena_run.output

		os.write_file(program, coroutine_lifetime_program)!
		lifetime_run := os.exec(args)
		assert lifetime_run.exit_code == 0, lifetime_run.output
	}
}

fn test_use_coroutines_loads_its_runtime_without_an_explicit_import() ! {
	$if macos || linux {
		dir := os.join_path(os.vtmp_dir(), 'native_coroutine_codegen_${os.getpid()}')
		os.mkdir_all(dir)!
		defer { os.rmdir_all(dir) or {} }
		program := os.join_path(dir, 'main.v')
		generated := os.join_path(dir, 'main.c')
		os.write_file(program, 'fn work() {}\nfn main() { go work(); spawn work() }\n')!
		built := os.exec([@VEXE, '-use-coroutines', '-o', generated, program])
		assert built.exit_code == 0, built.output
		code := os.read_file(generated)!
		assert code.contains('goroutines__init();')
		assert code.contains('__v_coroutine_try_spawn(')
		assert code.contains('__v_coroutine_spawn(work_thread_wrapper_detached, (void*)(NULL), NULL)')
		assert code.contains('__v_thread_spawn_detached(work_thread_wrapper_detached, (void*)(NULL), NULL)')

		prealloc := os.exec([@VEXE, '-use-coroutines', '-prealloc', '-o', generated, program])
		assert prealloc.exit_code == 0, prealloc.output
		prealloc_code := os.read_file(generated)!
		assert !prealloc_code.contains('__v_coroutine_spawn(')
		assert prealloc_code.contains('__v_thread_spawn_detached(work_thread_wrapper_detached, (void*)(NULL), NULL)')
	}
}
