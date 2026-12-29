module main

import os
import v.tempname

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
	match arguments()[1] {
		"scheduler" { exercise_scheduler() }
		"lifetime" { exercise_lifetime() }
		"sockets" { exercise_sockets() }
		else { panic("unknown coroutine case") }
	}
}

fn exercise_scheduler() {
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

fn exercise_lifetime() {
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

const coroutine_socket_program = '
import coroutines as co
import net
import time

fn server_thread(gate chan bool, ready chan string) {
	mut l := net.listen_tcp(.ip, "127.0.0.1:0") or {
		ready <- "err:" + err.code().str()
		return
	}
	addr := l.addr() or {
		ready <- "err:" + err.code().str()
		return
	}
	ready <- addr.str()
	mut conn := l.accept() or { return }
	_ := <-gate
	conn.write_string("hello-from-server") or { return }
	conn.close() or {}
	l.close() or {}
}

fn ticker(ticks chan int) {
	mut n := 0
	for _ in 0 .. 100000 {
		co.sleep(1 * time.millisecond)
		ticks <- n
		n++
	}
}

fn reader(conn &net.TcpConn, started chan bool, done chan string) {
	started <- true
	mut buf := []u8{len: 64}
	n := conn.read(mut buf) or {
		done <- "err:" + err.code().str()
		return
	}
	done <- buf[..n].bytestr()
}

fn timeout_reader(conn &net.TcpConn, started chan bool, done chan int) {
	started <- true
	mut buf := []u8{len: 64}
	n := conn.read(mut buf) or {
		done <- err.code()
		return
	}
	_ = n
	done <- -1
}

fn acceptor(mut l net.TcpListener, ready chan bool) {
	mut conn := l.accept() or { return }
	ready <- true
	conn.set_read_timeout(10 * time.second)
	mut buf := []u8{len: 64}
	conn.read(mut buf) or {
		conn.close() or {}
		return
	}
	conn.close() or {}
}

fn udp_sender(gate chan bool, addr string) {
	_ := <-gate
	mut conn := net.dial_udp(addr) or { return }
	conn.write_string("udp-hello") or { return }
	conn.close() or {}
}

fn udp_reader(mut conn net.UdpConn, started chan bool, done chan string) {
	started <- true
	mut buf := []u8{len: 64}
	n, _ := conn.read(mut buf) or {
		done <- "err:" + err.code().str()
		return
	}
	done <- buf[..n].bytestr()
}

fn exercise_sockets() {
	gate := chan bool{cap: 1}
	ready := chan string{cap: 1}
	server := spawn server_thread(gate, ready)
	for _ in 0 .. 1000 {
		co.sleep(1 * time.millisecond)
		if ready.len > 0 {
			break
		}
	}
	assert ready.len > 0
	addr := <-ready
	mut conn := net.dial_tcp(addr) or { panic(err) }
	conn.set_read_timeout(5 * time.second)
	started := chan bool{cap: 1}
	done := chan string{cap: 1}
	ticks := chan int{cap: 100000}
	go reader(conn, started, done)
	go ticker(ticks)
	for _ in 0 .. 1000 {
		co.sleep(1 * time.millisecond)
		if started.len > 0 {
			break
		}
	}
	assert started.len > 0
	for _ in 0 .. 2000 {
		co.sleep(1 * time.millisecond)
		if ticks.len >= 3 {
			break
		}
	}
	assert ticks.len >= 3
	assert done.len == 0
	gate <- true
	for _ in 0 .. 2000 {
		co.sleep(1 * time.millisecond)
		if done.len > 0 {
			break
		}
	}
	assert done.len > 0
	payload := <-done
	assert payload == "hello-from-server"
	server.wait()
	conn.close() or {}

	mut l2 := net.listen_tcp(.ip, "127.0.0.1:0") or { panic(err) }
	addr2 := l2.addr() or { panic(err) }
	acc_ready := chan bool{cap: 1}
	spawn acceptor(mut l2, acc_ready)
	mut conn2 := net.dial_tcp(addr2.str()) or { panic(err) }
	conn2.set_read_timeout(150 * time.millisecond)
	for _ in 0 .. 1000 {
		co.sleep(1 * time.millisecond)
		if acc_ready.len > 0 {
			break
		}
	}
	assert acc_ready.len > 0
	before := ticks.len
	started2 := chan bool{cap: 1}
	done2 := chan int{cap: 1}
	go timeout_reader(conn2, started2, done2)
	for _ in 0 .. 3000 {
		co.sleep(1 * time.millisecond)
		if done2.len > 0 {
			break
		}
	}
	assert done2.len > 0
	assert started2.len > 0
	code := <-done2
	assert code == net.err_timed_out_code
	assert ticks.len > before
	conn2.close() or {}
	l2.close() or {}

	mut udp := net.listen_udp("127.0.0.1:0") or { panic(err) }
	udp.set_read_timeout(5 * time.second)
	udp_addr := udp.sock.address() or { panic(err) }
	gate2 := chan bool{cap: 1}
	spawn udp_sender(gate2, udp_addr.str())
	udp_before := ticks.len
	udp_started := chan bool{cap: 1}
	udp_done := chan string{cap: 1}
	go udp_reader(mut udp, udp_started, udp_done)
	for _ in 0 .. 1000 {
		co.sleep(1 * time.millisecond)
		if udp_started.len > 0 {
			break
		}
	}
	assert udp_started.len > 0
	for _ in 0 .. 2000 {
		co.sleep(1 * time.millisecond)
		if ticks.len >= udp_before + 3 {
			break
		}
	}
	assert ticks.len >= udp_before + 3
	assert udp_done.len == 0
	gate2 <- true
	for _ in 0 .. 2000 {
		co.sleep(1 * time.millisecond)
		if udp_done.len > 0 {
			break
		}
	}
	assert udp_done.len > 0
	udp_payload := <-udp_done
	assert udp_payload == "udp-hello"
	udp.close() or {}
	println("socket coroutine ok")
}
'

const coroutine_dir = os.join_path(os.vtmp_dir(), 'native_coroutines_${tempname.unique_token()}')
const coroutine_cc = $if windows { @CCOMPILER } $else { 'cc' }

fn testsuite_end() {
	os.rmdir_all(coroutine_dir) or {}
}

// Build on first use so either test can run alone. Each case runs in a fresh process.
fn coroutine_binary() !string {
	binary := os.join_path(coroutine_dir, 'coroutines') + $if windows { '.exe' } $else { '' }
	if os.is_file(binary) {
		return binary
	}
	shared_dir := os.join_path(coroutine_dir, 'shared')
	os.mkdir_all(shared_dir)!
	os.write_file(os.join_path(shared_dir, 'main.v'), coroutine_program)!
	os.write_file(os.join_path(shared_dir, 'lifetime.v'), coroutine_lifetime_program)!
	os.write_file(os.join_path(shared_dir, 'sockets.v'), coroutine_socket_program)!
	build := os.exec([@VEXE, '-cc', coroutine_cc, '-use-coroutines', '-o', binary, shared_dir])
	if build.exit_code != 0 {
		return error(build.output)
	}
	return binary
}

fn test_detached_go_uses_coroutines_when_thread_local_state_allows_it() ! {
	$if macos || linux || windows {
		// Recovery and scoped arenas each disable coroutine spawns for the whole program.
		os.mkdir_all(coroutine_dir)!
		recover_program := os.join_path(coroutine_dir, 'recover.v')
		arena_program := os.join_path(coroutine_dir, 'arena.v')
		os.write_file(recover_program, coroutine_recover_program)!
		os.write_file(arena_program, coroutine_arena_program)!
		args := [@VEXE, '-cc', coroutine_cc, '-use-coroutines', 'run']
		build_job := spawn coroutine_binary()
		panic_job := spawn os.exec([...args, recover_program])
		arena_run := os.exec([...args, arena_program])
		panic_run := panic_job.wait()
		binary := build_job.wait()!
		main_job := spawn os.exec([binary, 'scheduler'])
		lifetime_run := os.exec([binary, 'lifetime'])
		run := main_job.wait()
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'ran no-arg coroutine', run.output
		assert panic_run.exit_code != 0, panic_run.output
		assert panic_run.output.contains('V panic: detached worker panic'), panic_run.output
		assert !panic_run.output.contains('scheduler recovered'), panic_run.output
		assert arena_run.exit_code == 0, arena_run.output
		assert lifetime_run.exit_code == 0, lifetime_run.output
	}
}

fn test_use_coroutines_loads_its_runtime_without_an_explicit_import() ! {
	$if macos || linux || windows {
		dir := os.join_path(os.vtmp_dir(), 'native_coroutine_codegen_${os.getpid()}')
		os.mkdir_all(dir)!
		defer { os.rmdir_all(dir) or {} }
		program := os.join_path(dir, 'main.v')
		generated := os.join_path(dir, 'main.c')
		prealloc_path := os.join_path(dir, 'prealloc.c')
		os.write_file(program, 'fn work() {}\nfn main() { go work(); spawn work() }\n')!
		build_job := spawn os.exec([@VEXE, '-use-coroutines', '-o', generated, program])
		prealloc := os.exec([@VEXE, '-use-coroutines', '-prealloc', '-o', prealloc_path, program])
		built := build_job.wait()
		assert built.exit_code == 0, built.output
		code := os.read_file(generated)!
		assert code.contains('goroutines__init();')
		assert code.contains('__v_coroutine_try_spawn(')
		assert code.contains('__v_coroutine_spawn(work_thread_wrapper_detached, (void*)(NULL), NULL)')
		assert code.contains('__v_thread_spawn_detached(work_thread_wrapper_detached, (void*)(NULL), NULL)')

		assert prealloc.exit_code == 0, prealloc.output
		prealloc_code := os.read_file(prealloc_path)!
		assert !prealloc_code.contains('__v_coroutine_spawn(')
		assert prealloc_code.contains('__v_thread_spawn_detached(work_thread_wrapper_detached, (void*)(NULL), NULL)')
	}
}

fn test_coroutine_sockets_do_not_stall_siblings() ! {
	$if macos || linux || windows {
		binary := coroutine_binary()!
		run := os.exec([binary, 'sockets'])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'socket coroutine ok', run.output
	}
}
