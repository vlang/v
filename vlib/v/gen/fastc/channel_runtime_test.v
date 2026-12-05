module main

import os
import time
import v.cmdexec

const fastc_channel_batch_source = r'module main

import v.workers

struct Selection {
	items chan []int
}
fn publish(items chan []int) {
	items <- [3, 5, 8]
}
fn finish(channel chan bool) { channel <- true }
fn receive(selection Selection) []int {
	mut values := []int{}
	values = <-selection.items
	return values
}
fn check_channels() {
	big := int(1) << 40
	numbers := chan int{cap: 2}
	select {
		numbers <- big {}
		else { panic("buffered send was not ready") }
	}
	assert numbers.cap == 2
	offsets := [7]
	assert numbers.len + offsets[0] == 8
	assert numbers.len == 1
	value := <-numbers
	assert value == big
	mut empty := false
	select {
		_ := <-numbers { panic("empty receive was ready") }
		else { empty = true }
	}
	assert empty
	numbers <- big + 1
	numbers.close()
	assert numbers.closed
	mut count := 0
	for {
		received := <-numbers or {
			assert err.msg() == "channel closed"
			break
		}
		assert received == big + 1
		count++
	}
	assert count == 1
	selection := Selection{items: chan []int{}}
	thread := spawn publish(selection.items)
	values := receive(selection)
	assert values == [3, 5, 8]
	thread.wait()
	selection.items.close()
	done := chan bool{}
	writer := spawn finish(done)
	select {
		ready := <-done { assert ready }
	}
	writer.wait()
	println("channels work")
}

struct Job { mut: value int }
fn do_job(arg voidptr) voidptr {
	mut job := unsafe { &Job(arg) }
	job.value++
	return unsafe { nil }
}
fn check_workers() {
	mut pool := workers.new(2)
	mut jobs := []&Job{}
	mut tasks := []workers.Task{}
	for _ in 0 .. 64 {
		job := &Job{}
		jobs << job
		tasks << workers.Task{run: do_job, arg: voidptr(job)}
	}
	assert pool.run(tasks)
	assert pool.run(tasks)
	assert pool.tasks_run() == 128
	for job in jobs { assert job.value == 2 }
	pool.close()
	println("workers work")
}

struct Entry {
	text string
mut:
	count u16
}
fn populate(mut texts [4]string, mut numbers [4]u16, mut entries [4]Entry, mut pointers [4]&Entry) {
	texts[1] = "hello"
	assert texts[1].len == 5
	numbers[1] = u16(513)
	entries[1] = Entry{text: texts[1], count: numbers[1]}
	pointers[1] = &entries[1]
	pointers[1].count += 2
}
fn check_fixed_arrays() {
	mut texts := [4]string{}
	mut numbers := [4]u16{}
	mut entries := [4]Entry{}
	mut pointers := [4]&Entry{}
	populate(mut texts, mut numbers, mut entries, mut pointers)
	assert texts[1] == "hello"
	assert numbers[1] == 513
	assert entries[1].count == 515
	assert pointers[1].text == "hello"
	println("fixed arrays work")
}

fn C.getenv(const_name &char) &char

fn main() {
	selected := unsafe { C.getenv(c"FASTC_CHANNEL_CASE") }
	if selected == unsafe { nil } { panic("missing test case") }
	match unsafe { cstring_to_vstring(selected) } {
		"channels" { check_channels() }
		"workers" { check_workers() }
		"fixed_arrays" { check_fixed_arrays() }
		"thread_arrays" { check_thread_arrays() }
		else { panic("unknown test case") }
	}
}
'

const fastc_channel_batch_root = os.join_path(os.vtmp_dir(),
	'fastc_channel_batch_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(fastc_channel_batch_root) or {}
}

fn fastc_run_channel_case(name string) string {
	root := fastc_channel_batch_root
	program := os.join_path(root, 'program')
	if !os.is_executable(program) {
		os.mkdir_all(root) or { panic(err) }
		os.write_file(os.join_path(root, 'main.v'), fastc_channel_batch_source) or { panic(err) }
		os.write_file(os.join_path(root, 'thread_arrays.v'), fastc_thread_arrays_source) or { panic(err) }
		fastc_build_channel_program(root, program)
	}
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_CHANNEL_CASE': name
	})
	assert run.exit_code == 0, run.output
	return run.output
}

fn test_fastc_channels_use_the_sync_runtime() {
	$if !macos && !linux {
		return
	}
	assert fastc_run_channel_case('channels').trim_space() == 'channels work'
}

fn test_fastc_select_preserves_global_channel_element_types() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_global_channels_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'@[has_globals]
module main

__global (
	numbers = chan int{cap: 1}
	ready chan bool
)

fn main() {
	value := int(1) << 40
	select {
		numbers <- value {}
		else { panic("global send was not ready") }
	}
	select {
		got := <-numbers { assert got == value }
		else { panic("global receive was not ready") }
	}
	ready = chan bool{cap: 1}
	select {
		ready <- true {}
		else { panic("typed global send was not ready") }
	}
	assert <-ready
	println("global channels work")
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	fastc_build_channel_program(root, program, '-d', 'fastc_real_builtin')
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'global channels work', run.output
}

fn test_fastc_compiler_workers_run_parallel_batches() {
	$if !macos && !linux {
		return
	}
	assert fastc_run_channel_case('workers').trim_space() == 'workers work'
}

fn test_fastc_mutable_fixed_array_parameters_keep_element_types() {
	$if !macos && !linux {
		return
	}
	assert fastc_run_channel_case('fixed_arrays').trim_space() == 'fixed arrays work'
}

fn fastc_build_channel_program(root string, program string, flags ...string) {
	vroot := os.real_path(os.join_path(@DIR, '../../../..'))
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none', ...flags,
		'-o', program, root], vroot, {
		'VEXE':   @VEXE
		'VFLAGS': ''
	})
	assert build.exit_code == 0, '${root}: ${build.output}'
}

const fastc_thread_arrays_source = r'module main
struct Item { value int }
fn integer(value int) int { return value }
fn item(value int) Item { return Item{value: value} }
fn mark(value int, mut values []int) { values[value] = value + 1 }
fn check_thread_arrays() {
	large := int(1) << 40
	mut integers := []thread int{}
	mut items := []thread Item{}
	mut completed := []thread{}
	mut marks := []int{len: 8}
	for i in 0 .. 8 {
		integers << spawn integer(large + i + 100)
		items << spawn item(i + 200)
		completed << spawn mark(i, mut marks)
	}
	values := integers.wait()
	records := items.wait()
	completed.wait()
	for i in 0 .. 8 {
		assert values[i] == large + i + 100
		assert records[i].value == i + 200
		assert marks[i] == i + 1
	}
	mut direct := []thread{}
	direct << spawn mark(0, mut marks)
	for handle in direct { handle.wait() }
	wide := spawn integer(large)
	assert wide.wait() == large
	println("thread arrays work")
}
'

fn test_fastc_spawned_thread_arrays_keep_handles_and_typed_results() {
	$if macos || linux {
		assert fastc_run_channel_case('thread_arrays').trim_space() == 'thread arrays work'
	}
}
