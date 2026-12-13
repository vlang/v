module main

import os
import v.cmdexec

// Channels and `select` go through vlib/sync on arm64, as they do through C. The
// program also passes a local function value to a C callback parameter.

const channels_program = "import time

fn C.alarm(u32) u32
fn C.qsort(voidptr, uint, uint, voidptr)

struct Job {
	value int
	stop  bool
}

struct Queue {
mut:
	jobs chan Job
}

fn work(q &Queue, done chan int) {
	for {
		job := <-q.jobs
		if job.stop {
			break
		}
		done <- job.value * 2
	}
}

fn take(c chan int) int {
	return <-c
}

fn pop_job(jobs chan &Job, mut destination &Job) {
	assert jobs.try_pop(mut destination) == .success
}

fn less(a &int, b &int) int {
	return *a - *b
}

fn sort_with(mut values []int, compare fn (&int, &int) int) {
	C.qsort(values.data, uint(values.len), uint(sizeof(int)), compare)
}

fn check_matrix(matrix [2][3]int) {
	assert matrix[0][0] == 1
	assert matrix[0][1] == 2
	assert matrix[0][2] == 3
	assert matrix[1][0] == 4
	assert matrix[1][1] == 5
	assert matrix[1][2] == 6
}

fn test_payloads() {
	matrices := chan [2][3]int{cap: 1}
	matrix := [[1, 2, 3]!, [4, 5, 6]!]!
	assert matrices.try_push(&matrix) == .success
	mut received := [2][3]int{}
	assert matrices.try_pop(mut received) == .success
	check_matrix(received)

	matrices <- matrix
	blocking := <-matrices
	check_matrix(blocking)
	select {
		matrices <- matrix {}
	}
	select {
		selected := <-matrices { check_matrix(selected) }
	}

	pointers := chan voidptr{cap: 1}
	value := 42
	pointer := voidptr(&value)
	assert pointers.try_push(&pointer) == .success
	got := <-pointers
	assert got == voidptr(&pointer)
	assert got != pointer

	jobs := chan &Job{cap: 1}
	first := &Job{value: 7}
	second := &Job{value: 11}
	// Start with nil so writing to the pointee instead of the pointer slot fails.
	mut destination := &Job(unsafe { nil })
	assert jobs.try_push(first) == .success
	assert jobs.try_pop(mut destination) == .success
	assert destination == first
	assert destination.value == 7
	assert jobs.try_push(second) == .success
	pop_job(jobs, mut destination)
	assert destination == second
	assert first.value == 7
	assert jobs.try_push(first) == .success
	assert jobs.try_pop(mut &destination) == .success
	assert destination == first
	assert jobs.try_pop(mut destination) == .not_ready
	assert destination == first
}

fn main() {
	C.alarm(20)
	test_payloads()
	mut q := &Queue{
		jobs: chan Job{cap: 8}
	}
	done := chan int{cap: 8}
	mut workers := []thread{}
	for _ in 0 .. 3 {
		workers << spawn work(q, done)
	}
	for i in 1 .. 7 {
		q.jobs <- Job{
			value: i
		}
	}
	mut sum := 0
	for _ in 1 .. 7 {
		sum += <-done
	}
	for _ in 0 .. 3 {
		q.jobs <- Job{
			stop: true
		}
	}
	workers.wait()
	println('sum \${sum}')

	rendezvous := chan int{}
	taker := spawn take(rendezvous)
	select {
		rendezvous <- 7 {
			println('sent')
		}
	}
	println('took \${taker.wait()}')

	numbers := chan int{cap: 1}
	texts := chan string{cap: 1}
	numbers <- 5
	select {
		x := <-numbers {
			println('number \${x}')
		}
		s := <-texts {
			println('text \${s}')
		}
	}
	texts <- 'word'
	mut target := ''
	select {
		x := <-numbers {
			println('number \${x}')
		}
		target = <-texts {
			println('assigned \${target}')
		}
	}
	select {
		x := <-numbers {
			println('number \${x}')
		}
		else {
			println('empty')
		}
	}
	select {
		x := <-numbers {
			println('number \${x}')
		}
		1 * time.millisecond {
			println('timeout')
		}
	}
	println('len \${numbers.len} cap \${numbers.cap} closed \${numbers.closed}')
	numbers <- 9
	println('len \${numbers.len}')
	numbers.close()
	println('closed \${numbers.closed}')

	queue := chan Job{cap: 1}
	mut popped := Job{value: -1}
	assert queue.try_pop(mut popped) != .success
	assert popped.value == -1
	assert queue.try_push(Job{value: 23, stop: true}) == .success
	assert queue.try_push(Job{value: 99}) != .success
	assert queue.try_pop(mut popped) == .success
	assert popped.value == 23 && popped.stop
	assert queue.try_pop(mut popped) != .success
	queue.close()
	assert queue.try_pop(mut popped) == .closed
	assert queue.try_push(Job{}) == .closed

	texts.try_push('nonblocking')
	mut text := ''
	assert texts.try_pop(mut text) == .success
	println(text)
	pairs := chan [2]int{cap: 1}
	pair := [4, 7]!
	assert pairs.try_push(&pair) == .success
	mut received_pair := [0, 0]!
	assert pairs.try_pop(mut received_pair) == .success
	assert received_pair == pair
	pairs <- pair
	blocking_pair := <-pairs
	assert blocking_pair == pair
	select {
		pairs <- pair {}
	}
	select {
		selected_pair := <-pairs { assert selected_pair == pair }
	}

	mut values := [3, 1, 2]
	sort_with(mut values, less)
	println(values)
}
"

const channels_output = 'sum 42
sent
took 7
number 5
assigned word
empty
timeout
len 0 cap 1 closed false
len 1
closed true
nonblocking
[1, 2, 3]'

fn test_channels_and_select_work_on_arm64() {
	$if macos && arm64 {
		root := os.join_path(os.vtmp_dir(), 'arm64_channels_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root) or { panic(err) }
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path(root, 'main.v')
		os.write_file(source, channels_program) or { panic(err) }
		for index, flags in [['-b', 'arm64'], ['-prod', '-b', 'arm64']] {
			output := os.join_path(root, 'main_${index}')
			mut build := flags.clone()
			build << ['-w', '-nocache', '-o', output, source]
			compiled := cmdexec.run(@VEXE, build)
			assert compiled.exit_code == 0, compiled.output
			run := cmdexec.run(output, []string{})
			assert run.exit_code == 0, run.output
			assert run.output.trim_space() == channels_output
		}
	}
}

// Programs built with `-b arm64` must get real atomic operations: the counters
// below lose updates, and the spinlocks stop excluding, when an atomic operation
// is a load and a store. They run with and without the optimizer, which must keep
// these operations and must not move memory accesses across them.

const atomics_program = "import sync.stdatomic as _

fn C.alarm(u32) u32
fn C.v_prealloc_atomic_load_i32(voidptr) int
fn C.v_prealloc_atomic_add_i32(voidptr, int) int
fn C.v_prealloc_atomic_store_i32(voidptr, int) int
fn C.v_prealloc_atomic_cas_i32(voidptr, int, int) int

const workers = 8
const rounds = 100000

struct Shared {
mut:
	added        u32
	removed      u32 = u32(workers * rounds)
	narrow_byte  u8
	narrow_half  u16
	wide         u64
	cas_lock     u32
	cas_guarded  u64
	swap_lock    u32
	swap_guarded u64
	gate         u32
	seen         u32
}

fn count(mut s Shared) {
	for _ in 0 .. rounds {
		C.atomic_fetch_add_u32(&s.added, 1)
		C.atomic_fetch_sub_u32(&s.removed, 1)
		C.atomic_fetch_add_byte(&s.narrow_byte, 1)
		C.atomic_fetch_add_u16(&s.narrow_half, 1)
		C.atomic_fetch_add_u64(&s.wide, 1)
		for {
			mut expected := u32(0)
			if C.atomic_compare_exchange_weak_u32(&s.cas_lock, &expected, 1) {
				break
			}
		}
		s.cas_guarded++
		C.atomic_store_u32(&s.cas_lock, 0)
		for C.atomic_exchange_u32(&s.swap_lock, 1) != 0 {
		}
		s.swap_guarded++
		C.atomic_store_u32(&s.swap_lock, 0)
	}
}

fn wait_for_gate(mut s Shared) {
	for C.atomic_load_u32(&s.gate) == 0 {
	}
	C.atomic_store_u32(&s.seen, 1)
}

fn main() {
	C.alarm(30)
	mut s := &Shared{}
	mut counters := []thread{}
	for _ in 0 .. workers {
		counters << spawn count(mut s)
	}
	counters.wait()
	total := u64(workers) * u64(rounds)
	println('added \${u64(s.added) == total} removed \${s.removed}')
	println('byte \${u64(s.narrow_byte) == total % 256} half \${u64(s.narrow_half) == total % 65536} wide \${s.wide == total}')
	println('cas \${s.cas_guarded == total} swap \${s.swap_guarded == total}')

	waiter := spawn wait_for_gate(mut s)
	C.atomic_thread_fence(5)
	C.atomic_store_u32(&s.gate, 1)
	waiter.wait()
	println('seen \${C.atomic_load_u32(&s.seen)}')

	mut word := u32(7)
	mut expected := u32(5)
	failed := C.atomic_compare_exchange_strong_u32(&word, &expected, 9)
	println('failed \${failed} expected \${expected} word \${word}')
	replaced := C.atomic_compare_exchange_strong_u32(&word, &expected, 9)
	println('replaced \${replaced} word \${word}')

	mut bytes := [u8(1), 2, 3, 4, 5, 6, 7, 8]!
	C.atomic_store_byte(&bytes[2], 200)
	old_byte := C.atomic_fetch_add_byte(&bytes[2], 100)
	println('old \${old_byte} now \${C.atomic_load_byte(&bytes[2])} around \${bytes[1]} \${bytes[3]}')
	mut halves := [u16(11), 22, 33, 44]!
	C.atomic_store_u16(&halves[1], 60000)
	println('half \${halves[1]} around \${halves[0]} \${halves[2]}')

	mut first := 0
	mut second := 0
	mut slot := voidptr(&first)
	mut wanted := voidptr(&first)
	C.atomic_compare_exchange_strong_ptr(&slot, &wanted, C.ptrdiff_t(voidptr(&second)))
	println('ptr \${C.atomic_load_ptr(&slot) == voidptr(&second)}')
	println('swap \${C.atomic_exchange_ptr(&slot, voidptr(&first)) == voidptr(&second)} \${slot == voidptr(&first)}')

	mut ints := [i32(-1), 77]!
	println('int \${C.v_prealloc_atomic_load_i32(&ints[0])} add \${C.v_prealloc_atomic_add_i32(&ints[0], 3)}')
	println('store \${C.v_prealloc_atomic_store_i32(&ints[0], -8)} cas \${C.v_prealloc_atomic_cas_i32(&ints[0], -8, 4)} \${C.v_prealloc_atomic_cas_i32(&ints[0], 0, 5)}')
	println('ints \${ints[0]} \${ints[1]}')
}
"

const atomics_output = 'added true removed 0
byte true half true wide true
cas true swap true
seen 1
failed false expected 7 word 7
replaced true word 9
old 200 now 44 around 2 4
half 60000 around 11 33
ptr true
swap true true
int -1 add 2
store 2 cas 1 0
ints 4 77'

fn test_atomic_operations_are_atomic_on_arm64() {
	$if macos && arm64 {
		root := os.join_path(os.vtmp_dir(), 'arm64_atomics_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root) or { panic(err) }
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path(root, 'main.v')
		os.write_file(source, atomics_program) or { panic(err) }
		for index, flags in [['-b', 'arm64'], ['-prod', '-b', 'arm64']] {
			output := os.join_path(root, 'main_${index}')
			mut build := flags.clone()
			build << ['-w', '-nocache', '-o', output, source]
			compiled := cmdexec.run(@VEXE, build)
			assert compiled.exit_code == 0, compiled.output
			run := cmdexec.run(output, []string{})
			assert run.exit_code == 0, run.output
			assert run.output.trim_space() == atomics_output
		}
	}
}

// A compiler built with `-b arm64` runs its worker pool on real threads. These
// programs cover what that depends on: the pool itself, allocators that keep their
// current block per thread, and pointer fields passed to `voidptr` parameters.

fn run_arm64_threads(name string, source string, flags []string) string {
	root := os.join_path(os.vtmp_dir(), 'arm64_native_threads_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'main.v')
	os.write_file(path, source) or { panic(err) }
	output := os.join_path(root, 'main')
	mut build := ['-b', 'arm64', '-w', '-nocache']
	build << flags
	build << ['-o', output, path]
	compiled := cmdexec.run(@VEXE, build)
	assert compiled.exit_code == 0, compiled.output
	run := cmdexec.run(output, []string{})
	assert run.exit_code == 0, run.output
	return run.output.trim_space()
}

fn test_worker_pool_runs_on_threads() {
	$if macos && arm64 {
		output := run_arm64_threads('pool', "import v.workers

fn C.alarm(u32) u32
fn C.atomic_fetch_add_u32(voidptr, u32) u32

struct Shared {
mut:
	count u32
}

fn job(arg voidptr) voidptr {
	mut s := unsafe { &Shared(arg) }
	C.atomic_fetch_add_u32(&s.count, 1)
	return unsafe { nil }
}

fn main() {
	C.alarm(20)
	mut pool := workers.new(4)
	size := pool.size()
	mut s := &Shared{}
	for _ in 0 .. 50 {
		mut tasks := []workers.Task{}
		for i in 0 .. 8 {
			tasks << workers.Task{
				run:        job
				arg:        voidptr(s)
				force_sync: i == 0
			}
		}
		pool.run(tasks)
	}
	pool.close()
	println('size \${size} count \${s.count}')
}
", [])
		assert output == 'size 4 count 400'
	}
}

// Under -prealloc every thread bump-allocates from its own block. With one block
// shared between threads the strings below overlap and their text changes.
fn test_prealloc_blocks_are_per_thread() {
	$if macos && arm64 {
		output := run_arm64_threads('prealloc', "fn C.alarm(u32) u32

const rounds = 20000

fn fill(seed int) int {
	mut bad := 0
	mut kept := []string{cap: rounds}
	for i in 0 .. rounds {
		kept << 'thread \${seed} text \${i}'.clone()
	}
	for i, text in kept {
		if text != 'thread \${seed} text \${i}' {
			bad++
		}
	}
	return bad
}

fn main() {
	C.alarm(30)
	mut threads := []thread int{}
	for seed in 0 .. 8 {
		threads << spawn fill(seed)
	}
	mut bad := 0
	for count in threads.wait() {
		bad += count
	}
	println('bad \${bad}')
}
", ['-prealloc'])
		assert output == 'bad 0'
	}
}

// `free(table.ptrs)` releases the table, not its first entry.
fn test_pointer_to_pointer_field_goes_by_value_to_voidptr() {
	$if macos && arm64 {
		output := run_arm64_threads('voidptr_field', "struct Table {
mut:
	ptrs &voidptr = unsafe { nil }
}

fn address_of(p voidptr) u64 {
	return u64(p)
}

fn main() {
	mut text := 'x'
	mut table := Table{
		ptrs: unsafe { &voidptr(malloc(64)) }
	}
	unsafe {
		table.ptrs[0] = voidptr(text.str)
	}
	println(address_of(table.ptrs) == u64(voidptr(table.ptrs)))
	unsafe { free(table.ptrs) }
	println('freed')
}
", [])
		assert output == 'true\nfreed'
	}
}
