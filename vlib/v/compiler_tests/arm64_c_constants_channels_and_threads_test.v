module main

import os
import v.cmdexec
import v.tempname

fn test_arm64_linux_constants_and_c_helpers() ! {
	$if linux && arm64 {
		root := os.join_path(os.vtmp_dir(), 'arm64_linux_helpers_${os.getpid()}')
		os.mkdir_all(root)!
		defer { os.rmdir_all(root) or {} }
		source := os.join_path(root, 'main.c.v')
		output := os.join_path(root, 'main')
		os.write_file(os.join_path(root, 'helper.c'), 'int v_test_arm64_helper(void) { return 73; }\n')!
		file := os.join_path(root, 'file')
		os.write_file(file, 'data')!
		os.symlink(file, os.join_path(root, 'link'))!
		os.write_file(source, 'import os

#flag @DIR/helper.o
fn C.v_test_arm64_helper() int

fn main() {
	assert int(C.SIGSTOP) == 19
	assert int(C.BRKINT) == 2
	assert int(C.WNOHANG) == 1
	assert voidptr(C.SIG_ERR) == voidptr(-1)
	assert u64(C.TIOCGWINSZ) == 0x5413
	assert C.v_test_arm64_helper() == 73
	result := os.exec(["/bin/sh", "-c", "printf native"])
	assert result.exit_code == 0
	assert result.output == "native"
	root := os.args[1]
	link := os.join_path(root, "link")
	assert os.stat(root)!.get_filetype() == .directory
	stat := os.stat(link)!
	assert stat.get_filetype() == .regular
	assert stat.size == 4
	assert stat.nlink == 1
	assert os.lstat(link)!.get_filetype() == .symbolic_link
	println("native Linux ARM64 C helpers")
}
')!
		compiled := cmdexec.run(@VEXE, ['-b', 'arm64', '-nocache', '-o', output, source])
		assert compiled.exit_code == 0, compiled.output
		run := cmdexec.run_with_timeout(output, [root], 5000)
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'native Linux ARM64 C helpers', run.output
	}
}

fn test_arm64_object_resolves_c_header_constants() ! {
	$if macos && arm64 {
		root := os.join_path(os.vtmp_dir(), 'arm64_object_constants_${os.getpid()}')
		os.mkdir_all(root)!
		defer { os.rmdir_all(root) or {} }
		source := os.join_path(root, 'main.c.v')
		output := os.join_path(root, 'main.o')
		os.write_file(source, '#include <limits.h>\nfn main() { println(C.CHAR_BIT) }')!
		result := cmdexec.run(@VEXE, ['-b', 'arm64', '-gc', 'none', '-o', output, source])
		assert result.exit_code == 0, result.output
		assert os.file_size(output) > 0
	}
}

const arm64_constants_program = '#define POINTER_SENTINEL ((void*)-42)
#define FLOAT_CONSTANT 3.125
#define UNSIGNED_CONSTANT 18446744073709551615ULL

fn unused() { println(int(C.UNUSED_MACRO)) }
fn C.getpid() int

fn check_platform_constants() {
	println([int(C.F_SETFD), int(C.FD_CLOEXEC), int(C.SIGKILL), int(C.SIGTERM), int(C.SIGSTOP), int(C.BRKINT)])
	assert C.getpid() > 0
}

fn check_pointer_constants() {
	assert voidptr(C.SIG_ERR) == voidptr(-1)
	assert voidptr(C.SIG_DFL) == voidptr(0)
	assert voidptr(C.SIG_IGN) == voidptr(1)
	assert voidptr(C.POINTER_SENTINEL) == voidptr(-42)
	assert f64(C.FLOAT_CONSTANT) == 3.125
	assert u64(C.UNSIGNED_CONSTANT) == u64(18446744073709551615)
	println("pointer and arithmetic constants")
}

fn main() {
	match arguments()[1] {
		"platform" { check_platform_constants() }
		"pointers" { check_pointer_constants() }
		else { panic("unknown case") }
	}
}
'

fn run_arm64_constant_case(name string) string {
	return run_arm64_fixture('constants', 'main.c.v', arm64_constants_program, ['-b', 'arm64'], [name])
}

fn test_arm64_reports_unresolved_c_constants() {
	$if macos && arm64 {
		root := os.join_path(arm64_fixture_root, 'unresolved_constants')
		os.mkdir_all(root)!
		source := os.join_path(root, 'main.c.v')
		output := os.join_path(root, 'main')
		// Keep direct uses and const initializers separate so each must report both names.
		for code in [
			'fn main() {
	println(int(C.THIS_MACRO_DOES_NOT_EXIST))
	println(int(C.HEADER_DEFINED_MACRO))
}',
			'const first = int(C.THIS_MACRO_DOES_NOT_EXIST)
const second = int(C.HEADER_DEFINED_MACRO)
fn main() {
	println(first)
	println(second)
}',
		] {
			os.write_file(source, code)!
			result := cmdexec.run(@VEXE, ['-b', 'arm64', '-o', output, source])
			assert result.exit_code == 1, result.output
			for name in ['THIS_MACRO_DOES_NOT_EXIST', 'HEADER_DEFINED_MACRO'] {
				assert result.output.count('cannot resolve C constant `C.${name}`') == 1, 'expected one rejection of `C.${name}` in:\n${code}\n${result.output}'
			}
			assert !os.exists(output)
		}
		actual := run_arm64_constant_case('platform')
		assert actual == '[2, 1, 9, 15, 17, 2]', actual
	}
}

fn test_arm64_sync_constants_compile_and_run() {
	$if macos && arm64 {
		root := os.join_path(os.vtmp_dir(), 'arm64_sync_constants_${os.getpid()}')
		os.mkdir_all(root)!
		defer { os.rmdir_all(root) or {} }
		source := os.join_path(root, 'main.c.v')
		output := os.join_path(root, 'main')
		os.write_file(source, 'import sync
pub const C.memory_order_relaxed i32
pub const C.memory_order_acq_rel i32
pub const C.memory_order_seq_cst i32
fn main() {
	assert int(C.memory_order_relaxed) == 0
	assert int(C.memory_order_acquire) == 2
	assert int(C.memory_order_release) == 3
	assert int(C.memory_order_acq_rel) == 4
	assert int(C.memory_order_seq_cst) == 5
	assert int(C.PTHREAD_RWLOCK_PREFER_WRITER_NONRECURSIVE_NP) == 0
	mut spin := sync.new_spin_lock()
	assert spin.try_lock()
	spin.unlock()
	mut mutex := sync.new_rwmutex()
	mutex.lock()
	mutex.unlock()
	println("native sync constants")
}
')!
		compiled := cmdexec.run(@VEXE, ['-b', 'arm64', '-gc', 'none', '-nocache', '-o', output,
			source])
		assert compiled.exit_code == 0, compiled.output
		run := cmdexec.run_with_timeout(output, []string{}, 5000)
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'native sync constants', run.output
	}
}

fn test_arm64_c_pointer_sentinels_and_arithmetic_constants() {
	$if macos && arm64 {
		actual := run_arm64_constant_case('pointers')
		assert actual == 'pointer and arithmetic constants', actual

		root := os.join_path(arm64_fixture_root, 'relocated_pointers')
		os.mkdir_all(root)!
		source := os.join_path(root, 'main.c.v')
		os.write_file(source, '#define FUNCTION_POINTER (&puts)
#define STRING_POINTER "text"
fn main() {
	println(u64(C.FUNCTION_POINTER))
	println(u64(C.STRING_POINTER))
}
')!
		invalid := os.join_path(root, 'invalid')
		unresolved := cmdexec.run(@VEXE, ['-b', 'arm64', '-o', invalid, source])
		assert unresolved.exit_code == 1, unresolved.output
		for name in ['FUNCTION_POINTER', 'STRING_POINTER'] {
			assert unresolved.output.count('cannot resolve C constant `C.${name}`') == 1, 'expected one rejection of `C.${name}`\n${unresolved.output}'
		}
		assert !os.exists(invalid)
	}
}

fn test_sync_symbols_keep_v_functions_separate_from_posix_calls() ! {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'sync_symbols_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	c_source := os.join_path(root, 'linux.c')
	os.mkdir_all(os.join_path(root, 'probe'))!
	os.write_file(os.join_path(root, 'probe', 'probe.c.v'), r'module probe
$if linux {
 #include <unistd.h>
 fn C.syncfs(fd int) int
}

// invalid_fd_result reports the failed syncfs request for an invalid descriptor.
pub fn invalid_fd_result() int {
 $if linux {
  return C.syncfs(-1)
 } $else {
  return -1
 }
}
')!
	fixture := r'module main
import probe
#include <unistd.h>

struct Settings {
 value int
}

fn sync(settings Settings) int { return settings.value + 1 }
fn syncfs(fd int) int { return fd + 2 }
fn v_sync(settings Settings) int { return settings.value + 3 }
fn v_syncfs(fd int) int { return fd + 4 }
fn main__sync(settings Settings) int { return settings.value + 5 }
fn main__syncfs(fd int) int { return fd + 6 }
fn __internal_symbol_libc_sync(settings Settings) int { return settings.value + 7 }
fn __internal_symbol_libc_syncfs(fd int) int { return fd + 8 }

fn invoke_sync(callback fn (Settings) int, settings Settings) int {
 return callback(settings)
}

fn invoke_syncfs(callback fn (int) int, fd int) int {
 return callback(fd)
}

fn main() {
 settings := Settings{value: 40}
 assert sync(settings) == 41
 assert syncfs(40) == 42
 assert v_sync(settings) == 43
 assert v_syncfs(40) == 44
 assert main__sync(settings) == 45
 assert main__syncfs(40) == 46
 assert __internal_symbol_libc_sync(settings) == 47
 assert __internal_symbol_libc_syncfs(40) == 48
 assert invoke_sync(sync, settings) == 41
 assert invoke_syncfs(syncfs, 40) == 42
 assert invoke_sync(v_sync, settings) == 43
 assert invoke_syncfs(v_syncfs, 40) == 44
 assert invoke_sync(main__sync, settings) == 45
 assert invoke_syncfs(main__syncfs, 40) == 46
 assert invoke_sync(__internal_symbol_libc_sync, settings) == 47
 assert invoke_syncfs(__internal_symbol_libc_syncfs, 40) == 48
 assert probe.invalid_fd_result() == -1
 println("sync symbols OK")
}
'
	os.write_file(source, fixture)!
	generated := cmdexec.run(@VEXE, ['-nocache', '-gc', 'none', '-os', 'linux', '-o', c_source,
		source])
	assert generated.exit_code == 0, generated.output
	code := os.read_file(c_source)!
	feature_macro := code.index('#define _GNU_SOURCE') or { -1 }
	first_include := code.index('#include') or { -1 }
	assert feature_macro >= 0 && first_include > feature_macro
	assert code.contains('main__sync(')
	assert code.contains('main__syncfs(')
	assert code.contains(' __internal_symbol_libc_sync(')
	assert code.contains(' __internal_symbol_libc_syncfs(')
	assert code.contains(' __internal_symbol_source___internal_symbol_libc_sync(')
	assert code.contains(' __internal_symbol_source___internal_symbol_libc_syncfs(')
	assert code.contains('v_sync(')
	assert code.contains('v_syncfs(')
	assert code.contains('return syncfs(-1);')
	// A private cache covers both its initial population and reuse, without
	// relying on another test's cached modules.
	for flags in [[]string{}, []string{}, ['-nocache']] {
		mut args := ['V3CACHE=${os.join_path(root, 'cache')}', @VEXE, '-gc', 'none']
		args << flags
		args << ['run', source]
		ran := cmdexec.run('env', args)
		assert ran.exit_code == 0, ran.output
		assert ran.output.trim_space() == 'sync symbols OK', ran.output
	}
	// Declaring C.sync already participates in the existing collision lookup.
	// Check its function reference separately so it cannot mask the regression.
	explicit_c_sync := fixture.replace('fn sync(settings', 'fn C.sync()\n\nfn sync(settings')
		.replace(' println("sync symbols OK")', ' native_sync := C.sync\n assert !isnil(native_sync)\n println("sync symbols OK")')
	os.write_file(source, explicit_c_sync)!
	explicit_generated := cmdexec.run(@VEXE, ['-nocache', '-gc', 'none', '-os', 'linux', '-o',
		c_source, source])
	assert explicit_generated.exit_code == 0, explicit_generated.output
	explicit_code := os.read_file(c_source)!
	assert explicit_code.contains('= sync;')
	assert explicit_code.contains('main__sync(')
	assert explicit_code.contains(' __internal_symbol_libc_sync(')
}

const workers_prototypes_vexe = @VEXE

const workers_prototypes_program = "import v.workers

fn main() {
	mut pool := workers.new(1)
	pool.close()
	println('ok')
}
"

// The functions that vlib/v/workers calls in pthread_helper.o have no header in
// a program that links that object: its C has to declare them. A C compiler that
// rejects a call to an undeclared function, as gcc and clang do, does not compile
// the program otherwise, and the compiler is such a program. On Linux the file
// that declares them includes a system header too, for `prctl`.
fn test_a_program_that_imports_v_workers_declares_the_functions_of_its_thread_helper() {
	root := os.join_path(os.vtmp_dir(), 'v_workers_prototypes_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	os.write_file(main_file, workers_prototypes_program)!
	c_file := os.join_path(root, 'main.c')
	// C generation also exercises the Linux header/declaration interaction on
	// other hosts; compiling and executing that target requires a Linux host.
	generated := os.exec([workers_prototypes_vexe, '-nocache', '-os', 'linux', '-o', c_file, main_file])
	assert generated.exit_code == 0, generated.output
	lines := os.read_lines(c_file)!
	for name in ['v_pthread_zero', 'v_pthread_create_with_stack', 'v_pthread_is_current'] {
		mentions := lines.filter(it.contains('${name}('))
		assert mentions.len > 1, name
		// The first line that names it is its declaration, not a call.
		first := mentions[0].trim_space()
		assert first.ends_with(');') && !first.contains('=') && !first.starts_with('return '), '${name}: ${first}'
	}
	$if !linux {
		return
	}
	// With a C compiler that takes an undeclared function for an error, when there is one.
	if os.find_abs_path_of_executable('gcc') or { '' } == '' {
		return
	}
	ran := os.exec([workers_prototypes_vexe, '-nocache', '-cc', 'gcc', '-cflags',
		'-Werror=implicit-function-declaration', 'run', main_file])
	assert ran.exit_code == 0, ran.output
	assert ran.output.trim_space() == 'ok', ran.output
}

// Channels and `select` go through vlib/sync on arm64, as they do through C. The
// program also passes a local function value to a C callback parameter.

const channels_source = "fn C.qsort(voidptr, uint, uint, voidptr)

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

fn check_channels() {
	C.alarm(20)
	test_payloads()
	mut q := &Queue{
		jobs: chan Job{cap: 8}
	}
	done := chan int{cap: 8}
	mut threads := []thread{}
	for _ in 0 .. 3 {
		threads << spawn work(q, done)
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
	threads.wait()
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
	println(numbers)
	numbers.close()
	println(numbers)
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
chan int{
    cap: 1, closed: false
}
chan int{
    cap: 1, closed: true
}
closed true
nonblocking
[1, 2, 3]'

fn test_channel_formatter_does_not_shadow_user_calls_on_arm64() {
	$if macos && arm64 {
		// Only the array element type requests the channel runtime here.
		source := os.join_path(os.vtmp_dir(), 'arm64_channel_str_${os.getpid()}.v')
		defer {
			os.rm(source) or {}
		}
		os.write_file(source, 'fn v_chan_str(x int, y int) string {
	return (x + y).str()
}

fn main() {
	channels := []chan int{len: 1}
	println(channels[0])
	println(v_chan_str(1, 2))
}') or { panic(err) }
		for flags in [['-b', 'arm64'], ['-prod', '-b', 'arm64']] {
			mut args := flags.clone()
			args << ['-nocache', 'run', source]
			run := cmdexec.run(@VEXE, args)
			assert run.exit_code == 0, run.output
			assert run.output.trim_space() == 'chan int(nil)\n3', run.output
		}
	}
}

fn test_channels_and_select_work_on_arm64() {
	check_arm64_channel_atomic_case('channels', channels_output)
}

// Programs built with `-b arm64` must get real atomic operations: the counters
// below lose updates, and the spinlocks stop excluding, when an atomic operation
// is a load and a store. They run with and without the optimizer, which must keep
// these operations and must not move memory accesses across them.

const atomics_source = "fn C.v_prealloc_atomic_load_i32(voidptr) int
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

fn check_atomics() {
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
	check_arm64_channel_atomic_case('atomics', atomics_output)
}

const channel_atomic_program = "import time
import sync.stdatomic as _

fn C.alarm(u32) u32

${channels_source}
${atomics_source}
fn main() {
	match arguments()[1] {
		'channels' { check_channels() }
		'atomics' { check_atomics() }
		else { panic('unknown case') }
	}
}
"

const arm64_fixture_root = os.join_path(os.vtmp_dir(), 'arm64_fixtures_${tempname.unique_token()}')
const arm64_threads_flags = ['-b', 'arm64', '-w', '-nocache']

fn testsuite_end() {
	os.rmdir_all(arm64_fixture_root) or {}
}

fn run_arm64_threads(group string, source string, flags []string, args ...string) string {
	return run_arm64_fixture(group, 'main.v', source, flags, args)
}

// Each group has one source and flag set. Run its cases in separate processes
// so their threads and alarms cannot interfere.
fn run_arm64_fixture(group string, filename string, source string, flags []string, args []string) string {
	root := os.join_path(arm64_fixture_root, group)
	output := os.join_path(root, 'main')
	if !os.is_file(output) {
		os.mkdir_all(root) or { panic(err) }
		path := os.join_path(root, filename)
		os.write_file(path, source) or { panic(err) }
		compiled := cmdexec.run(@VEXE, [...flags, '-o', output, path])
		assert compiled.exit_code == 0, compiled.output
	}
	run := cmdexec.run(output, args)
	assert run.exit_code == 0, '${group} ${args}: ${run.output}'
	return run.output.trim_space()
}

fn check_arm64_channel_atomic_case(name string, expected string) {
	$if macos && arm64 {
		for index, flags in [arm64_threads_flags, ['-prod', ...arm64_threads_flags]] {
			output := run_arm64_threads('channel_atomic_${index}', channel_atomic_program, flags, name)
			assert output == expected, '${name} ${flags}: ${output}'
		}
	}
}

// A compiler built with `-b arm64` runs its worker pool on real threads. These
// programs cover what that depends on: the pool itself, allocators that keep their
// current block per thread, and pointer fields passed to `voidptr` parameters.

fn test_thread_array_wait_skips_empty_handles() {
	$if macos && arm64 {
		output := run_arm64_threads('empty_handles', 'fn worker(n int) int {
	return n
}

fn main() {
	mut threads := []thread int{len: 3}
	threads[1] = spawn worker(7)
	threads << spawn worker(9)
	println(threads.wait())
}
', [...arm64_threads_flags, '-gc', 'none'])
		assert output == '[0, 7, 0, 9]'
	}
}

const arm64_workers_program = "import v.workers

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

fn check_pool() {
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

struct Table {
mut:
	ptrs &voidptr = unsafe { nil }
}

fn address_of(p voidptr) u64 {
	return u64(p)
}

fn check_voidptr_field() {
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

fn main() {
	match arguments()[1] {
		'pool' { check_pool() }
		'voidptr_field' { check_voidptr_field() }
		else { panic('unknown case') }
	}
}
"

fn run_arm64_worker_case(name string) string {
	return run_arm64_threads('workers', arm64_workers_program, arm64_threads_flags, name)
}

fn test_worker_pool_runs_on_threads() {
	$if macos && arm64 {
		output := run_arm64_worker_case('pool')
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
", [...arm64_threads_flags, '-prealloc'])
		assert output == 'bad 0'
	}
}

// `free(table.ptrs)` releases the table, not its first entry.
fn test_pointer_to_pointer_field_goes_by_value_to_voidptr() {
	$if macos && arm64 {
		output := run_arm64_worker_case('voidptr_field')
		assert output == 'true\nfreed'
	}
}
