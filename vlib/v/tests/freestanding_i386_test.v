import os

const vexe = @VEXE

// i386 freestanding brings its own process entry, ELF32 TLS image and
// single-threaded sync shim. Generate C only, so the check runs on every host.
fn test_i386_freestanding_generates_its_own_runtime() {
	dir := os.join_path(os.vtmp_dir(), 'i386_freestanding_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, 'fn main() {\n\tprintln(1)\n}\n')!
	out := os.join_path(dir, 'main.c')
	res := os.exec([vexe, '-nocache', '-os', 'linux', '-arch', 'i386', '-freestanding', '-o', out,
		source])
	assert res.exit_code == 0, res.output
	code := os.read_file(out)!
	assert code.contains('globl _start'), code
	assert code.contains('call v_bare_tls_init'), code
}

// A custom bare implementation owns its entry point: the C backend must not
// emit a second `_start` beside it.
fn test_i386_custom_bare_startup_is_not_duplicated() {
	dir := os.join_path(os.vtmp_dir(), 'i386_custom_startup_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, 'fn main() {}\n')!
	out := os.join_path(dir, 'main.c')
	res := os.exec([vexe, '-nocache', '-os', 'linux', '-arch', 'i386', '-freestanding', '-d',
		'v_bare_no_startup', '-o', out, source])
	assert res.exit_code == 0, res.output
	code := os.read_file(out)!
	assert !code.contains('globl _start'), code
}

// The single-threaded shim and -fno-builtin must reach the C compiler of an
// i386 freestanding build. `-dump-c-flags` writes the flags before any C
// object is built, so the check works without an i386 toolchain.
fn test_i386_freestanding_passes_the_shim_and_no_builtin_to_cc() {
	dir := os.join_path(os.vtmp_dir(), 'i386_freestanding_flags_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, 'fn main() {\n\tprintln(1)\n}\n')!
	flags_file := os.join_path(dir, 'flags.txt')
	os.exec([vexe, '-nocache', '-dump-c-flags', flags_file, '-os', 'linux', '-arch', 'i386',
		'-freestanding', '-o', os.join_path(dir, 'main.c'), source])
	flags := os.read_file(flags_file)!
	assert flags.contains('pthread_i386_abi.c'), flags
	assert flags.split_into_lines().contains('-fno-builtin'), flags
}

// spawn on i386 must lower to the bare thread runtime, not the
// unsupported-runtime #error. Generate C only, so the check runs on every host.
fn test_i386_freestanding_spawn_uses_the_bare_thread_runtime() {
	dir := os.join_path(os.vtmp_dir(), 'i386_freestanding_spawn_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, 'fn work(n int) int {\n\treturn n\n}\n\nfn main() {\n\tt := spawn work(1)\n\tprintln(t.wait())\n}\n')!
	out := os.join_path(dir, 'main.c')
	res := os.exec([vexe, '-nocache', '-os', 'linux', '-arch', 'i386', '-freestanding', '-o', out,
		source])
	assert res.exit_code == 0, res.output
	code := os.read_file(out)!
	assert !code.contains('V spawn is unsupported'), code
	assert code.contains('v_bare_thread_create'), code
}

// The i386 time shims use the native 32-bit ABI; the probe only needs them to
// sleep and tick. Running needs an i386 Linux toolchain, so the check is
// skipped on hosts without one.
fn test_i386_freestanding_time_shims_sleep_and_tick() {
	$if !linux || !(amd64 || i386) {
		eprintln('skipping: needs an x86 Linux host')
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'i386_freestanding_time_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	probe := os.join_path(dir, 'probe.c')
	os.write_file(probe, '#include <time.h>\nint main(void) { struct timespec ts; return clock_gettime(CLOCK_MONOTONIC, &ts); }\n')!
	if os.exec(['cc', '-m32', '-o', os.join_path(dir, 'probe'), probe]).exit_code != 0 {
		eprintln('skipping: no i386 C toolchain (cc -m32)')
		return
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, 'import time

fn main() {
	sw := time.new_stopwatch()
	time.sleep(30 * time.millisecond)
	elapsed := sw.elapsed()
	println(elapsed >= 30 * time.millisecond && elapsed < 5 * time.second)
	a := time.sys_mono_now()
	time.sleep(2 * time.millisecond)
	b := time.sys_mono_now()
	println(b > a && b - a < 5_000_000_000)
	println(time.unix(1700000000).local().unix() == 1700000000)
}
')!
	exe := os.join_path(dir, 'main')
	build := os.exec([vexe, '-nocache', '-cc', 'cc', '-os', 'linux', '-arch', 'i386', '-freestanding',
		'-o', exe, source])
	assert build.exit_code == 0, build.output
	run := os.exec([exe])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'true\ntrue\ntrue', run.output
}

// spawn, channels and the futex sync shim must actually run on i386. Like the
// time test, this needs an i386 Linux toolchain and is skipped without one.
fn test_i386_freestanding_threads_run_when_the_toolchain_exists() {
	$if !linux || !(amd64 || i386) {
		eprintln('skipping: needs an x86 Linux host')
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'i386_freestanding_threads_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	probe := os.join_path(dir, 'probe.c')
	os.write_file(probe, 'int main(void) { return 0; }\n')!
	if os.exec(['cc', '-m32', '-o', os.join_path(dir, 'probe'), probe]).exit_code != 0 {
		eprintln('skipping: no i386 C toolchain (cc -m32)')
		return
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, 'import sync
import time

__global busy int

fn worker(mutex &sync.Mutex) int {
	mut violations := 0
	for _ in 0 .. 50 {
		mutex.lock()
		if busy != 0 {
			violations++
		}
		busy = 1
		time.sleep(1 * time.millisecond)
		busy = 0
		mutex.unlock()
	}
	return violations
}

fn sender(ch chan int) {
	ch <- 42
}

fn main() {
	mutex := &sync.Mutex{}
	mut tasks := []thread int{}
	for _ in 0 .. 3 {
		tasks << spawn worker(mutex)
	}
	values := tasks.wait()
	mut violations := 0
	for value in values {
		violations += value
	}
	println(violations)
	ch := chan int{cap: 1}
	spawn sender(ch)
	println(<-ch)
}
')!
	exe := os.join_path(dir, 'main')
	build := os.exec([vexe, '-nocache', '-enable-globals', '-cc', 'cc', '-os', 'linux', '-arch',
		'i386', '-freestanding', '-o', exe, source])
	assert build.exit_code == 0, build.output
	run := os.exec([exe])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '0\n42', run.output
}
