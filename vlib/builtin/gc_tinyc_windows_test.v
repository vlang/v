import os
import time
import v.cmdexec

fn test_windows_tinyc_precise_gc_build_uses_selected_object_and_counts_allocations() ! {
	compiler := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	if !os.is_file(compiler) {
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'gc_windows_tinyc_runtime_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.c.v')
	os.write_file(source, '#include <gc.h>
fn C.GC_get_total_bytes() uint
fn main() {
 mut retained := [][]u8{cap: 128}
 for i in 0 .. 128 {
  before := C.GC_get_total_bytes()
  mut data := []u8{len: 16}
  data[0] = u8(i)
  after := C.GC_get_total_bytes()
  assert after >= before + 16
  retained << data
 }
 for i, data in retained {
  assert data[0] == u8(i)
 }
}
')!
	flags_file := os.join_path(dir, 'flags.txt')
	program := os.join_path(dir, 'precise.exe')
	compiled := cmdexec.run(@VEXE, ['-no-retry-compilation', '-cc', compiler, '-gc', 'boehm', '-d',
		'no_gc_thread_local_alloc', '-dump-c-flags', flags_file, '-o', program, source])
	assert compiled.exit_code == 0, compiled.output
	flags := os.read_file(flags_file)!
	assert flags.contains('gc_tinyc_windows_o_'), flags
	assert !flags.contains('libgc.a'), flags
	assert !flags.contains('THREAD_LOCAL_ALLOC'), flags
	assert !flags.contains('GC_BUILTIN_ATOMIC'), flags
	ran := cmdexec.run(program, [])
	assert ran.exit_code == 0, ran.output
}

// The collector must not ask the C runtime for memory while other threads are stopped: one of
// them may hold the heap lock (#31518). A thread's first collection used to do so, through
// `signal()`. Here fresh threads collect while the main thread is busy in `calloc` and `free`.
fn test_windows_tinyc_first_collection_of_a_thread_does_not_wait_for_the_c_heap() ! {
	compiler := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	if !os.is_file(compiler) {
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'gc_windows_tinyc_threads_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.c.v')
	os.write_file(source, 'import os
fn collector() {
 gc_collect()
}
fn main() {
 for _ in 0 .. 40 {
  mut threads := []thread{}
  for _ in 0 .. 4 {
   threads << spawn collector()
  }
  for _ in 0 .. 3000 {
   p := unsafe { C.calloc(1, 40000) }
   unsafe { C.free(p) }
  }
  threads.wait()
 }
 os.write_file(os.args[1], "finished")!
}
')!
	program := os.join_path(dir, 'threads.exe')
	compiled := cmdexec.run(@VEXE, ['-no-retry-compilation', '-cc', compiler, '-gc', 'boehm', '-o',
		program, source])
	assert compiled.exit_code == 0, compiled.output
	marker := os.join_path(dir, 'finished.txt')
	mut child := os.new_process(program)
	child.set_args([marker])
	child.run()
	// The program takes a few seconds. A waiting collector never finishes, so stop it and fail.
	deadline := time.now().add(120 * time.second)
	for child.is_alive() && time.now() < deadline {
		time.sleep(100 * time.millisecond)
	}
	waits_for_ever := child.is_alive()
	if waits_for_ever {
		child.signal_kill()
	}
	child.wait()
	exit_code := child.code
	child.close()
	assert !waits_for_ever, 'the program did not finish in 120 seconds'
	assert exit_code == 0
	assert os.read_file(marker)! == 'finished'
}

// Collector messages go to stderr, as on Linux and macOS, or to the file that `GC_LOG_FILE`
// names. The prebuilt archive wrote them to a `.gc.log` file beside the program instead.
fn test_windows_tinyc_leak_report_goes_to_stderr_or_to_the_chosen_file() ! {
	compiler := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	if !os.is_file(compiler) {
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'gc_windows_tinyc_leak_report_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.v')
	os.write_file(source, 'fn main() {
 for _ in 0 .. 20 {
  p := unsafe { malloc(4321) }
  _ = p
 }
 println("done")
}
')!
	program := os.join_path(dir, 'leaks.exe')
	compiled := cmdexec.run(@VEXE, ['-no-retry-compilation', '-cc', compiler, '-gc', 'boehm_leak',
		'-o', program, source])
	assert compiled.exit_code == 0, compiled.output
	mut env := os.environ()
	for key in env.keys() {
		if key.to_upper() == 'GC_LOG_FILE' {
			env.delete(key)
		}
	}
	on_stderr := stderr_of(program, env)!
	assert on_stderr.contains('leaked object'), on_stderr
	assert os.ls(dir)!.filter(it.ends_with('.log')) == []
	chosen := os.join_path(dir, 'chosen.log')
	env['GC_LOG_FILE'] = chosen
	redirected := stderr_of(program, env)!
	assert !redirected.contains('leaked object'), redirected
	assert os.read_file(chosen)!.contains('leaked object')
}

fn stderr_of(program string, env map[string]string) !string {
	mut child := os.new_process(program)
	child.set_environment(env)
	child.set_redirect_stdio()
	child.run()
	text := child.stderr_slurp()
	child.wait()
	exit_code := child.code
	child.close()
	if exit_code != 0 {
		return error('${program} exited with ${exit_code}: ${text}')
	}
	return text
}
