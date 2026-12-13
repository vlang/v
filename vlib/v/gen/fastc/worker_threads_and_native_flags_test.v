import os
import v.cmdexec

const native_flags_compiler_env = {
	'VFLAGS':  ''
	'VOSARGS': ''
}

fn test_fastc_prealloc_arena_is_separate_for_worker_threads() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_native_tls_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), r'module main
fn arena_root() uint {
	values := []int{len: 64}
	assert values.len == 64
	return uint(g_memory_block)
}

fn main() {
	main_root := arena_root()
	first := spawn arena_root()
	second := spawn arena_root()
	assert main_root != 0
	first_root := first.wait()
	second_root := second.wait()
	assert first_root != 0 && first_root != main_root
	assert second_root != 0 && second_root != main_root
	println("separate arenas")
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-enable-globals', '-prealloc',
		'-o', program, root], '', native_flags_compiler_env)
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'separate arenas', run.output
}

fn test_fastc_backtrace_symbols_accept_erased_frames() {
	$if !macos && !(linux && glibc) {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_backtrace_headers_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.c.v'), r'module main
fn main() {
	mut frames := [8]voidptr{}
	count := C.backtrace(&frames[0], 8)
	assert count > 0
	symbols := C.backtrace_symbols(voidptr(&frames[0]), count)
	assert symbols != unsafe { nil }
	C.free(symbols)
	println("backtrace preserved")
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-enable-globals', '-gc', 'none',
		'-no-prealloc', '-nocache', '-o', program, root], '', native_flags_compiler_env)
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'backtrace preserved'
}

// `v.workers` holds a `C.pthread_t` by value. With the real builtin, the Boehm GC
// bindings declare `C.pthread_t` too; every declaration must say `@[typedef]`, or
// FastC spells the field `struct pthread_t` and the C compiler refuses the
// incomplete type. The program starts no pool, so it checks the declarations only.
// The outer VFLAGS are cleared and the Boehm GC is named: `-cc gcc` stops FastC,
// and `-gc none` leaves out the file the test is about.
fn test_fastc_real_builtin_builds_a_program_that_imports_v_workers() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_pthread_typedef_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, "import v.workers\n\nfn main() {\n\tworkers.limit_pool_size(2)\n\tprintln('pool limit set')\n}\n") or {
		panic(err)
	}
	program := os.join_path(root, 'main')
	compiled := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-d', 'fastc_real_builtin',
		'-gc', 'boehm', '-nocache', '-o', program, source], root, {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert compiled.exit_code == 0, compiled.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output == 'pool limit set\n', run.output
}
