module main

import os
import v.cmdexec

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

fn test_arm64_reports_unresolved_c_constants() {
	$if macos && arm64 {
		root := os.join_path(os.vtmp_dir(), 'arm64_c_constants_${os.getpid()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path(root, 'main.c.v')
		output := os.join_path(root, 'main')
		for name in ['THIS_MACRO_DOES_NOT_EXIST', 'HEADER_DEFINED_MACRO'] {
			for code in [
				'fn main() { println(int(C.${name})) }',
				'const number = int(C.${name})\nfn main() { println(number) }',
			] {
				os.write_file(source, code)!
				result := cmdexec.run(@VEXE, ['-b', 'arm64', '-o', output, source])
				assert result.exit_code == 1, result.output
				assert result.output.count('cannot resolve C constant `C.${name}`') == 1, result.output
				assert !os.exists(output)
			}
		}
		os.write_file(source, 'fn unused() { println(int(C.UNUSED_MACRO)) }
fn C.getpid() int
fn main() {
    println([int(C.F_SETFD), int(C.FD_CLOEXEC), int(C.SIGKILL), int(C.SIGTERM)])
    assert C.getpid() > 0
}
')!
		compiled := cmdexec.run(@VEXE, ['-b', 'arm64', '-o', output, source])
		assert compiled.exit_code == 0, compiled.output
		run := cmdexec.run(output, []string{})
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '[2, 1, 9, 15]', run.output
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
		root := os.join_path(os.vtmp_dir(), 'arm64_pointer_constants_${os.getpid()}')
		os.mkdir_all(root)!
		defer { os.rmdir_all(root) or {} }
		source := os.join_path(root, 'main.c.v')
		output := os.join_path(root, 'main')
		os.write_file(source, '#define POINTER_SENTINEL ((void*)-42)
#define FLOAT_CONSTANT 3.125
#define UNSIGNED_CONSTANT 18446744073709551615ULL
fn main() {
	assert voidptr(C.SIG_ERR) == voidptr(-1)
	assert voidptr(C.SIG_DFL) == voidptr(0)
	assert voidptr(C.SIG_IGN) == voidptr(1)
	assert voidptr(C.POINTER_SENTINEL) == voidptr(-42)
	assert f64(C.FLOAT_CONSTANT) == 3.125
	assert u64(C.UNSIGNED_CONSTANT) == u64(18446744073709551615)
	println("pointer and arithmetic constants")
}
')!
		compiled := cmdexec.run(@VEXE, ['-b', 'arm64', '-o', output, source])
		assert compiled.exit_code == 0, compiled.output
		run := cmdexec.run(output, []string{})
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'pointer and arithmetic constants', run.output
		for address in ['(&puts)', '"text"'] {
			os.write_file(source, '#define RELOCATED_POINTER ${address}
fn main() { println(u64(C.RELOCATED_POINTER)) }
')!
			unresolved := cmdexec.run(@VEXE, ['-b', 'arm64', '-o', output, source])
			assert unresolved.exit_code == 1, unresolved.output
			assert unresolved.output.contains('cannot resolve C constant `C.RELOCATED_POINTER`'), unresolved.output
		}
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
fn __v3_internal_symbol_libc_sync(settings Settings) int { return settings.value + 7 }
fn __v3_internal_symbol_libc_syncfs(fd int) int { return fd + 8 }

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
 assert __v3_internal_symbol_libc_sync(settings) == 47
 assert __v3_internal_symbol_libc_syncfs(40) == 48
 assert invoke_sync(sync, settings) == 41
 assert invoke_syncfs(syncfs, 40) == 42
 assert invoke_sync(v_sync, settings) == 43
 assert invoke_syncfs(v_syncfs, 40) == 44
 assert invoke_sync(main__sync, settings) == 45
 assert invoke_syncfs(main__syncfs, 40) == 46
 assert invoke_sync(__v3_internal_symbol_libc_sync, settings) == 47
 assert invoke_syncfs(__v3_internal_symbol_libc_syncfs, 40) == 48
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
	assert code.contains(' __v3_internal_symbol_libc_sync(')
	assert code.contains(' __v3_internal_symbol_libc_syncfs(')
	assert code.contains(' __v3_internal_symbol_source___v3_internal_symbol_libc_sync(')
	assert code.contains(' __v3_internal_symbol_source___v3_internal_symbol_libc_syncfs(')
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
	assert explicit_code.contains(' __v3_internal_symbol_libc_sync(')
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
	root := os.join_path(os.vtmp_dir(), 'v3_workers_prototypes_${os.getpid()}')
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
	for name in ['v3_pthread_zero', 'v3_pthread_create', 'v3_pthread_is_current'] {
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
