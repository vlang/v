// Vlibc freestanding regression tests for amd64 and arm64 Linux.
import os
import v.tests.testdata.c_compiler_choices

const vexe = @VEXE
const vlibc_os_file_operations = $embed_file('testdata/vlibc_os_file_operations.vv')

const vlibc_program = "import os

const child_exit_delay_ns = 5_000_000

struct State {
mut:
	mutex VlibcMutex
	cond VlibcCond
	count u32
	done [2]u32
}

struct Work {
	index int
mut:
	state &State
}

fn worker(arg u64) {
	assert !os.is_main_thread()
	mut work := unsafe { &Work(arg) }
	for _ in 0 .. 10000 {
		vlibc_mutex_lock(mut work.state.mutex)
		work.state.count++
		vlibc_mutex_unlock(mut work.state.mutex)
		vlibc_cond_signal(mut work.state.cond)
	}
	vlibc_store_u32(&work.state.done[work.index], u32(work.index + 1))
}

fn check(e VlibcErrno) {
	if e != .enoerror { exit(80) }
}

fn main() {
	if os.args[1] == '--os-files' {
		check_vlibc_os_files(os.args[2..])!
		return
	}
	println(@CCOMPILER)
	assert os.is_main_thread()
	mut words := [u32(0x11223344), u32(0), u32(0xaabbccdd), u32(0)]!
	vlibc_store_u32(&words[1], 7)
	assert words[0] == 0x11223344 && words[2] == 0xaabbccdd
	assert vlibc_load_u32(&words[1]) == 7
	assert !vlibc_cas_u32(&words[1], 8, 9) && words[1] == 7
	assert vlibc_cas_u32(&words[1], 7, 9) && words[1] == 9
	assert words[0] == 0x11223344 && words[2] == 0xaabbccdd
	mut state := State{mutex: vlibc_mutex_init(), cond: vlibc_cond_init()}
	first := Work{state: &state, index: 0}
	second := Work{state: &state, index: 1}
	// Keep count at zero until the first condition wait releases the mutex.
	vlibc_mutex_lock(mut state.mutex)
	mut one, e1 := vlibc_thread_spawn(worker, u64(&first))
	check(e1)
	mut two, e2 := vlibc_thread_spawn(worker, u64(&second))
	check(e2)
	for state.count < 20000 {
		vlibc_cond_wait(mut state.cond, mut state.mutex)
	}
	vlibc_mutex_unlock(mut state.mutex)
	check(vlibc_thread_join(mut one))
	check(vlibc_thread_join(mut two))
	assert state.count == 20000
	assert vlibc_load_u32(&state.cond.seq) == 20000
	assert state.done[0] == 1 && state.done[1] == 2
	check(vlibc_thread_join(mut one))
	println('threads and atomics ok')

	pipe, pe := vlibc_pipe()
	check(pe)
	assert pipe[0] != pipe[1] && pipe[0] > 2 && pipe[1] > 2
	n, we := vlibc_sys_write(i64(pipe[1]), c'hello', 5)
	check(we)
	assert n == 5
	mut bytes := [5]u8{}
	r, re := vlibc_sys_read(i64(pipe[0]), &bytes[0], 5)
	check(re)
	assert r == 5 && bytes[0] == 104 && bytes[4] == 111
	_, nonblocking := vlibc_sys_fcntl(i64(pipe[0]), 4, 0x800)
	check(nonblocking)
	_, partial_write := vlibc_sys_write(i64(pipe[1]), c'part', 4)
	check(partial_write)
	partial, partial_error := vlibc_read_all(i64(pipe[0]))
	assert partial.bytestr() == 'part' && partial_error == .eagain
	empty, invalid_read := vlibc_read_all(-1)
	assert empty.len == 0 && invalid_read == .ebadf
	duplicated, de := vlibc_dup2(pipe[0], 100)
	check(de)
	assert duplicated == 100
	same, se := vlibc_dup2(100, 100)
	check(se)
	assert same == 100
	check(vlibc_close(100))
	_, invalid := vlibc_dup2(100, 100)
	assert invalid == .ebadf
	check(vlibc_close(i64(pipe[0])))
	check(vlibc_close(i64(pipe[1])))
	pair, pse := vlibc_socketpair(1, 1, 0)
	check(pse)
	assert pair[0] != pair[1] && pair[0] > 2 && pair[1] > 2
	check(vlibc_close(i64(pair[0])))
	check(vlibc_close(i64(pair[1])))
	address := vlibc_parse_ipv4('127.0.0.1')
	assert unsafe { (&u8(&address))[0] } == 127
	println('descriptors and network order ok')

	child := vlibc_fork()
	assert child >= 0
	if child == 0 {
		vlibc_sleep_ns(child_exit_delay_ns)
		exit(7)
	}
	mut status := i32(0)
	waited, ee := vlibc_sys_wait4(child, &status, 0, unsafe { nil })
	check(ee)
	assert waited == child && status == (7 << 8)
	other := vlibc_fork()
	assert other >= 0
	if other == 0 {
		vlibc_sleep_ns(child_exit_delay_ns)
		exit(9)
	}
	wp, wpe := vlibc_waitpid(other)
	check(wpe)
	assert wp == other
	_, no_child := vlibc_sys_wait4(other, &status, 1, unsafe { nil })
	assert no_child == .echild
	println('waitpid and status ok')

	path := arguments()[1]
	check(vlibc_write_file(path, 'hello'.bytes()))
	data, fe := vlibc_read_file(path)
	check(fe)
	assert data.bytestr() == 'hello'
	file_link, file_link_error := vlibc_stat(arguments()[2] + '/file_link')
	check(file_link_error)
	assert file_link.mode & 0xf000 == 0x8000 && file_link.size == 5
	dir_link, dir_link_error := vlibc_stat(arguments()[2] + '/dir_link')
	check(dir_link_error)
	assert dir_link.mode & 0xf000 == 0x4000
	_, dangling_error := vlibc_stat(arguments()[2] + '/dangling_link')
	assert dangling_error == .enoent
	names, le := vlibc_list_dir(arguments()[2])
	check(le)
	assert names.contains('fixture.txt')
	println('file=hello')
	exit(0)
}
"

fn test_vlibc_freestanding() {
	$if !linux {
		return
	}
	$if !amd64 && !arm64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'vlibc_linux_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, vlibc_program + vlibc_os_file_operations.to_string())!
	os.symlink('fixture.txt', os.join_path(root, 'file_link'))!
	os.symlink('.', os.join_path(root, 'dir_link'))!
	os.symlink('missing.txt', os.join_path(root, 'dangling_link'))!
	// The inherited builds already cover a leading, unambiguous -cc in VFLAGS.
	vflags := os.split_args(os.getenv('VFLAGS')) or { []string{} }
	inherited_cc := if vflags.len >= 2 && vflags[0] == '-cc'
		&& !vflags[2..].any(it == '-cc' || it.starts_with('-cc=')) {
		vflags[1]
	} else {
		''
	}
	mut compilers := ['']
	for cc in ['gcc', 'clang'].filter(it != inherited_cc) {
		if _ := os.find_abs_path_of_executable(cc) { compilers << cc }
	}
	mut compiler_args := [vexe, '-nocache', '-freestanding', '-d', 'vlibc']
	job := os.getenv('GITHUB_JOB')
	msan_job := job == 'sanitize-memory-clang'
	asan_job := job == 'sanitize-address-clang-without-gc'
	asan_glibc := $if glibc ? { asan_job } $else { false }
	if msan_job || asan_glibc {
		// Use the Ubuntu shard's host libc define for the compiler probes.
		compiler_args << '-glibc'
	}
	for optimized in [false, true] {
		mut default_cc := ''
		for cc in compilers {
			if c_compiler_choices.matches_default(default_cc, cc) {
				continue
			}
			name := if cc == '' { 'default' } else { cc }
			exe := os.join_path(root, 'main_${name}_${optimized}')
			mut args := compiler_args.clone()
			if cc != '' { args << ['-cc', cc] }
			if optimized {
				args << '-prod'
				if msan_job || asan_job {
					// Keep the atomic and threading checks under native optimization.
					args << ['-cflags', '-O2']
				}
			}
			args << ['-o', exe, source]
			build := os.exec(args)
			assert build.exit_code == 0, '${name} prod=${optimized}: ${build.output}'
			run := os.exec([exe, os.join_path(root, 'fixture.txt'), root])
			assert run.exit_code == 0, '${name} prod=${optimized}: ${run.output}'
			compiler, output := run.output.split_once('\n') or { panic(run.output) }
			assert output == 'threads and atomics ok\ndescriptors and network order ok\nwaitpid and status ok\nfile=hello\n', run.output
			if cc == '' {
				default_cc = compiler
				check_os_files(root, exe)!
			}
		}
	}
}

// Check the freestanding os paths in a fresh process with the default compiler.
fn check_os_files(root string, exe string) ! {
	dir := os.join_path(root, 'os_files')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'data.bin')
	missing := os.join_path(dir, 'missing')
	link := os.join_path(dir, 'link')
	os.symlink(path, link)!
	run := os.exec(['/bin/sh', '-c', 'umask 0; exec "$@"', 'sh', exe, '--os-files', path, missing,
		link, os.getwd(), os.hostname()!])
	assert run.exit_code == 0, run.output
	assert run.output == 'file operations ok\n', run.output
	assert os.stat(path)!.mode & 0o777 == 0o666
}
