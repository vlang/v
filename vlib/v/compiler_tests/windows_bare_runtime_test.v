import os

// The Windows bare runtime builds a console executable without CRT startup:
// kernel32 is its only import, argv comes from the PEB, and the exit code is
// wmain's result. The C entry point is v_windows_entry (see startup.v).
fn test_windows_freestanding_hello_runs() {
	$if !windows {
		return
	}
	$if !amd64 {
		return
	}
	cc := os.find_abs_path_of_executable('gcc') or { return }
	root := os.join_path(os.vtmp_dir(), 'windows_bare_hello_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, "import os

fn main() {
	println('hello')
	println(os.args[0].ends_with('main.exe'))
	exit(7)
}
")!
	executable := os.join_path(root, 'main.exe')
	build := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-freestanding', '-cc', cc, '-o',
		executable, source])
	assert build.exit_code == 0, build.output
	run := os.exec([executable])
	assert run.exit_code == 7, run.output
	assert run.output == 'hello\ntrue\n', run.output
}

// The bare os surface over the Win32-backed bf_* calls: directory listing,
// file creation, readlink of a reparse point, and chmod's read-only bit.
fn test_windows_freestanding_os_ls_and_readlink_runs() {
	$if !windows {
		return
	}
	$if !amd64 {
		return
	}
	cc := os.find_abs_path_of_executable('gcc') or { return }
	root := os.join_path(os.vtmp_dir(), 'windows_bare_os_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	work := os.join_path(root, 'work')
	os.mkdir(work)!
	os.write_file(os.join_path(work, 'alpha.txt'), 'alpha')!
	os.write_file(os.join_path(work, 'beta.txt'), 'beta')!
	os.mkdir(os.join_path(work, 'sub'))!
	// A real symlink needs SeCreateSymbolicLinkPrivilege or Developer Mode; a
	// junction is an unprivileged reparse point, and readlink reads both.
	link := os.join_path(work, 'link')
	mut expected := 'alpha.txt'
	mut linked := true
	os.symlink('alpha.txt', link) or {
		expected = os.join_path(work, 'sub')
		linked = os.exec(['cmd', '/c', 'mklink', '/J', link, expected]).exit_code == 0
	}
	assert linked, 'could not create a symlink or a junction in ${work}'
	source := os.join_path(root, 'main.v')
	os.write_file(source, "import os
import time

fn main() {
	dir := os.args[1]
	mut entries := os.ls(dir)!
	entries.sort()
	println(entries.join(','))
	os.write_file(os.join_path(dir, 'gamma.txt'), 'gamma')!
	os.mkdir(os.join_path(dir, 'newdir'))!
	mut again := os.ls(dir)!
	again.sort()
	println(again.join(','))
	alpha := os.join_path(dir, 'alpha.txt')
	mut appender := os.open_file(alpha, 'a+')!
	appender.seek(0, .start)!
	mut prefix := []u8{len: 5}
	assert appender.read(mut prefix)! == 5
	assert prefix.bytestr() == 'alpha'
	appender.seek(0, .start)!
	appender.write_string('!')!
	appender.close()
	assert os.read_file(alpha)! == 'alpha!'
	os.chmod(alpha, 0o444)!
	attrs := os.stat(alpha)!
	assert attrs.mode & 0o200 == 0
	created := os.join_path(dir, 'created.txt')
	mut readonly := os.open_file(created, 'w', 0o444)!
	readonly.close()
	created_attrs := os.stat(created)!
	assert created_attrs.mode & 0o200 == 0
	os.chmod(created, 0o644)!
	os.write_file(os.join_path(dir, 'alpha.txt'), 'x') or {
		println('readonly write: \${err.code()}')
	}
	os.chmod(os.join_path(dir, 'alpha.txt'), 0o644)!
	os.write_file(os.join_path(dir, 'alpha.txt'), 'alpha')!
	os.readlink(os.join_path(dir, 'alpha.txt')) or {
		println('readlink file: \${err.code()}')
	}
	mut f := os.open(os.join_path(dir, 'alpha.txt'))!
	println(os.fd_is_pending(f.fd))
	mut chunk := []u8{len: 5}
	f.read(mut chunk)!
	println(os.fd_is_pending(f.fd))
	f.close()
	if os.args.len > 2 {
		println(os.readlink(os.args[2])!)
	}
	renamed := os.join_path(dir, 'renamed')
	os.mkdir(os.join_path(dir, 'to_rename'))!
	os.rename(os.join_path(dir, 'to_rename'), renamed)!
	println('renamed: \${os.is_dir(renamed)}')
	println('pid: \${os.getpid() > 0}')
	println('ppid: \${os.getppid() > 0}')
	println('ppid differs: \${os.getppid() != os.getpid()}')
	println('size: \${os.file_size(os.join_path(dir, 'alpha.txt'))}')
	println('unix: \${time.unix_now() > 1}')
	println('ticks: \${time.ticks() > 0}')
	os.rmdir(renamed)!
	println('removed: \${!os.exists(renamed)}')
}
")!
	executable := os.join_path(root, 'main.exe')
	command := [@VEXE, '-no-retry-compilation', '-nocache', '-freestanding', '-cc', cc, '-o',
		executable, source]
	build := os.exec(command)
	assert build.exit_code == 0, build.output
	run := os.exec([executable, work, link])
	assert run.exit_code == 0, run.output
	lines := run.output.trim_space().split_into_lines()
	assert lines[0] == 'alpha.txt,beta.txt,link,sub', run.output
	assert lines[1] == 'alpha.txt,beta.txt,gamma.txt,link,newdir,sub', run.output
	assert lines[2] == 'readonly write: 13', run.output
	assert lines[3] == 'readlink file: 22', run.output
	assert lines[4] == 'true', run.output
	assert lines[5] == 'false', run.output
	assert lines[6] == expected, run.output
	assert lines[7] == 'renamed: true', run.output
	assert lines[8] == 'pid: true', run.output
	assert lines[9] == 'ppid: true', run.output
	assert lines[10] == 'ppid differs: true', run.output
	assert lines[11] == 'size: 5', run.output
	assert lines[12] == 'unix: true', run.output
	assert lines[13] == 'ticks: true', run.output
	assert lines[14] == 'removed: true', run.output
}

// The bare C qsort ABI sorts the caller's elements through its comparison
// callback, without a CRT implementation behind it.
fn test_windows_freestanding_qsort_runs() {
	$if !windows {
		return
	}
	$if !amd64 {
		return
	}
	cc := os.find_abs_path_of_executable('gcc') or { return }
	root := os.join_path(os.vtmp_dir(), 'windows_bare_qsort_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn C.qsort(voidptr, uint, uint, voidptr)

fn less(a &int, b &int) int {
	return *a - *b
}

fn main() {
	mut values := [5, 3, 9, 1, 7, 3]
	C.qsort(values.data, uint(values.len), uint(sizeof(int)), less)
	println(values)
	assert values == [1, 3, 3, 5, 7, 9]
}
')!
	executable := os.join_path(root, 'main.exe')
	build := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-freestanding', '-cc', cc, '-o',
		executable, source])
	assert build.exit_code == 0, build.output
	run := os.exec([executable])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '[1, 3, 3, 5, 7, 9]', run.output
}

fn read_le_u16(data []u8, offset int) u16 {
	return u16(data[offset]) | (u16(data[offset + 1]) << 8)
}

fn read_le_u32(data []u8, offset int) u32 {
	return u32(data[offset]) | (u32(data[offset + 1]) << 8) | (u32(data[offset + 2]) << 16) | (u32(data[offset + 3]) << 24)
}

// The bare runtime honors -subsystem windows: the PE header marks a GUI image
// and the process still runs V's own entry point.
fn test_windows_freestanding_gui_subsystem_runs() {
	$if !windows {
		return
	}
	$if !amd64 {
		return
	}
	cc := os.find_abs_path_of_executable('gcc') or { return }
	root := os.join_path(os.vtmp_dir(), 'windows_bare_gui_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() {
	exit(5)
}
')!
	executable := os.join_path(root, 'main.exe')
	build := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-freestanding', '-cc', cc,
		'-subsystem', 'windows', '-o', executable, source])
	assert build.exit_code == 0, build.output
	data := os.read_bytes(executable)!
	pe := int(read_le_u32(data, 0x3c))
	subsystem := read_le_u16(data, pe + 24 + 68)
	// IMAGE_SUBSYSTEM_WINDOWS_GUI; the console image is 3.
	assert subsystem == 2, 'subsystem ${subsystem}'
	run := os.exec([executable])
	assert run.exit_code == 5, run.output
}

// Process creation over CreateProcessW: the bare runtime starts a child,
// inherits its anonymous pipes and reads the exit code back.
fn test_windows_freestanding_process_runs() {
	$if !windows {
		return
	}
	$if !amd64 {
		return
	}
	cc := os.find_abs_path_of_executable('gcc') or { return }
	root := os.join_path(os.vtmp_dir(), 'windows_bare_process_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, "import os

fn main() {
	mut pair := [2]int{}
	assert bf_pipe(&pair[0]) == 0
	assert bf_close(pair[1]) == 0
	mut data := [1]u8{}
	n, code := bf_read(pair[0], &data[0], 1)
	assert n == 0 && code == 0
	assert bf_close(pair[0]) == 0
	result := os.exec(['cmd', '/c', 'echo bare-process'])
	println(result.output.trim_space())
	println(result.exit_code)
	failed := os.exec(['cmd', '/c', 'exit 3'])
	println(failed.exit_code)
}
")!
	executable := os.join_path(root, 'main.exe')
	build := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-freestanding', '-cc', cc, '-o',
		executable, source])
	assert build.exit_code == 0, build.output
	run := os.exec([executable])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == ['bare-process', '0', '3'], run.output
}

// Threads over CreateThread: spawned workers run, and joining returns their
// results through the bare thread runtime.
fn test_windows_freestanding_threads_run() {
	$if !windows {
		return
	}
	$if !amd64 {
		return
	}
	cc := os.find_abs_path_of_executable('gcc') or { return }
	root := os.join_path(os.vtmp_dir(), 'windows_bare_threads_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn C.GetCurrentProcess() voidptr
fn C.GetProcessHandleCount(process voidptr, count &u32) int

fn handle_count() u32 {
	mut count := u32(0)
	assert C.GetProcessHandleCount(C.GetCurrentProcess(), &count) != 0
	return count
}

fn work(id int) int {
	bf_set_last_errno(id)
	return bf_last_errno() * 2
}

fn main() {
	bf_set_last_errno(99)
	mut handles := []thread int{}
	for i in 0 .. 4 {
		handles << spawn work(i)
	}
	mut results := []int{}
	for h in handles {
		results << h.wait()
	}
	assert bf_last_errno() == 99
	before := handle_count()
	for i in 0 .. 12 {
		_ := ((spawn work(i)) != (spawn work(i + 1)))
	}
	for _ in 0 .. 1000 {
		if handle_count() <= before + 2 {
			break
		}
		bf_nanosleep(1)
	}
	assert handle_count() <= before + 2
	println(results)
}
')!
	executable := os.join_path(root, 'main.exe')
	build := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-freestanding', '-cc', cc, '-o',
		executable, source])
	assert build.exit_code == 0, build.output
	run := os.exec([executable])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '[0, 2, 4, 6]', run.output
}

// User-declared globals remain process-wide in the bare executable.
fn test_windows_freestanding_globals_run() {
	$if !windows {
		return
	}
	$if !amd64 {
		return
	}
	cc := os.find_abs_path_of_executable('gcc') or { return }
	root := os.join_path(os.vtmp_dir(), 'windows_bare_globals_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, '__global counter int

fn bump() {
	counter++
}

fn main() {
	bump()
	bump()
	println(counter)
}
')!
	executable := os.join_path(root, 'main.exe')
	build := os.exec([@VEXE, '-enable-globals', '-no-retry-compilation', '-nocache', '-freestanding',
		'-cc', cc, '-o', executable, source])
	assert build.exit_code == 0, build.output
	run := os.exec([executable])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '2', run.output
}

// Test both kinds of insufficient cwd buffer with a non-ASCII directory.
// SetEnvironmentVariableW also lets this child distinguish empty from absent
// without changing the test runner's environment.
fn test_windows_freestanding_cwd_and_environment() {
	$if !windows || !amd64 {
		return
	}
	cc := os.find_abs_path_of_executable('gcc') or { return }
	root := os.join_path(os.vtmp_dir(), 'windows_bare_cwd_${os.getpid()}')
	work := os.join_path(root, 'δδδδ')
	os.mkdir_all(work)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, "import os

fn C.SetEnvironmentVariableW(name &u16, value &u16) int

fn main() {
	os.chdir(os.args[1])!
	wd := os.getwd()
	assert wd.ends_with('δδδδ')
	mut buf := []u8{len: wd.len + 1, init: 42}
	for capacity in [1, wd.len] {
		n, code := bf_getcwd(unsafe { &buf[0] }, capacity)
		assert n == -1 && code == 34
		assert buf[0] == 42
	}
	n, code := bf_getcwd(unsafe { &buf[0] }, buf.len)
	assert n == wd.len && code == 0
	assert buf[n] == 0 && buf[..n].bytestr() == wd
	name := 'V_Bare_Case_Test'.to_wide()
	long_value := 'λ'.repeat(256)
	assert C.SetEnvironmentVariableW(name, long_value.to_wide()) != 0
	assert os.getenv('V_BARE_CASE_TEST') == long_value
	assert C.SetEnvironmentVariableW(name, ''.to_wide()) != 0
	_ := os.getenv('V_BARE_CASE_TEST_MISSING')
	empty := os.getenv_opt('v_bare_case_test') or { panic('missing empty value') }
	assert empty == ''
	assert C.SetEnvironmentVariableW(name, unsafe { nil }) != 0
	if _ := os.getenv_opt('V_BARE_CASE_TEST') {
		panic('deleted variable still present')
	}
	println('ok')
}
")!
	executable := os.join_path(root, 'main.exe')
	build := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-freestanding', '-cc', cc, '-o',
		executable, source])
	assert build.exit_code == 0, build.output
	run := os.exec([executable, work])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}
