// A `-syscalls` program links libc, but its os module takes the raw-syscall
// routes of vlib/builtin/linux_bare. The routes are verified on Linux only.
import os
import v.cmdexec

const vexe = @VEXE

const permission_writers = "fn write_file(path string, writer string) ! {
	match writer {
		'text' { os.write_file(path, 'written')! }
		'bytes' { os.write_bytes(path, [u8(1), 0, 2])! }
		'empty' { os.write_file(path, '')! }
		'create' {
			mut file := os.create(path)!
			file.close()
		}
		else { assert false }
	}
}

fn write_files(dir string, writers []string) ! {
	for writer in writers {
		write_file(os.join_path(dir, 'new_\${writer}'), writer)!
		write_file(os.join_path(dir, 'existing_\${writer}'), writer)!
	}
}
"

const syscalls_program = "import os

${permission_writers}
fn main() {
	if os.args.len > 2 {
		write_files(os.args[1], os.args[2..])!
		return
	}
	if os.args[1] == '--stdin' {
		println(input_character())
		print(os.get_raw_line())
		print(os.get_raw_line())
		return
	}
	dir := os.args[1]
	path := os.join_path(dir, 'data.txt')
	os.write_file(path, 'abc') or { panic(err) }
	text := os.read_file(path) or { panic(err) }
	println(text)
	println(os.file_size(path))
	println(os.exists(path))
	cwd := os.getwd()
	assert !cwd.contains('\\0')
	println(os.getenv('SYSCALLS_TEST_VALUE'))
}
"

// test_syscalls_program_runs_os_on_raw_syscalls builds the program with the
// default C compiler and with each of gcc and clang that is installed, then runs it.
// The default build also checks stdin buffering and syscall file permissions.
fn test_syscalls_program_runs_os_on_raw_syscalls() {
	$if !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'syscalls_os_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, syscalls_program)!
	mut compilers := ['']
	for cc in ['gcc', 'clang'] {
		if _ := os.find_abs_path_of_executable(cc) {
			compilers << cc
		}
	}
	environment := {
		'SYSCALLS_TEST_VALUE': 'ok'
	}
	for cc in compilers {
		name := if cc == '' { 'default' } else { cc }
		exe := os.join_path(root, 'main_${name}')
		mut args := [vexe, '-nocache', '-syscalls']
		if cc != '' {
			args << ['-cc', cc]
		}
		args << ['-o', exe, source]
		build := os.exec(args)
		assert build.exit_code == 0, '${name}: ${build.output}'
		run := cmdexec.run_in_merged_with_env(exe, [root], '', environment)
		assert run.exit_code == 0, '${name}: ${run.output}'
		assert run.output == 'abc\n3\ntrue\nok\n', '${name}: ${run.output}'
		if cc == '' {
			stdin_run := cmdexec.run_in_merged_with_env('sh', ['-c', 'printf "abc\\nde\\nrest" | "$@"',
				'sh', exe, '--stdin'], '', environment)
			assert stdin_run.exit_code == 0, stdin_run.output
			assert stdin_run.output == '97\nbc\nde\n', stdin_run.output
			$if amd64 || arm64 {
				assert_file_writes_respect_permissions(root, exe, 'syscalls')!
			}
		}
	}
}

fn test_file_writes_respect_umask_and_preserve_existing_permissions() {
	$if !linux {
		return
	}
	$if !amd64 && !arm64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'syscall_file_permissions_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, "import os

${permission_writers}
fn main() {
	write_files(os.args[1], os.args[2..])!
}
")!

	for mode in ['hosted', 'freestanding'] {
		exe := os.join_path(root, mode)
		mut args := [vexe, '-no-retry-compilation', '-nocache', '-gc', 'none']
		if mode != 'hosted' {
			args << '-${mode}'
			// TinyCC has inline assembly only for x86, and retries are disabled above.
			$if arm64 {
				args << ['-cc', 'cc']
			}
		}
		args << ['-o', exe, source]
		build := os.exec(args)
		assert build.exit_code == 0, '${mode}: ${build.output}'
		assert_file_writes_respect_permissions(root, exe, mode)!
	}
}

fn assert_file_writes_respect_permissions(root string, exe string, mode string) ! {
	writers := ['text', 'bytes', 'empty', 'create']
	for mask in [0o000, 0o022, 0o077] {
		dir := os.join_path(root, '${mode}_${mask:o}')
		os.mkdir_all(dir)!
		for writer in writers {
			existing := os.join_path(dir, 'existing_${writer}')
			os.write_file(existing, 'previous longer contents')!
			os.chmod(existing, 0o640)!
		}
		// All writes inherit the same umask, with separate files for each case.
		result := os.exec(['/bin/sh', '-c', 'umask ${mask:o}; exec "$@"', 'sh', exe, dir, ...writers])
		assert result.exit_code == 0, '${mode}/${mask:o}: ${result.output}'
		for writer in writers {
			context := '${mode}/${writer}/${mask:o}'
			created := os.join_path(dir, 'new_${writer}')
			existing := os.join_path(dir, 'existing_${writer}')
			permissions := os.stat(created)!.mode & 0o777
			assert permissions == (0o666 & ~mask), '${context}: ${permissions:o}'
			expected := match writer {
				'text' { 'written'.bytes() }
				'bytes' { [u8(1), 0, 2] }
				else { []u8{} }
			}
			assert os.read_bytes(created)! == expected, context
			// Truncation must keep existing permissions under every umask.
			assert os.stat(existing)!.mode & 0o777 == 0o640, context
			assert os.read_bytes(existing)! == expected, context
		}
	}
}

// test_syscalls_is_rejected_where_it_is_not_supported checks the combinations that
// have no runtime yet: a native backend, and `-freestanding` (which is a separate runtime).
fn test_syscalls_is_rejected_where_it_is_not_supported() {
	$if !amd64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'syscalls_reject_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() {\n\tprintln(1)\n}\n')!
	exe := os.join_path(root, 'main')
	native := os.exec([vexe, '-nocache', '-b', 'x64', '-syscalls', '-o', exe, source])
	assert native.exit_code != 0
	// The amd64 backend rejects any host but linux/amd64 before it looks at -syscalls.
	$if linux {
		assert native.output.contains('only supported by the C backend'), native.output
	}
	both := os.exec([vexe, '-nocache', '-syscalls', '-freestanding', '-o', exe, source])
	assert both.exit_code != 0
	assert both.output.contains('separate runtimes'), both.output
	for flag in ['-syscalls', '-freestanding'] {
		openbsd := os.exec([vexe, '-nocache', flag, '-os', 'openbsd', '-o', exe, source])
		assert openbsd.exit_code != 0
		assert openbsd.output.contains('not supported for an openbsd target'), openbsd.output
	}
}
