import io
import os
import os.cmdline
import time

const tfolder = os.join_path(os.vtmp_dir(), 'os_process_tests_${os.getpid()}')
const test_os_process = os.join_path(tfolder, 'test_os_process.exe')
const delayed_output_exe_filename = os.join_path(tfolder, 'delayed_output.exe')
const pipe_output_exe_filename = os.join_path(tfolder, 'pipe_output.exe')
const echo_process_exe_filename = os.join_path(tfolder, 'echo.exe')
const utf16le_output_exe_filename = os.join_path(tfolder, 'utf16le_output.exe')
const stdin_exit_exe_filename = os.join_path(tfolder, 'stdin_exit.exe')
const stdin_copy_exe_filename = os.join_path(tfolder, 'stdin_copy.exe')
const argv_echo_exe_filename = os.join_path(tfolder, 'argv_echo.exe')

fn wait_for_stdin() {
	// Bound the wait even if the parent is stuck reading from stdout.
	spawn fn () {
		time.sleep(5 * time.second)
		exit(2)
	}()
	_ = os.get_raw_line()
}

fn run_process_io_fixture(name string) bool {
	match name {
		'echo.exe' {
			unbuffer_stdout()
			mut reader := io.new_buffered_reader(reader: os.stdin(), cap: 1)
			for {
				line := reader.read_line() or { panic(err) }
				println(line)
				eprintln(line)
			}
		}
		'utf16le_output.exe' {
			payload := [u8(`O`), 0, `K`, 0, u8(10), 0]
			mut out := os.stdout()
			out.write(payload) or { panic(err) }
		}
		'stdin_exit.exe' {
			_ = os.get_raw_line()
			exit(7)
		}
		'stdin_copy.exe' {
			payload := io.read_all(reader: os.stdin()) or { panic(err) }
			if os.args.len > 1 {
				os.write_file_array(os.args[1], payload) or { panic(err) }
			} else {
				mut out := os.stdout()
				out.write(payload) or { panic(err) }
			}
		}
		'argv_echo.exe' {
			for arg in os.args[1..] {
				println(arg)
			}
		}
		'delayed_output.exe' {
			if os.args[1..] == ['--wait-for-stdin'] {
				wait_for_stdin()
				println('late')
			}
		}
		'pipe_output.exe' {
			unbuffer_stdout()
			println('stdout, start')
			eprintln('stderr, start')
			for i in 1 .. 5 {
				println('stdout, ' + i.str())
				eprintln('stderr, ' + i.str())
			}
			if os.args[1..] == ['--wait-for-stdin'] {
				wait_for_stdin()
			}
		}
		'test_os_process.exe', 'test os process.exe', 'process_from_path.exe', 'preferred_tool.exe',
		'exact_tool.exe', 'pathext_tool.com' {
			args := os.args[1..]
			if '-show_wd' in args {
				println('stdout, WORK_DIR=${os.getwd()}')
			}
			if '-show_env' in args {
				for key, value in os.environ() {
					println('stdout, ${key}=${value}')
				}
			}
			exit(cmdline.option(args, '-exitcode', '0').int())
		}
		'exact_tool.exe.exe', 'pathext_tool.exe', 'where.exe' {
			// The executable lookup tests expect these decoys to exit with 0.
		}
		'spawn.exe' {
			println('stale-prefix-exe')
		}
		else {
			return false
		}
	}
	return true
}

const echo_wait_timeout = 5 * time.second

fn testsuite_begin() {
	// Copies of the test binary use the filename to select an I/O fixture
	// before normal suite setup, leaving each fixture's arguments intact.
	if run_process_io_fixture(os.file_name(os.executable())) {
		exit(0)
	}
	os.rmdir_all(tfolder) or {}
	os.mkdir_all(tfolder)!
	prebuilt := os.getenv('WINE_TEST_OS_PROCESS_EXE')
	if prebuilt != '' {
		// Make it easier to run the test under wine emulation, by just
		// prebuilding the executable with:
		//   v -os windows -o x.exe cmd/tools/test_os_process.v
		//   WINE_TEST_OS_PROCESS_EXE=x.exe ./v -os windows vlib/os/process_test.v
		os.cp(prebuilt, test_os_process)!
	} else {
		os.cp(os.executable(), test_os_process)!
	}

	for fixture in [echo_process_exe_filename, utf16le_output_exe_filename, stdin_exit_exe_filename,
		stdin_copy_exe_filename, argv_echo_exe_filename, delayed_output_exe_filename,
		pipe_output_exe_filename] {
		os.cp(os.executable(), fixture)!
	}
}

fn testsuite_end() {
	os.rmdir_all(tfolder) or {}
}

fn test_getpid() {
	eprintln(@FN)
	pid := os.getpid()
	eprintln('current pid: ${pid}')
	assert pid != 0
}

fn test_set_work_folder() {
	eprintln(@FN)
	new_work_folder := os.real_path(os.temp_dir())
	parent_working_folder := os.getwd()
	dump(new_work_folder)
	dump(parent_working_folder)
	if new_work_folder == parent_working_folder {
		eprintln('... skipping ${@METHOD} because the working folder is the temporary one')
		return
	}
	mut p := os.new_process(test_os_process)
	p.set_args(['-show_wd', '-target', 'stdout'])
	p.set_work_folder(new_work_folder)
	p.set_redirect_stdio()
	p.wait()
	assert p.code == 0
	output := p.stdout_slurp()
	p.close()
	$if trace_process_output ? {
		eprintln('p output: "${output}"')
	}
	child_work_folder := output.find_between('stdout, WORK_DIR=', '\n').trim_space()
	dump(child_work_folder)
	assert child_work_folder == new_work_folder
	new_parent_work_folder := os.getwd()
	dump(new_parent_work_folder)
	assert new_parent_work_folder == parent_working_folder
	assert new_parent_work_folder != child_work_folder
}

// with_sanitizer_options adds the sanitizer runtime options of this process to
// `env`, a replacement environment for a copy of this suite binary. In
// sanitized builds the copy is instrumented too; without them, e.g. an ASan
// `-gc none` build on Linux loses `LSAN_OPTIONS=detect_leaks=0`, reports its
// leaks at exit and exits with 1.
fn with_sanitizer_options(env map[string]string) map[string]string {
	mut result := env.clone()
	for name in ['ASAN_OPTIONS', 'LSAN_OPTIONS', 'MSAN_OPTIONS', 'TSAN_OPTIONS', 'UBSAN_OPTIONS'] {
		value := os.getenv(name)
		if value != '' {
			result[name] = value
		}
	}
	return result
}

fn test_set_environment() {
	eprintln(@FN)
	mut p := os.new_process(test_os_process)
	p.set_args(['-show_env', '-target', 'stdout'])
	p.set_environment(with_sanitizer_options({
		'V_OS_TEST_PORT': '1234567890'
	}))
	p.set_redirect_stdio()
	p.wait()
	assert p.code == 0, p.stderr_slurp()
	output := p.stdout_slurp().trim_space()
	p.close()
	$if trace_process_output ? {
		eprintln('p output: "${output}"')
	}
	assert output.contains('V_OS_TEST_PORT=1234567890'), output
}

fn test_new_process_uses_exact_executable_path_when_folder_contains_spaces() {
	$if !windows {
		return
	}
	eprintln(@FN)
	spaced_dir := os.join_path(tfolder, 'spawn path with spaces')
	os.rmdir_all(spaced_dir) or {}
	os.mkdir_all(spaced_dir)!
	spaced_exe := os.join_path(spaced_dir, 'test os process.exe')
	os.cp(test_os_process, spaced_exe)!

	stale_exe := os.join_path(tfolder, 'spawn.exe')
	os.cp(os.executable(), stale_exe)!

	mut p := os.new_process(spaced_exe)
	p.set_args(['-show_env', '-target', 'stdout'])
	p.set_environment(with_sanitizer_options({
		'V_OS_TEST_PORT': 'exact_path'
	}))
	p.set_redirect_stdio()
	p.wait()
	assert p.code == 0
	output := p.stdout_slurp().trim_space()
	errors := p.stderr_slurp().trim_space()
	p.close()
	assert output.contains('V_OS_TEST_PORT=exact_path'), 'stdout:\n${output}\nstderr:\n${errors}'
	assert !output.contains('stale-prefix-exe'), output
}

fn test_new_process_passes_spaced_path_args_on_windows() {
	$if !windows {
		return
	}
	eprintln(@FN)
	file_arg := os.join_path(tfolder, 'path with spaces', 'child file.txt')
	dir_arg := os.join_path(tfolder, 'path with spaces') + '\\'
	quoted_arg := 'value with "quotes"'
	mut p := os.new_process(argv_echo_exe_filename)
	p.set_args([file_arg, dir_arg, quoted_arg, 'marker'])
	p.set_redirect_stdio()
	p.wait()
	assert p.code == 0
	output := p.stdout_slurp().trim_space()
	errors := p.stderr_slurp().trim_space()
	p.close()
	lines := output.split_into_lines()
	assert lines.len == 4, 'stdout:\n${output}\nstderr:\n${errors}'
	assert lines[0] == file_arg
	assert lines[1] == dir_arg
	assert lines[2] == quoted_arg
	assert lines[3] == 'marker'
}

fn test_new_process_uses_path_for_bare_command_names() {
	eprintln(@FN)
	original_path := os.getenv('PATH')
	defer {
		os.setenv('PATH', original_path, true)
	}
	path_dir := os.join_path(tfolder, 'path_bin')
	os.rmdir_all(path_dir) or {}
	os.mkdir_all(path_dir)!
	path_exe := os.join_path(path_dir, 'process_from_path.exe')
	os.cp(test_os_process, path_exe)!
	os.setenv('PATH', '${path_dir}${os.path_delimiter}${original_path}', true)
	// A bare name must be looked up in PATH, never resolved against the
	// current directory; the work folder is deliberately one that does not
	// contain the executable.
	mut names := ['process_from_path.exe']
	$if windows {
		// Windows callers usually omit the extension, like `gcc` or `cl`.
		names << 'process_from_path'
	}
	for name in names {
		mut p := os.new_process(name)
		p.set_args(['-exitcode', '7'])
		p.set_work_folder(os.real_path(os.temp_dir()))
		p.wait()
		assert p.status == .exited, 'spawning `${name}` by bare name should succeed'
		assert p.code == 7, 'spawning `${name}` by bare name gave exit code ${p.code}'
		p.close()
	}
}

fn test_new_process_prefers_the_current_directory_over_path_on_windows() {
	$if !windows {
		return
	}
	eprintln(@FN)
	original_path := os.getenv('PATH')
	original_wd := os.getwd()
	defer {
		os.setenv('PATH', original_path, true)
		os.chdir(original_wd) or {}
	}
	// Windows resolves a bare name in the current directory before PATH, for
	// every executable suffix: a `tool.cmd` in the cwd must win over a `tool.exe`
	// found on PATH, even though `.exe` is tried before `.cmd`.
	path_dir := os.join_path(tfolder, 'path_bin_exe')
	cwd_dir := os.join_path(tfolder, 'cwd_bin_cmd')
	os.rmdir_all(path_dir) or {}
	os.rmdir_all(cwd_dir) or {}
	os.mkdir_all(path_dir)!
	os.mkdir_all(cwd_dir)!
	os.cp(test_os_process, os.join_path(path_dir, 'preferred_tool.exe'))!
	os.write_file(os.join_path(cwd_dir, 'preferred_tool.cmd'), '@exit /b 3\r\n')!
	os.setenv('PATH', '${path_dir}${os.path_delimiter}${original_path}', true)
	os.chdir(cwd_dir)!
	mut p := os.new_process('preferred_tool')
	p.set_args(['-exitcode', '7'])
	p.wait()
	assert p.status == .exited
	assert p.code == 3, 'the cwd `preferred_tool.cmd` (exit 3) must win over PATH `preferred_tool.exe` (exit 7), got ${p.code}'
	p.close()
}

fn test_new_process_prefers_the_system_directory_over_path_on_windows() {
	$if !windows {
		return
	}
	eprintln(@FN)
	original_path := os.getenv('PATH')
	defer {
		os.setenv('PATH', original_path, true)
	}
	// CreateProcessW searches the system directories before PATH, so a bare
	// `where` must run `%SystemRoot%\System32\where.exe`, even when a same-named
	// program sits in the first PATH entry. The impostor ignores its arguments
	// and exits with 0; the real `where /q <missing name>` exits with 1.
	path_dir := os.join_path(tfolder, 'path_bin_where_impostor')
	os.rmdir_all(path_dir) or {}
	os.mkdir_all(path_dir)!
	os.cp(test_os_process, os.join_path(path_dir, 'where.exe'))!
	os.setenv('PATH', '${path_dir}${os.path_delimiter}${original_path}', true)
	mut p := os.new_process('where')
	p.set_args(['/q', 'definitely_missing_program_xyz'])
	p.set_redirect_stdio()
	p.wait()
	assert p.status == .exited
	assert p.code == 1, 'the system `where.exe` (exit 1) must win over the PATH impostor (exit 0), got ${p.code}'
	p.close()
}

fn test_new_process_runs_the_exact_spelling_of_a_suffixed_name_on_windows() {
	$if !windows {
		return
	}
	eprintln(@FN)
	original_path := os.getenv('PATH')
	defer {
		os.setenv('PATH', original_path, true)
	}
	// A name that already has an extension must be tried exactly, before any
	// suffix is appended: `exact_tool.exe.exe` in the same directory must not
	// shadow the requested `exact_tool.exe`. The shadow ignores its arguments
	// and exits with 0; the requested program exits with the given 3.
	path_dir := os.join_path(tfolder, 'path_bin_exact')
	os.rmdir_all(path_dir) or {}
	os.mkdir_all(path_dir)!
	os.cp(test_os_process, os.join_path(path_dir, 'exact_tool.exe'))!
	os.cp(delayed_output_exe_filename, os.join_path(path_dir, 'exact_tool.exe.exe'))!
	os.setenv('PATH', '${path_dir}${os.path_delimiter}${original_path}', true)
	mut p := os.new_process('exact_tool.exe')
	p.set_args(['-exitcode', '3'])
	p.set_redirect_stdio()
	p.wait()
	assert p.status == .exited
	assert p.code == 3, 'the exact `exact_tool.exe` (exit 3) must win over `exact_tool.exe.exe` (exit 0), got ${p.code}'
	p.close()
}

fn test_new_process_does_not_expand_a_suffixed_name_in_an_earlier_directory_on_windows() {
	$if !windows {
		return
	}
	eprintln(@FN)
	original_path := os.getenv('PATH')
	original_wd := os.getwd()
	defer {
		os.setenv('PATH', original_path, true)
		os.chdir(original_wd) or {}
	}
	// A name that already has an executable extension is never expanded, in any
	// directory: `exact_tool.exe.exe` in the current directory (searched first)
	// must not shadow `exact_tool.exe` found later on PATH. The shadow ignores
	// its arguments and exits with 0; the requested program exits with the given 3.
	cwd_dir := os.join_path(tfolder, 'cwd_bin_exact_shadow')
	path_dir := os.join_path(tfolder, 'path_bin_exact_later')
	os.rmdir_all(cwd_dir) or {}
	os.rmdir_all(path_dir) or {}
	os.mkdir_all(cwd_dir)!
	os.mkdir_all(path_dir)!
	os.cp(delayed_output_exe_filename, os.join_path(cwd_dir, 'exact_tool.exe.exe'))!
	os.cp(test_os_process, os.join_path(path_dir, 'exact_tool.exe'))!
	os.setenv('PATH', '${path_dir}${os.path_delimiter}${original_path}', true)
	os.chdir(cwd_dir)!
	mut p := os.new_process('exact_tool.exe')
	p.set_args(['-exitcode', '3'])
	p.set_redirect_stdio()
	p.wait()
	assert p.status == .exited
	assert p.code == 3, 'the PATH `exact_tool.exe` (exit 3) must win over the cwd `exact_tool.exe.exe` (exit 0), got ${p.code}'
	p.close()
}

fn test_new_process_tries_the_suffixes_in_pathext_order_on_windows() {
	$if !windows {
		return
	}
	eprintln(@FN)
	original_path := os.getenv('PATH')
	defer {
		os.setenv('PATH', original_path, true)
	}
	// For a bare name the suffixes are tried in the default PATHEXT order,
	// `.COM;.EXE;.BAT;.CMD`, so `tool.com` must win over `tool.exe` in the same
	// directory, as it does in cmd.exe. The `.com` is a PE image, which Windows
	// runs regardless of the extension. It exits with the given 3; the `.exe`
	// ignores its arguments and exits with 0.
	path_dir := os.join_path(tfolder, 'path_bin_pathext')
	os.rmdir_all(path_dir) or {}
	os.mkdir_all(path_dir)!
	com_path := os.join_path(path_dir, 'pathext_tool.com')
	os.cp(test_os_process, com_path)!
	os.cp(delayed_output_exe_filename, os.join_path(path_dir, 'pathext_tool.exe'))!
	os.setenv('PATH', '${path_dir}${os.path_delimiter}${original_path}', true)
	assert os.find_abs_path_of_executable('pathext_tool')! == com_path
	mut p := os.new_process('pathext_tool')
	p.set_args(['-exitcode', '3'])
	p.set_redirect_stdio()
	p.wait()
	assert p.status == .exited
	assert p.code == 3, 'the `pathext_tool.com` (exit 3) must win over `pathext_tool.exe` (exit 0), got ${p.code}'
	p.close()
}

fn test_run() {
	eprintln(@FN)
	mut p := os.new_process(delayed_output_exe_filename)
	p.set_args(['--wait-for-stdin'])
	p.set_redirect_stdio()
	p.run()
	defer {
		p.close()
	}
	assert p.status == .running
	assert p.pid > 0
	assert p.pid != os.getpid()
	before_poll := p.code
	assert p.is_alive()
	$if windows {
		assert p.code == before_poll
	}

	p.stdin_write('continue\n')
	sw := time.new_stopwatch()
	for p.is_alive() && sw.elapsed() < echo_wait_timeout {
		$if trace_process_output ? {
			os.system_args(['ps', '-opid=', '-oppid=', '-ouser=', '-onice=', '-of=', '-ovsz=',
				'-orss=', '-otime=', '-oargs=', '-p', '${p.pid}'])
		}
		time.sleep(time.millisecond)
	}
	assert !p.is_alive(), 'child should exit after receiving stdin'
	assert p.code == 0
	p.wait()
	assert p.code == 0
	assert p.status == .exited
}

fn test_is_alive_records_exit_code_before_wait() {
	mut p := os.new_process(test_os_process)
	p.set_args(['-exitcode', '7', '-timeout_ms', '0'])
	p.run()
	defer {
		p.wait()
		p.close()
	}
	sw := time.new_stopwatch()
	for p.is_alive() && sw.elapsed() < echo_wait_timeout {
		time.sleep(time.millisecond)
	}
	assert !p.is_alive()
	assert p.code == 7
}

fn test_wait() {
	eprintln(@FN)
	mut p := os.new_process(test_os_process)
	assert p.status != .exited
	p.wait()
	assert p.status == .exited
	assert p.code == 0
	assert p.pid != os.getpid()
	p.close()
}

fn test_slurping_output() {
	eprintln(@FN)
	mut p := os.new_process(pipe_output_exe_filename)
	p.set_redirect_stdio()
	assert p.status != .exited
	p.wait()
	assert p.status == .exited
	assert p.code == 0
	output := p.stdout_slurp().trim_space()
	errors := p.stderr_slurp().trim_space()
	p.close()
	$if trace_process_output ? {
		eprintln('---------------------------')
		eprintln('p output: "${output}"')
		eprintln('p errors: "${errors}"')
		eprintln('---------------------------')
	}
	assert output.contains('stdout, 1'), output
	assert output.contains('stdout, 2'), output
	assert output.contains('stdout, 3'), output
	assert output.contains('stdout, 4'), output
	assert errors.contains('stderr, 1'), errors
	assert errors.contains('stderr, 2'), errors
	assert errors.contains('stderr, 3'), errors
	assert errors.contains('stderr, 4'), errors
}

fn echo(mut p os.Process, echo_string string) {
	// append `\n`, as `echo.exe` use `read_line()`
	p.stdin_write(echo_string + '\n')
	timer := time.new_stopwatch()
	mut echo_back := ''
	for p.is_alive() && timer.elapsed() < echo_wait_timeout {
		echo_back += p.stdout_read()
		if echo_back.ends_with('\n') {
			break
		}
		time.sleep(time.millisecond)
	}
	assert echo_back.ends_with('\n'), echo_back
	assert echo_back.trim_space() == echo_string.trim_space()
}

fn test_stdin_write() {
	eprintln(@FN)
	echo_exe := $if windows { echo_process_exe_filename } $else {
		os.find_abs_path_of_executable('cat') or {
			'/bin/cat'
		}
	}
	mut p := os.new_process(echo_exe)
	p.set_redirect_stdio()
	assert p.status != .exited
	p.run()
	echo(mut p, 'hello')
	echo(mut p, 'world')
	p.signal_kill()
	p.close()
}

fn test_set_stdin_path_with_redirected_stdio() {
	eprintln(@FN)
	input_path := os.join_path(tfolder, 'stdin_path_redirected_input.txt')
	payload := 'alpha\nbeta\n'
	os.write_file(input_path, payload)!
	mut p := os.new_process(stdin_copy_exe_filename)
	p.set_redirect_stdio()
	p.set_stdin_path(input_path)
	p.wait()
	assert p.code == 0
	output := p.stdout_slurp()
	errors := p.stderr_slurp()
	p.close()
	assert output == payload
	assert errors == ''
}

fn test_set_stdin_path_without_redirected_stdio() {
	eprintln(@FN)
	input_path := os.join_path(tfolder, 'stdin_path_input.txt')
	output_path := os.join_path(tfolder, 'stdin_path_output.txt')
	payload := 'gamma\ndelta\n'
	os.write_file(input_path, payload)!
	os.rm(output_path) or {}
	mut p := os.new_process(stdin_copy_exe_filename)
	p.set_args([output_path])
	p.set_stdin_path(input_path)
	p.wait()
	assert p.code == 0
	p.close()
	assert os.read_file(output_path)! == payload
}

fn test_close_before_wait_preserves_exit_code() {
	eprintln(@FN)
	mut p := os.new_process(stdin_exit_exe_filename)
	p.set_redirect_stdio()
	p.run()
	p.stdin_write('hello\n')
	p.close()
	p.wait()
	assert p.status == .exited
	assert p.code == 7
	p.close()
}

fn test_stdout_read_returns_immediately_when_no_data_is_pending() {
	eprintln(@FN)
	mut p := os.new_process(delayed_output_exe_filename)
	p.set_args(['--wait-for-stdin'])
	p.set_redirect_stdio()
	p.run()
	defer {
		if p.is_alive() {
			p.signal_kill()
		}
		p.close()
	}
	mut sw := time.new_stopwatch()
	output := p.stdout_read()
	elapsed_ms := sw.elapsed().milliseconds()
	assert output == ''
	assert elapsed_ms < 300, 'stdout_read blocked for ${elapsed_ms}ms'
	p.stdin_write('continue\n')
	p.wait()
	assert p.code == 0
	assert p.stdout_slurp().contains('late')
}

fn test_pipe_read_while_process_is_alive() {
	eprintln(@FN)
	mut p := os.new_process(pipe_output_exe_filename)
	p.set_args(['--wait-for-stdin'])
	p.set_redirect_stdio()
	p.run()
	defer { p.close() }
	mut stdout_output := ''
	mut stderr_output := ''
	timer := time.new_stopwatch()
	for p.is_alive() && timer.elapsed() < echo_wait_timeout {
		if out := p.pipe_read(.stdout) {
			stdout_output += out
		}
		if err := p.pipe_read(.stderr) {
			stderr_output += err
		}
		if stdout_output.contains('stdout, start') && stderr_output.contains('stderr, start') {
			break
		}
		time.sleep(time.millisecond)
	}
	assert p.is_alive(), 'child must stay alive until the pipe reads finish'
	assert stdout_output.contains('stdout, start'), stdout_output
	assert stderr_output.contains('stderr, start'), stderr_output
	p.stdin_write('continue\n')
	p.wait()
	assert p.code == 0
}

fn test_pipe_read_returns_none_after_eof() {
	eprintln(@FN)
	mut p := os.new_process(pipe_output_exe_filename)
	p.set_redirect_stdio()
	p.wait()
	assert p.code == 0
	_ = p.stdout_slurp()
	_ = p.stderr_slurp()
	assert !p.is_pending(.stdout)
	assert !p.is_pending(.stderr)
	if out := p.pipe_read(.stdout) {
		assert false, 'expected none after stdout EOF, got `${out}`'
	}
	if err := p.pipe_read(.stderr) {
		assert false, 'expected none after stderr EOF, got `${err}`'
	}
	p.close()
}

fn test_slurping_utf16le_output_on_windows() {
	if os.user_os() != 'windows' {
		return
	}
	mut p := os.new_process(utf16le_output_exe_filename)
	p.set_redirect_stdio()
	p.wait()
	assert p.code == 0
	output := p.stdout_slurp()
	errors := p.stderr_slurp()
	p.close()
	assert output == 'OK\n', output
	assert errors == ''
}

// concurrent_spawn_worker runs and reaps `spawns` short lived child processes.
fn concurrent_spawn_worker(id int, spawns int) int {
	mut oks := 0
	for i in 0 .. spawns {
		expected := (id + i) % 5
		mut p := os.new_process(test_os_process)
		p.set_args(['-exitcode', '${expected}', '-timeout_ms', '0'])
		p.set_redirect_stdio()
		p.wait()
		_ = p.stdout_slurp()
		_ = p.stderr_slurp()
		if p.status == .exited && p.code == expected {
			oks++
		}
		p.close()
	}
	return oks
}

// concurrent_spawn_noise keeps a thread busy allocating, so that the spawning
// threads are likely to start a child while another thread holds the allocator
// or GC lock.
fn concurrent_spawn_noise(rounds int) int {
	mut sink := []string{cap: 256}
	for r in 0 .. rounds {
		sink << 'os process fork safety ${r}'
		if sink.len == 256 {
			sink = []string{cap: 256}
		}
	}
	return sink.len
}

// test_concurrent_spawns_from_multiple_threads starts child processes from
// several threads at once, while other threads keep allocating.
//
// On unix that is a fork() from a multi threaded process: between fork() and
// execve() the child is the only thread in a copy of the parent's address
// space, so every lock another thread happened to hold at fork time is copied
// in the locked state and is never released. A child that allocates there
// (looking the executable up in PATH, building argv/envp, formatting an error
// message) can block on such a lock forever - it then never exec's, never
// exits, and the parent waiting for it hangs too. See vlang/v#28509.
fn test_concurrent_spawns_from_multiple_threads() {
	eprintln(@FN)
	spawns_per_thread := 8
	mut noise := []thread int{cap: 2}
	for _ in 0 .. 2 {
		noise << spawn concurrent_spawn_noise(300000)
	}
	mut workers := []thread int{cap: 4}
	for id in 0 .. 4 {
		workers << spawn concurrent_spawn_worker(id, spawns_per_thread)
	}
	results := workers.wait()
	noise.wait()
	for id, oks in results {
		assert oks == spawns_per_thread, 'worker ${id} completed only ${oks}/${spawns_per_thread} spawns'
	}
}
