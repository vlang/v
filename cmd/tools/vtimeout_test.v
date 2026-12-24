// vtest retry: 3
import os
import time

const vexe = @VEXE
const qvexe = os.quoted_path(vexe)
const tree_dir = os.join_path(os.vtmp_dir(), 'vtimeout_tree_${os.getpid()}')
const tree_exe = os.join_path(tree_dir, 'tree.exe')
const tool_exe = os.join_path(tree_dir, 'vtimeout.exe')

// `tree start DIR` starts `tree beat DIR` and waits for it; `tree leave DIR` starts it and exits
// with 7 once it runs. The grandchild adds a byte to DIR/beats every 50 ms, until DIR/stop is
// there, or for 60 s: while it lives, the file grows.
// `tree tidy DIR` is `tree start DIR` that waits for a Ctrl-Break and then writes DIR/tidied. Its
// handler only notes the key, and is gone after that: a second Ctrl-Break would end the program.
// `tree press DIR EVENT CMD ARGS` starts CMD, and once DIR/beats is there, presses Ctrl-C (EVENT 0)
// or Ctrl-Break (EVENT 1) for every process of its console. It writes the exit code of CMD to
// DIR/code.
// `tree ring DIR` presses Ctrl-Break for every process of its console, and exits with 7 at once.
const tree_source = "import os
import time

fn C.SetConsoleCtrlHandler(handler voidptr, add i32) i32

fn note_break(_ os.Signal) {
	os.write_file(os.join_path(os.args[2], 'noted'), '') or {}
}

fn press(dir string) {
	$if windows {
		// a process group that is not the console's first one starts with Ctrl-C switched off
		C.SetConsoleCtrlHandler(unsafe { nil }, 0)
		for sig in [2, 21] { // SIGINT, SIGBREAK
			os.signal_opt(unsafe { os.Signal(sig) }, fn (_ os.Signal) {}) or { panic(err) }
		}
		mut p := os.new_process(os.args[4])
		p.set_args(os.args[5..])
		p.run()
		for !os.exists(os.join_path(dir, 'beats')) {
			time.sleep(5 * time.millisecond)
		}
		C.GenerateConsoleCtrlEvent(os.args[3].u32(), 0)
		p.wait()
		os.write_file(os.join_path(dir, 'code'), p.code.str()) or { panic(err) }
	}
}

fn main() {
	role, dir := os.args[1], os.args[2]
	beats := os.join_path(dir, 'beats')
	if role == 'beat' {
		for _ in 0 .. 1200 {
			if os.exists(os.join_path(dir, 'stop')) || !os.exists(dir) {
				return
			}
			time.sleep(50 * time.millisecond)
			// on Windows this fails while another program, like a virus scanner, has the file open
			mut f := os.open_append(beats) or { continue }
			f.write_string('.') or {}
			f.close()
		}
		return
	}
	if role == 'press' {
		press(dir)
		return
	}
	if role == 'ring' {
		$if windows {
			os.signal_opt(unsafe { os.Signal(21) }, fn (_ os.Signal) {}) or { panic(err) } // SIGBREAK
			C.GenerateConsoleCtrlEvent(1, 0)
		}
		exit(7)
	}
	if role == 'tidy' {
		os.signal_opt(unsafe { os.Signal(21) }, note_break) or { panic(err) } // SIGBREAK
	}
	mut p := os.new_process(os.executable())
	p.set_args(['beat', dir])
	p.run()
	if role == 'start' {
		p.wait()
		return
	}
	if role == 'tidy' {
		for !os.exists(os.join_path(dir, 'noted')) {
			time.sleep(time.millisecond)
		}
		time.sleep(10 * time.millisecond)
		os.write_file(os.join_path(dir, 'tidied'), '')!
		return
	}
	for !os.exists(beats) {
		time.sleep(5 * time.millisecond)
	}
	exit(7)
}
"

fn testsuite_begin() {
	// Use the same timeout build as the doctor fetch test.
	flags := os.getenv('VFLAGS')
	if '-no-prod-options' !in flags.fields() {
		os.setenv('VFLAGS', (flags + ' -no-prod-options').trim_space(), true)
	}
	os.rmdir_all(tree_dir) or {}
	os.mkdir_all(tree_dir)!
	source := os.join_path(tree_dir, 'tree.v')
	os.write_file(source, tree_source)!
	// `v timeout` can have to compile the tool first, which would count against the limits below
	tool_source := os.join_path(@DIR, 'vtimeout.v')
	for exe, file in {
		tree_exe: source
		tool_exe: tool_source
	} {
		res := os.exec([vexe, '-o', exe, file])
		assert res.exit_code == 0, res.output
	}
}

fn testsuite_end() {
	os.rmdir_all(tree_dir) or {}
}

// new_run_dir returns an empty folder for one run of the tree program.
fn new_run_dir(name string) string {
	dir := os.join_path(tree_dir, name)
	os.mkdir_all(dir) or { panic(err) }
	return dir
}

// start_timeout starts the tool with the streams of this test. They are not captured: reading
// a pipe to its end would wait for a grandchild that lives on.
fn start_timeout(args []string) &os.Process {
	mut p := os.new_process(tool_exe)
	p.set_args(args)
	p.run()
	return p
}

fn beats(dir string) u64 {
	path := os.join_path(dir, 'beats')
	return if os.exists(path) { os.file_size(path) } else { 0 }
}

fn wait_for_beats(dir string) bool {
	for _ in 0 .. 1200 {
		if beats(dir) > 0 {
			return true
		}
		time.sleep(50 * time.millisecond)
	}
	return false
}

// still_beats reports whether the grandchild of `dir` is running: it adds twenty bytes in the
// second that this waits.
fn still_beats(dir string) bool {
	time.sleep(100 * time.millisecond)
	before := beats(dir)
	time.sleep(time.second)
	return beats(dir) > before
}

fn stop_beats(dir string) {
	os.write_file(os.join_path(dir, 'stop'), '') or {}
}

// run_into_the_limit runs the tree program under growing limits, until its grandchild was
// running when the limit passed. `prefix` is a command that runs the tree program. It returns
// the folder of that run and the exit code.
fn run_into_the_limit(name string, flags []string, prefix []string) (string, int) {
	for limit in ['1', '5', '20'] {
		dir := new_run_dir('${name}_${limit}')
		mut args := flags.clone()
		args << limit
		args << prefix
		args << [tree_exe, 'start', dir]
		mut p := start_timeout(args)
		p.wait()
		if beats(dir) > 0 {
			return dir, p.code
		}
	}
	assert false, 'the grandchild never started'
	return '', 0
}

fn depend_on_command(cmd string) ? {
	path := os.find_abs_path_of_executable(cmd) or {
		println('skip: ${cmd} not found')
		return none
	}
	res := os.exec([path, '--version'])
	if res.exit_code != 0 {
		println('skip: ${cmd} does not support --version')
		return none
	}
	if !res.output.contains('GNU coreutils') {
		println('skip: ${cmd} is not from coreutils')
		return none
	}
}

fn execute(cmd string) os.Result {
	sw := time.new_stopwatch()
	res := os.exec(os.split_args(cmd) or { panic(err) })
	dt := sw.elapsed().milliseconds()
	eprintln('>> command: `${cmd:-60s}`, took: ${dt:5} ms, exit_code: ${res.exit_code:3}, output.len: ${res.output.len}')
	return res
}

fn test_normal_exit_without_timeout_echo() {
	depend_on_command('echo') or { return }
	ee := execute('${qvexe} timeout 0.5 echo')
	assert ee.exit_code == 0, ee.output
	res := execute('${qvexe} timeout 0.5 echo z123')
	assert res.exit_code == 0, res.output
	assert res.output.contains('z123')
}

fn test_normal_exit_without_timeout_sleep() {
	depend_on_command('sleep') or { return }
	res := execute('${qvexe} timeout 0.5 sleep 0.1')
	assert res.exit_code == 0, res.output
	assert res.output == ''
}

fn test_exit_with_timeout() {
	depend_on_command('sleep') or { return }
	res := execute('${qvexe} timeout 0.5 sleep 3')
	assert res.exit_code == 124, res.output
}

fn test_the_limit_ends_what_the_command_started() {
	dir, code := run_into_the_limit('limit', [], [])
	defer {
		stop_beats(dir)
	}
	assert code == 124
	assert !still_beats(dir), 'the grandchild outlived the limit'
}

// With --foreground the command stays in the process group of `v timeout`, and is ended alone.
fn test_the_limit_with_foreground_ends_the_command_alone() {
	dir, code := run_into_the_limit('foreground', ['--foreground'], [])
	defer {
		stop_beats(dir)
	}
	assert code == 124
	assert still_beats(dir), 'the grandchild did not outlive the limit'
}

fn test_a_command_that_ignores_sigterm_is_killed() {
	$if windows {
		return
	}
	for flags in [[]string{}, ['--foreground']] {
		mut args := flags.clone()
		args << ['0.5', '--', 'sh', '-c', 'trap "" TERM; sleep 10; sleep 10']
		sw := time.new_stopwatch()
		mut p := start_timeout(args)
		p.wait()
		assert p.code == 124, flags.str()
		assert sw.elapsed() < 9 * time.second, '${flags}: the command was waited for, not killed'
	}
}

fn test_a_command_that_ends_in_time_keeps_its_exit_code_and_what_it_started() {
	dir := new_run_dir('leave')
	defer {
		stop_beats(dir)
	}
	mut p := start_timeout(['30', tree_exe, 'leave', dir])
	p.wait()
	assert p.code == 7
	assert still_beats(dir), 'the grandchild was ended with the command'
}

fn test_invalid_arguments_exit_with_125() {
	for args in [['abc', tree_exe], ['--no-such-flag', '1', tree_exe], ['1']] {
		mut all := [tool_exe]
		all << args
		res := os.exec(all)
		assert res.exit_code == 125, '${args}: ${res.output}'
	}
}

// new_command writes a file for the tests of commands that cannot be started. On Unix
// everybody can execute it when `executable` is set, and nobody otherwise.
fn new_command(path string, text string, executable bool) string {
	os.write_file(path, text) or { panic(err) }
	$if !windows {
		os.chmod(path, if executable { 0o755 } else { 0o644 }) or { panic(err) }
	}
	return path
}

// with_path calls `run` while `folders` are the first ones in PATH.
fn with_path(folders []string, run fn ()) {
	old_path := os.getenv('PATH')
	mut all := folders.clone()
	all << old_path
	os.setenv('PATH', all.join(os.path_delimiter), true)
	defer {
		os.setenv('PATH', old_path, true)
	}
	run()
}

// check_exit_code runs `cmd` under a limit, with the tool itself and with --foreground.
fn check_exit_code(cmd []string, expected int) {
	for start in [[tool_exe], [tool_exe, '--foreground']] {
		mut args := start.clone()
		args << ['60', '--']
		args << cmd
		res := os.exec(args)
		assert res.exit_code == expected, '${args}: ${res.output}'
		if expected in [126, 127] {
			assert res.output.contains(os.file_name(cmd[0])), '${args}: the output does not name the command: ${res.output}'
		}
	}
}

fn test_a_missing_command_exits_with_127() {
	dir := new_run_dir('missing')
	file := new_command(os.join_path(dir, 'file'), 'text', false)
	check_exit_code(['no_such_command_for_vtimeout'], 127)
	check_exit_code([os.join_path(dir, 'missing')], 127)
	check_exit_code([os.join_path(dir, 'missing.exe')], 127)
	check_exit_code([os.join_path('.', 'no_such_folder', 'missing')], 127)
	check_exit_code([''], 127)
	// a file among the folders of PATH is passed over
	with_path([file], fn () {
		check_exit_code(['no_such_command_for_vtimeout'], 127)
	})
	// a name with a folder in it is not searched for in PATH
	with_path([tree_dir], fn () {
		check_exit_code([os.join_path('missing', 'file')], 127)
	})
}

fn test_a_command_that_cannot_be_executed_exits_with_126() {
	dir := new_run_dir('not_executable')
	name := 'vtimeout_not_executable.txt'
	file := new_command(os.join_path(dir, name), 'exit 0', false)
	check_exit_code([file], 126)
	check_exit_code([dir], 126)
	// every folder of PATH counts, not only the first one
	with_path([new_run_dir('empty'), dir], fn [name] () {
		check_exit_code([name], 126)
	})
	$if windows {
		// the system looks in the current folder too
		old_dir := os.getwd()
		os.chdir(dir)!
		defer(fn) {
			os.chdir(old_dir) or {}
		}
		check_exit_code([name], 126)
	} $else {
		// not a missing file, but a path that cannot be followed
		check_exit_code([os.join_path(file, 'below')], 126)
	}
}

// On Windows the suffix does not tell whether a file is a program: a text file can end in .exe, and
// a renamed program still runs.
fn test_a_file_that_is_no_program_exits_with_126_on_windows() {
	$if !windows {
		return
	}
	dir := new_run_dir('no_program')
	new_command(os.join_path(dir, 'vtimeout_garbage.exe'), 'garbage', true)
	check_exit_code([os.join_path(dir, 'vtimeout_garbage.exe')], 126)
	check_exit_code([os.join_path(dir, 'vtimeout_garbage')], 126)
	with_path([dir], fn () {
		check_exit_code(['vtimeout_garbage'], 126)
	})
	renamed := os.join_path(dir, 'renamed.bin')
	os.cp(tool_exe, renamed)!
	check_exit_code([renamed, '60', 'cmd', '/c', 'exit 7'], 7)
}

// A command is searched for as a shell does it: what cannot be executed is passed over, and the
// current folder counts only when it is in PATH.
fn test_the_search_for_a_command_on_unix() {
	$if windows {
		return
	}
	dir := new_run_dir('search')
	for folder in ['first', 'second', 'current'] {
		os.mkdir(os.join_path(dir, folder))!
	}
	new_command(os.join_path(dir, 'first', 'vtimeout_both'), '#!/bin/sh\nexit 8\n', false)
	new_command(os.join_path(dir, 'second', 'vtimeout_both'), '#!/bin/sh\nexit 7\n', true)
	new_command(os.join_path(dir, 'current', 'vtimeout_here'), '#!/bin/sh\nexit 7\n', true)
	// a folder with the name of a command does not hide the command
	os.mkdir(os.join_path(dir, 'current', 'vtimeout_both'))!
	old_dir := os.getwd()
	os.chdir(os.join_path(dir, 'current'))!
	defer {
		os.chdir(old_dir) or {}
	}
	with_path([os.join_path(dir, 'first'), os.join_path(dir, 'second')], fn () {
		check_exit_code(['vtimeout_both'], 7)
		check_exit_code(['vtimeout_here'], 127)
		check_exit_code(['./vtimeout_here'], 7)
	})
}

// These are the command's own, whatever they mean for `v timeout` itself.
fn test_the_exit_code_of_the_command_is_kept() {
	for code in [0, 1, 124, 125, 126, 127] {
		cmd := $if windows { ['cmd', '/c', 'exit ${code}'] } $else { ['sh', '-c', 'exit ${code}'] }
		mut args := [tool_exe, '60', '--']
		args << cmd
		res := os.exec(args)
		assert res.exit_code == code, '${args}: ${res.output}'
		assert res.output == ''
	}
}

fn test_v_timeout_passes_the_exit_code_on() {
	dir := new_run_dir('v_timeout')
	for cmd, code in {
		'no_such_command_for_vtimeout': 127
		dir:                            126
	} {
		res := os.exec([vexe, 'timeout', '60', cmd])
		assert res.exit_code == code, res.output
	}
}

fn test_the_help_lists_the_options() {
	res := os.exec([vexe, 'timeout', '--help'])
	assert res.exit_code == 0, res.output
	assert res.output.contains('--foreground'), res.output
	assert res.output.contains('127'), res.output
}

// The command is in a process group of its own, which a signal for `v timeout` does not reach:
// it is passed on, and `v timeout` ends by it, as a shell that waits for it expects.
fn test_a_signal_is_passed_on_to_what_the_command_started() {
	$if windows {
		return
	}
	for signal, number in {
		'HUP':  1
		'INT':  2
		'QUIT': 3
		'TERM': 15
	} {
		dir := new_run_dir('signal_${signal}')
		defer {
			stop_beats(dir)
		}
		mut p := start_timeout(['60', tree_exe, 'start', dir])
		assert wait_for_beats(dir), signal
		assert os.exec(['kill', '-${signal}', p.pid.str()]).exit_code == 0
		p.wait()
		assert p.status == .aborted, '${signal}: ended with ${p.code}, not by a signal'
		assert p.code == 128 + number, signal
		assert !still_beats(dir), '${signal}: the grandchild lives on without a limit'
	}
}

// With --foreground the command gets the signals of the terminal itself, and `v timeout` sends it
// none.
fn test_a_signal_is_not_passed_on_with_foreground() {
	$if windows {
		return
	}
	dir := new_run_dir('foreground_signal')
	script := 'echo > "$1/started"; sleep 2; echo > "$1/went_on"'
	mut p := start_timeout(['--foreground', '60', '--', 'sh', '-c', script, 'sh', dir])
	for _ in 0 .. 1200 {
		if os.exists(os.join_path(dir, 'started')) {
			break
		}
		time.sleep(50 * time.millisecond)
	}
	p.signal_term()
	p.wait()
	assert p.code == 128 + 15
	for _ in 0 .. 200 {
		if os.exists(os.join_path(dir, 'went_on')) {
			return
		}
		time.sleep(50 * time.millisecond)
	}
	assert false, 'the command was ended'
}

// Ctrl-C is switched off in the process group that the command gets on Windows. It gets a
// Ctrl-Break instead, and time to act on it. Ctrl-Break itself reaches it directly.
fn test_ctrl_c_and_ctrl_break_give_the_command_time_to_tidy_up_on_windows() {
	$if !windows {
		return
	}
	for name, start in {
		'tool_ctrl_c':         ['0', tool_exe]
		'tool_ctrl_break':     ['1', tool_exe]
		'launcher_ctrl_c':     ['0', vexe, 'timeout']
		'launcher_ctrl_break': ['1', vexe, 'timeout']
	} {
		dir := new_run_dir(name)
		defer {
			stop_beats(dir)
		}
		mut args := ['press', dir]
		args << start
		args << ['60', tree_exe, 'tidy', dir]
		mut p := os.new_process(tree_exe)
		p.set_args(args)
		p.create_no_window = true // a console of its own: Ctrl-C reaches all that share one
		p.run()
		p.wait()
		code := os.read_file(os.join_path(dir, 'code')) or { 'none' }
		assert code == '-1073741510', name // STATUS_CONTROL_C_EXIT
		assert !still_beats(dir), '${name}: the grandchild outlived the key'
		assert os.exists(os.join_path(dir, 'tidied')), '${name}: the command was killed at once'
	}
}

// The command sends the signal and ends at once, mostly before `v timeout` looks for a signal
// again.
fn test_a_signal_counts_when_the_command_ends_by_itself() {
	$if windows {
		return
	}
	for i in 0 .. 30 {
		mut p := start_timeout(['30', '--', 'sh', '-c', 'kill -TERM \$PPID'])
		p.wait()
		assert p.code == 128 + 15, 'run ${i}'
	}
}

// The same on Windows: the command presses Ctrl-Break and ends at once.
fn test_a_ctrl_break_counts_when_the_command_ends_by_itself_on_windows() {
	$if !windows {
		return
	}
	for i in 0 .. 10 {
		mut p := os.new_process(tool_exe)
		p.set_args(['30', tree_exe, 'ring', tree_dir])
		p.create_no_window = true // a console of its own: the key reaches all that share one
		p.run()
		p.wait()
		assert p.code == -1073741510, 'run ${i}' // STATUS_CONTROL_C_EXIT
	}
}

// Where a process is started by a fork, as on macOS, the new one has the signal handlers of
// `v timeout` and no process group of its own for a moment. The signal must end it then too.
// On macOS about 1 signal in 2000 is still lost, when it comes right as the command is executed.
fn test_a_signal_while_the_command_starts_is_not_lost() {
	$if windows {
		return
	}
	dir := new_run_dir('early')
	ran := os.join_path(dir, 'ran')
	for i in 0 .. 150 {
		mut p := start_timeout(['30', '--', 'sh', '-c', 'sleep 1; echo ${i} >> "$1"', 'sh', ran])
		time.sleep(i % 15 * time.millisecond)
		p.signal_term()
		p.wait()
		assert p.code == 128 + 15, 'run ${i}'
	}
	time.sleep(1500 * time.millisecond)
	went_on := os.read_lines(ran) or { []string{} }
	assert went_on.len <= 1, 'commands that went on: ${went_on}'
}

// The inner `v timeout` gets the SIGTERM of the outer one, and has to pass it on before it is
// killed: its command is in another process group, which the outer one does not reach.
fn test_a_limit_ends_the_command_of_a_nested_limit() {
	$if windows {
		return
	}
	dir, code := run_into_the_limit('nested', [], [tool_exe, '60'])
	defer {
		stop_beats(dir)
	}
	assert code == 124
	assert !still_beats(dir), 'the command of the inner limit outlived the outer limit'
}

// `nohup v timeout ...` ignores SIGHUP, and goes on doing so.
fn test_an_ignored_signal_stays_ignored() {
	$if windows {
		return
	}
	dir := new_run_dir('ignored')
	defer {
		stop_beats(dir)
	}
	mut p := os.new_process('/bin/sh')
	p.set_args(['-c', 'trap "" HUP; exec "\$@"', 'sh', tool_exe, '60', tree_exe, 'start', dir])
	p.run()
	assert wait_for_beats(dir)
	assert os.exec(['kill', '-HUP', p.pid.str()]).exit_code == 0
	assert still_beats(dir), 'the command was ended by a signal that was ignored'
	stop_beats(dir)
	p.wait()
	assert p.code == 0
}

// A command in a process group of its own is stopped when it reads from the terminal.
fn test_a_command_in_the_foreground_reads_from_the_terminal() {
	$if !linux {
		return
	}
	script := os.find_abs_path_of_executable('script') or {
		println('skip: script not found')
		return
	}
	command := "${qvexe} timeout --foreground 20 -- sh -c 'read x; echo got-\$x'"
	mut p := os.new_process(script)
	p.set_args(['-qec', command, '/dev/null'])
	p.set_redirect_stdio_merged()
	p.run()
	p.stdin_write('abc\n')
	output := p.stdout_slurp()
	p.wait()
	p.close()
	assert p.code == 0, output
	assert output.contains('got-abc'), output
}
