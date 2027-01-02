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
// `tree open DIR CMD ARGS` is `tree press` without the key: it starts CMD with Ctrl-C switched on,
// which a program started under `v test` would not have, and writes the exit code of CMD to DIR/code.
// `tree ring DIR` presses Ctrl-Break for every process of its console, and exits with 7 at once.
// `tree chime DIR` starts `tree tidy DIR`, and once DIR/beats is there, presses Ctrl-C for every
// process of its console, and exits with 7 at once. Ctrl-C is switched off in its process group.
// `tree args ARGS` prints the arguments it received.
// `tree deaf CMD ARGS` executes CMD with SIGCHLD ignored, on Unix.
// `tree shield DIR` is `tree start DIR` whose grandchild goes on after Ctrl-C and Ctrl-Break, on
// Windows.
const tree_source = "import os
import time

#include <signal.h>

fn C.SetConsoleCtrlHandler(handler voidptr, add i32) i32

// signal_of returns the system's signal number n as an os.Signal. V turns a number into an enum only
// inside unsafe.
fn signal_of(n int) os.Signal {
	return unsafe { os.Signal(n) }
}

fn note_break(_ os.Signal) {
	os.write_file(os.join_path(os.args[2], 'noted'), '') or {}
}

// wait_for returns once DIR/name is there. The folder goes when the test ends, and this program then too.
fn wait_for(dir string, name string) {
	for !os.exists(os.join_path(dir, name)) {
		if !os.exists(dir) {
			exit(1)
		}
		time.sleep(time.millisecond)
	}
}

// press starts cmd, and presses Ctrl-C (event 0) or Ctrl-Break (event 1) once DIR/beats is there,
// or no key for event -1.
fn press(dir string, event int, cmd []string) {
	$if windows {
		// under `v test` this process starts with Ctrl-C switched off
		C.SetConsoleCtrlHandler(nil, 0)
		for sig in [2, 21] { // SIGINT, SIGBREAK
			os.signal_opt(signal_of(sig), fn (_ os.Signal) {}) or { panic(err) }
		}
		mut p := os.new_process(cmd[0])
		p.set_args(cmd[1..])
		p.run()
		if event >= 0 {
			wait_for(dir, 'beats')
			C.GenerateConsoleCtrlEvent(u32(event), 0)
		}
		p.wait()
		os.write_file(os.join_path(dir, 'code'), p.code.str()) or { panic(err) }
	}
}

fn main() {
	if os.args[1] == 'args' {
		println(os.args[2..])
		return
	}
	role, dir := os.args[1], os.args[2]
	beats := os.join_path(dir, 'beats')
	if role == 'hardy' {
		for sig in [2, 21] { // SIGINT, SIGBREAK
			os.signal_opt(signal_of(sig), fn (_ os.Signal) {}) or { panic(err) }
		}
	}
	if role in ['beat', 'hardy'] {
		for _ in 0 .. 1200 {
			if os.exists(os.join_path(dir, 'stop')) || !os.exists(dir) {
				return
			}
			time.sleep(50 * time.millisecond)
			// on Windows this fails while another program, like a virus scanner, has the file open without sharing it
			mut f := os.open_append(beats) or { continue }
			f.write_string('.') or {}
			f.close()
		}
		return
	}
	if role == 'press' {
		press(dir, os.args[3].int(), os.args[4..])
		return
	}
	if role == 'open' {
		press(dir, -1, os.args[3..])
		return
	}
	if role == 'deaf' {
		$if !windows {
			// SIG_IGN, which the program executed next keeps
			os.signal_opt(signal_of(C.SIGCHLD), os.SignalHandler(voidptr(1))) or { panic(err) }
			os.execvp(os.args[2], os.args[3..])!
		}
		return
	}
	if role == 'chime' {
		$if windows {
			mut t := os.new_process(os.executable())
			t.set_args(['tidy', dir])
			t.run()
			wait_for(dir, 'beats')
			C.GenerateConsoleCtrlEvent(0, 0)
		}
		exit(7)
	}
	if role == 'ring' {
		$if windows {
			os.signal_opt(signal_of(21), fn (_ os.Signal) {}) or { panic(err) } // SIGBREAK
			C.GenerateConsoleCtrlEvent(1, 0)
		}
		exit(7)
	}
	if role == 'tidy' {
		os.signal_opt(signal_of(21), note_break) or { panic(err) } // SIGBREAK
	}
	mut p := os.new_process(os.executable())
	p.set_args([if role == 'shield' { 'hardy' } else { 'beat' }, dir])
	p.run()
	if role in ['start', 'shield'] {
		p.wait()
		return
	}
	if role == 'tidy' {
		wait_for(dir, 'noted')
		os.write_file(os.join_path(dir, 'tidied'), '')!
		return
	}
	wait_for(dir, 'beats')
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

// With --foreground the command itself is still ended at the limit. Here the command beats.
fn test_the_limit_with_foreground_ends_the_command() {
	for limit in ['1', '5', '20'] {
		dir := new_run_dir('foreground_command_${limit}')
		defer {
			stop_beats(dir)
		}
		mut p := start_timeout(['--foreground', limit, tree_exe, 'beat', dir])
		p.wait()
		assert p.code == 124
		if beats(dir) > 0 {
			assert !still_beats(dir), 'the command outlived the limit'
			return
		}
	}
	assert false, 'the command never started'
}

// `setsid` makes the command the leader of a process group. That group is not ended with --foreground.
fn test_the_limit_with_foreground_leaves_the_group_of_the_command_alone() {
	$if !linux {
		return
	}
	setsid := os.find_abs_path_of_executable('setsid') or {
		println('skip: setsid not found')
		return
	}
	dir, code := run_into_the_limit('foreground_group', ['--foreground'], [setsid])
	defer {
		stop_beats(dir)
	}
	assert code == 124
	assert still_beats(dir), 'the group of the command was ended'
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
	// `.` and an empty entry stand for the current folder
	with_path(['.'], fn () {
		check_exit_code(['vtimeout_here'], 7)
	})
	with_path([''], fn () {
		check_exit_code(['vtimeout_here'], 7)
	})
}

// The system finds some faults only when the command is started. As with GNU timeout, a script
// without `#!` then runs with sh, and one whose interpreter is missing gives 127.
fn test_a_script_is_started_as_gnu_timeout_starts_it_on_unix() {
	$if windows {
		return
	}
	dir := new_run_dir('scripts')
	check_exit_code([new_command(os.join_path(dir, 'vtimeout_plain'), 'exit 5\n', true)], 5)
	check_exit_code([
		new_command(os.join_path(dir, 'vtimeout_lost'), '#!/no/such/interpreter\nexit 5\n', true),
	], 127)
}

// A `=` in the path of a command, or of a folder of PATH, is part of the name, as for GNU timeout:
// the command is not taken for a variable setting.
fn test_a_command_with_an_equals_sign_in_its_path_runs_on_unix() {
	$if windows {
		return
	}
	dir := new_run_dir('a=b')
	prog := new_command(os.join_path(dir, 'vtimeout_equals'), '#!/bin/sh\nexit 7\n', true)
	check_exit_code([prog], 7)
	with_path([dir], fn () {
		check_exit_code(['vtimeout_equals'], 7)
	})
	old_dir := os.getwd()
	os.chdir(tree_dir)!
	defer {
		os.chdir(old_dir) or {}
	}
	check_exit_code([os.join_path('.', 'a=b', 'vtimeout_equals')], 7)
}

// A folder of PATH that may not be searched can hold the command. The exit code is what execvp
// tells, as with GNU timeout: glibc does not take the command for missing then, and it is 126;
// macOS passes over the folder, and it is 127, as with its own `timeout`. Root may search every
// folder.
fn test_a_folder_of_path_that_may_not_be_searched_counts_on_unix() {
	$if windows {
		return
	}
	if os.getuid() == 0 {
		return
	}
	dir := new_run_dir('locked')
	locked := os.join_path(dir, 'locked')
	os.mkdir(locked)!
	new_command(os.join_path(locked, 'vtimeout_locked'), '#!/bin/sh\nexit 7\n', true)
	// The folder can be searched again before the first assert, so that no run leaves behind a
	// folder that testsuite_end cannot remove.
	old_path := os.getenv('PATH')
	os.setenv('PATH', locked + os.path_delimiter + old_path, true)
	os.chmod(locked, 0)!
	mut results := []os.Result{}
	for start in [[tool_exe], [tool_exe, '--foreground']] {
		mut args := start.clone()
		args << ['60', '--', 'vtimeout_locked']
		results << os.exec(args)
	}
	os.chmod(locked, 0o755)!
	os.setenv('PATH', old_path, true)
	for res in results {
		assert res.exit_code == $if macos || freebsd { 127 } $else { 126 }, res.output
		assert res.output.contains('vtimeout_locked'), res.output
	}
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

// Options after CMD belong to the command, with or without an explicit separator.
fn test_foreground_behind_the_limit_is_not_taken_from_the_command() {
	child := ['--foreground', '--foreground=true', '--help', '--', '--foreground=false']
	for before in [['30'], ['30', '--'], ['--foreground', '30'], ['--foreground', '30', '--']] {
		mut cmd := [tool_exe]
		cmd << before
		cmd << [tree_exe, 'args']
		cmd << child
		res := os.exec(cmd)
		assert res.exit_code == 0, '${before}: ${res.output}'
		assert res.output.trim_space() == child.str(), '${before}: ${res.output}'
	}
	// behind a `--` the command, a second `v timeout`, gets it, and complains about its own limit
	for before in [['30', '--'], ['--', '30'], ['--foreground', '--', '30']] {
		mut all := [tool_exe]
		all << before
		all << [tool_exe, '--foreground', 'abc', tree_exe]
		res := os.exec(all)
		assert res.output.contains('Invalid timeout: abc'), '${before}: ${res.output}'
	}
}

// On Windows a command that is a file in the current folder is that file, also when PATH has another
// one of that name. On Unix a name without a slash is looked up in PATH, as a shell does. Here the one
// in the folder is the tree program, which ends with 0; the one in PATH is `v timeout`, which refuses
// the arguments with 125.
fn test_a_command_in_the_current_folder_and_in_path() {
	here := new_run_dir('here')
	in_path := new_run_dir('in_path')
	os.cp(tree_exe, os.join_path(here, 'probe.exe'))!
	os.cp(tool_exe, os.join_path(in_path, 'probe.exe'))!
	os.write_file(os.join_path(here, 'stop'), '')!
	mut env := os.environ()
	mut key := 'PATH'
	for name, _ in env {
		if name.to_upper() == 'PATH' {
			key = name // on Windows the name can be `Path`
		}
	}
	env[key] = in_path + os.path_delimiter + os.getenv('PATH')
	mut p := os.new_process(tool_exe)
	p.set_args(['30', 'probe.exe', 'beat', here])
	p.set_work_folder(here)
	p.set_environment(env)
	p.run()
	p.wait()
	$if windows {
		assert p.code == 0, 'the command was looked up in PATH'
	} $else {
		assert p.code == 125, 'the command was not looked up in PATH'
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

// wait_for_file reports whether `path` is there within 10 s.
fn wait_for_file(path string) bool {
	for _ in 0 .. 200 {
		if os.exists(path) {
			return true
		}
		time.sleep(50 * time.millisecond)
	}
	return false
}

// With --foreground a signal that only `v timeout` gets, not the terminal's, is passed on to the
// command, as GNU timeout does. The command notes it in DIR/got.
fn test_a_signal_is_passed_on_with_foreground() {
	$if windows {
		return
	}
	for signal, number in {
		'HUP':  1
		'INT':  2
		'QUIT': 3
		'TERM': 15
	} {
		dir := new_run_dir('foreground_signal_${signal}')
		script := 'trap \'echo > "$1/got"; exit 0\' ${signal}; echo > "$1/started"; sleep 5 & wait'
		mut p := start_timeout(['--foreground', '60', '--', 'sh', '-c', script, 'sh', dir])
		assert wait_for_file(os.join_path(dir, 'started')), signal
		assert os.exec(['kill', '-${signal}', p.pid.str()]).exit_code == 0
		p.wait()
		assert p.code == 128 + number, signal
		assert wait_for_file(os.join_path(dir, 'got')), '${signal}: the command did not get it'
	}
}

// A command that stopped itself is continued after the SIGTERM, at the limit and when a signal is
// passed on, so that it can act on it, as with GNU timeout. It notes the SIGTERM in DIR/got.
fn test_a_stopped_command_is_continued_after_its_sigterm() {
	$if windows {
		return
	}
	for flags in [[]string{}, ['--foreground']] {
		for at_limit in [true, false] {
			dir := new_run_dir('stopped_${flags.len}_${at_limit}')
			script := 'trap \'echo > "$1/got"; exit 0\' TERM; echo > "$1/started"; kill -STOP \$\$; sleep 5'
			mut args := flags.clone()
			args << [if at_limit { '1' } else { '60' }, '--', 'sh', '-c', script, 'sh', dir]
			mut p := start_timeout(args)
			assert wait_for_file(os.join_path(dir, 'started')), '${flags} ${at_limit}'
			if !at_limit {
				time.sleep(200 * time.millisecond) // until the command has stopped
				p.signal_term()
			}
			p.wait()
			assert p.code == if at_limit { 124 } else { 128 + 15 }, '${flags} ${at_limit}'
			assert wait_for_file(os.join_path(dir, 'got')), '${flags} ${at_limit}: the command did not act on it'
		}
	}
}

// When waitid fails, `v timeout` falls back to asking with waitpid whether the command still
// runs. A signal is passed on then too, and the exit code is kept. A library loaded with
// LD_PRELOAD makes waitid fail in `v timeout`; the command runs without it.
fn test_a_signal_is_passed_on_when_waitid_fails() {
	$if !linux {
		return
	}
	cc := os.find_abs_path_of_executable('cc') or {
		println('skip: no cc to build the library that makes waitid fail')
		return
	}
	dir := new_run_dir('waitid_fails')
	shim_source := os.join_path(dir, 'no_waitid.c')
	shim := os.join_path(dir, 'no_waitid.so')
	os.write_file(shim_source, '#include <errno.h>\n#include <sys/wait.h>\nint waitid(idtype_t t, id_t id, siginfo_t *info, int options) { errno = EINVAL; return -1; }\n')!
	res := os.exec([cc, '-shared', '-fPIC', '-o', shim, shim_source])
	assert res.exit_code == 0, res.output
	os.setenv('LD_PRELOAD', shim, true)
	defer {
		os.unsetenv('LD_PRELOAD')
	}
	for flags in [[]string{}, ['--foreground']] {
		run_dir := new_run_dir('waitid_fails_${flags.len}')
		script := 'trap \'echo > "$1/got"; exit 0\' TERM; echo > "$1/started"; sleep 5 & wait'
		mut args := flags.clone()
		args << ['60', '--', 'env', 'LD_PRELOAD=', 'sh', '-c', script, 'sh', run_dir]
		mut p := start_timeout(args)
		assert wait_for_file(os.join_path(run_dir, 'started')), '${flags}'
		p.signal_term()
		p.wait()
		assert p.code == 128 + 15, '${flags}'
		assert wait_for_file(os.join_path(run_dir, 'got')), '${flags}: the command did not get it'
		mut ended_args := flags.clone()
		ended_args << ['60', '--', 'env', 'LD_PRELOAD=', 'sh', '-c', 'exit 7']
		mut ended := start_timeout(ended_args)
		ended.wait()
		assert ended.code == 7, '${flags}'
	}
}

// A SIGCHLD that the caller ignores would keep `v timeout` from learning the exit code of the
// command. It gets the default action again, as in GNU timeout.
fn test_an_ignored_sigchld_does_not_lose_the_exit_code() {
	$if windows {
		return
	}
	res := os.exec([tree_exe, 'deaf', tool_exe, '30', '--', 'sh', '-c', 'exit 7'])
	assert res.exit_code == 7, res.output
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
// again. The signal still reaches what the command started: a process that notes it in DIR/got.
fn test_a_signal_counts_when_the_command_ends_by_itself() {
	$if windows {
		return
	}
	for i in 0 .. 20 {
		dir := new_run_dir('ends_by_itself_${i}')
		got := os.join_path(dir, 'got')
		ready := os.join_path(dir, 'ready')
		script := '(trap \'echo > "$1"; exit 0\' TERM; echo > "$2"; for n in 1 2 3 4 5 6 7 8 9 10; do sleep 0.5; done) & while [ ! -e "$2" ]; do sleep 0.01; done; kill -TERM \$PPID'
		mut p := start_timeout(['30', '--', 'sh', '-c', script, 'sh', got, ready])
		p.wait()
		assert p.code == 128 + 15, 'run ${i}'
		assert wait_for_file(got), 'run ${i}: what the command started did not get the signal'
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

// A Ctrl-C that comes as the command ends by itself is still passed on to what it started as a
// Ctrl-Break, with time to act on it.
fn test_a_late_ctrl_c_gives_what_the_command_started_time_to_tidy_up_on_windows() {
	$if !windows {
		return
	}
	for i in 0 .. 10 {
		dir := new_run_dir('late_ctrl_c_${i}')
		defer {
			stop_beats(dir)
		}
		mut p := os.new_process(tree_exe)
		p.set_args(['open', dir, tool_exe, '60', tree_exe, 'chime', dir])
		p.create_no_window = true // a console of its own: the key reaches all that share one
		p.run()
		p.wait()
		code := os.read_file(os.join_path(dir, 'code')) or { 'none' }
		assert code == '-1073741510', 'run ${i}' // STATUS_CONTROL_C_EXIT
		assert wait_for_file(os.join_path(dir, 'tidied')), 'run ${i}: no time to tidy up'
	}
}

// A Ctrl-Break at the console ends the command, but not a grandchild that acts on it. That one is
// ended with the job, also when the command has ended before `v timeout` looks for the key.
fn test_a_ctrl_break_ends_what_outlives_it_on_windows() {
	$if !windows {
		return
	}
	for i in 0 .. 10 {
		dir := new_run_dir('outlives_${i}')
		defer {
			stop_beats(dir)
		}
		mut p := os.new_process(tree_exe)
		p.set_args(['press', dir, '1', tool_exe, '60', tree_exe, 'shield', dir])
		p.create_no_window = true // a console of its own: the key reaches all that share one
		p.run()
		p.wait()
		code := os.read_file(os.join_path(dir, 'code')) or { 'none' }
		assert code == '-1073741510', 'run ${i}' // STATUS_CONTROL_C_EXIT
		assert !still_beats(dir), 'run ${i}: the grandchild outlived the key'
	}
}

// On Unix the command is started by a fork, and the new process has the signal handlers of
// `v timeout` and no process group of its own for a moment. The signal must end it then too.
// Started through os.Process, about 1 such signal in 3000 was lost on macOS; with the fork of
// `v timeout` itself, 0 of 3000, on Linux too. One loss in a run is still let pass. A child that
// only noted the signal lost about 1 in 50, and 300 runs failed on that in 20 tries of 20, so that
// the retries of `v test` do not hide it.
fn test_a_signal_while_the_command_starts_is_not_lost() {
	$if windows {
		return
	}
	dir := new_run_dir('early')
	ran := os.join_path(dir, 'ran')
	for i in 0 .. 300 {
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

// With --foreground a Ctrl-C at the terminal reaches the command directly, and once more from
// `v timeout`, which passes it on at once, as GNU timeout does: the command acts on it once in
// most runs, and at least once in each. Its
// trap adds a line to DIR/got each time it runs. It ignores SIGHUP: the terminal closes when
// `v timeout` has ended, which must not end the command before its trap has run.
fn test_one_ctrl_c_reaches_the_command_once_with_foreground() {
	$if !linux {
		return
	}
	script := os.find_abs_path_of_executable('script') or {
		println('skip: script not found')
		return
	}
	// The copy passed on can still come after the command has acted on the key, in a few rounds of
	// a hundred on a busy system; a copy passed on late makes it act twice in nearly every round.
	rounds := 20
	mut twice := []string{}
	for i in 0 .. rounds {
		dir := new_run_dir('ctrl_c_once_${i}')
		got := os.join_path(dir, 'got')
		started := os.join_path(dir, 'started')
		trap := 'trap "" HUP; trap \'echo int >> "$1"\' INT; echo > "$2"; i=0; while [ \$i -lt 10 ]; do i=\$((i+1)); sleep 0.1; done'
		command := '${os.quoted_path(tool_exe)} --foreground 20 -- sh -c ${os.quoted_path(trap)} sh ${os.quoted_path(got)} ${os.quoted_path(started)}'
		mut p := os.new_process(script)
		p.set_args(['-qec', command, '/dev/null'])
		p.set_redirect_stdio_merged()
		p.run()
		assert wait_for_file(started), 'run ${i}'
		p.stdin_write('\x03') // Ctrl-C at the terminal
		output := p.stdout_slurp()
		p.wait()
		p.close()
		wait_for_file(got)
		time.sleep(300 * time.millisecond) // for a second run of the trap
		lines := os.read_lines(got) or { []string{} }
		assert lines.len > 0, 'run ${i}: the command did not act on the Ctrl-C; ${output}'
		if lines.len > 1 {
			twice << 'run ${i}: ${lines.len} times'
		}
	}
	assert twice.len <= rounds / 2, 'the command acted on one Ctrl-C more than once in ${twice.len} of ${rounds} runs: ${twice}'
}

// Queue SIGTSTP in the forked child while signals are still blocked. With the default
// disposition the child stops before exec and reaches the limit. An inherited SIG_IGN
// must survive, allowing the command to exit normally.
fn test_a_pending_sigtstp_before_exec_stops_the_command() {
	$if !linux {
		return
	}
	cc := os.find_abs_path_of_executable('cc') or {
		println('skip: no cc to build the SIGTSTP startup helper')
		return
	}
	dir := new_run_dir('early_stop')
	source := os.join_path(dir, 'early_stop.c')
	shim := os.join_path(dir, 'early_stop.so')
	os.write_file(source, '#include <pthread.h>
#include <signal.h>
#include <stdlib.h>
#include <unistd.h>

static void queue_stop(void) {
    kill(getpid(), SIGTSTP);
}

__attribute__((constructor)) static void setup(void) {
    sigset_t set;
    sigemptyset(&set);
    sigaddset(&set, SIGTSTP);
    signal(SIGTSTP, getenv("VTIMEOUT_IGNORE_STOP") ? SIG_IGN : SIG_DFL);
    pthread_sigmask(SIG_UNBLOCK, &set, NULL);
    if (pthread_atfork(NULL, NULL, queue_stop) != 0) _exit(99);
}
')!
	res := os.exec([cc, '-shared', '-fPIC', '-pthread', '-o', shim, source])
	assert res.exit_code == 0, res.output
	for ignored in [false, true] {
		mut env := os.environ()
		env['LD_PRELOAD'] = shim
		if ignored {
			env['VTIMEOUT_IGNORE_STOP'] = '1'
		} else {
			env.delete('VTIMEOUT_IGNORE_STOP')
		}
		mut p := os.new_process(tool_exe)
		p.set_environment(env)
		p.set_args(['2', '--', '/bin/true'])
		p.run()
		p.wait()
		assert p.code == if ignored { 0 } else { 124 }, 'ignored=${ignored}, exit=${p.code}'
	}
}

// Ctrl-Z stops the job of a shell. Without --foreground the command is in a process group of its
// own, which the key does not reach: `v timeout` stops it, and continues it when the job goes on,
// each time.
fn test_ctrl_z_stops_the_command_too() {
	$if !linux {
		return
	}
	script := os.find_abs_path_of_executable('script') or {
		println('skip: script not found')
		return
	}
	for flags in ['', '--foreground'] {
		dir := new_run_dir('ctrl_z${flags}')
		defer {
			stop_beats(dir)
		}
		job := os.join_path(dir, 'job.sh')
		os.write_file(job, 'set -m\n"${tool_exe}" ${flags} 60 "${tree_exe}" start "${dir}"\necho stopped=\$?\nsleep 3\nfg\necho stopped=\$?\nsleep 3\nfg\necho code=\$?\n')!
		mut p := os.new_process(script)
		p.set_args(['-qec', 'bash ${os.quoted_path(job)}', '/dev/null'])
		p.set_redirect_stdio_merged()
		p.run()
		assert wait_for_beats(dir), flags
		for round in 1 .. 3 {
			p.stdin_write('\x1a') // Ctrl-Z at the terminal
			assert !still_beats(dir), '${flags} ${round}: the command went on after Ctrl-Z'
			time.sleep(2500 * time.millisecond)
			assert still_beats(dir), '${flags} ${round}: the command was not continued with the job'
		}
		stop_beats(dir)
		output := p.stdout_slurp()
		p.wait()
		p.close()
		assert output.count('stopped=148') == 2, '${flags}: ${output}'
		assert output.contains('code=0'), '${flags}: ${output}'
	}
}
