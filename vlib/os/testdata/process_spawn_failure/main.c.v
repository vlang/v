module main

import os

#flag @DIR/wrap.c
#flag -Wl,--wrap=fork,--wrap=kill

fn C.process_wrap_set_fail_fork(int)
fn C.process_wrap_kill_calls() int
fn C.process_wrap_last_kill_pid() int
fn C.process_wrap_last_kill_signal() int
fn C.process_wrap_open_fds() int

fn require(ok bool, message string) {
	if !ok {
		eprintln(message)
		exit(77)
	}
}

fn require_no_kill(context string) {
	calls := C.process_wrap_kill_calls()
	require(calls == 0, '${context}: fired ${calls} kill calls, last pid ${C.process_wrap_last_kill_pid()} signal ${C.process_wrap_last_kill_signal()}')
}

fn main() {
	true_path := os.find_abs_path_of_executable('true') or { panic(err) }
	// Force the fork path, then make fork fail with EAGAIN.
	fds_before := C.process_wrap_open_fds()
	mut failed := os.new_process(true_path)
	failed.set_work_folder(os.temp_dir())
	failed.set_redirect_stdio()
	failed.run()
	require(failed.status == .aborted, 'status after failed fork: ${failed.status}')
	require(failed.pid < 0, 'pid after failed fork: ${failed.pid}')
	require(failed.code == -1, 'code after failed fork: ${failed.code}')
	require(failed.err.len > 0, 'error after failed fork is empty')
	require(C.process_wrap_open_fds() == fds_before, 'failed spawn leaked descriptors')
	require(failed.status == .aborted, 'status changed after failed fork check')
	// The aborted process must not send any signal.
	failed.signal_kill()
	failed.signal_term()
	failed.signal_pgkill()
	failed.signal_stop()
	failed.signal_continue()
	require_no_kill('failed spawn signals')
	require(failed.status == .aborted, 'failed spawn status changed by signals')
	failed.wait()
	failed.close()
	// While running, a process with a pid below 1 must not send signals either.
	mut invalid := os.new_process(true_path)
	for pid in [-2, -1, 0] {
		invalid.pid = pid
		invalid.status = .running
		invalid.signal_kill()
		invalid.signal_term()
		invalid.signal_pgkill()
		invalid.signal_stop()
		require_no_kill('pid ${pid} signals')
		require(invalid.status == .running, 'pid ${pid} status changed by running signals')
		invalid.status = .stopped
		invalid.signal_continue()
		require_no_kill('pid ${pid} continue')
		require(invalid.status == .stopped, 'pid ${pid} status changed by continue')
	}
	// A normal spawn after a failed one still works.
	C.process_wrap_set_fail_fork(0)
	mut ok := os.new_process(true_path)
	ok.run()
	require(ok.status == .running, 'normal spawn status: ${ok.status}')
	require(ok.pid > 0, 'normal spawn pid: ${ok.pid}')
	ok.wait()
	require(ok.code == 0, 'normal spawn code: ${ok.code} ${ok.err}')
	ok.close()
	require_no_kill('normal spawn')
	println('process spawn failure passed')
}
