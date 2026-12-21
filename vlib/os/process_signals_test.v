// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module os

fn sleeper_process() &Process {
	mut p := $if windows { new_process('ping.exe') } $else { new_process('sleep') }
	$if windows {
		p.set_args(['-n', '10', '127.0.0.1'])
	} $else {
		p.set_args(['10'])
	}
	return p
}

fn test_stop_continue_and_term() {
	mut p := sleeper_process()
	p.run()
	assert p.is_alive()
	p.signal_stop()
	assert p.status == .stopped
	p.signal_continue()
	assert p.status == .running
	p.signal_term()
	p.wait()
	assert !p.is_alive()
	p.close()
	unsafe { p.free() }
}

fn test_stderr_read_reads_what_the_child_wrote() {
	mut p := $if windows { new_process('cmd.exe') } $else { new_process('sh') }
	$if windows {
		p.set_args(['/c', 'echo oops 1>&2'])
	} $else {
		p.set_args(['-c', 'echo oops >&2'])
	}
	p.set_redirect_stdio()
	p.run()
	p.wait()
	assert p.stderr_read().trim_space() == 'oops'
	p.close()
	unsafe { p.free() }
}
