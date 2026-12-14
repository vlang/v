module log

import sync

fn test_use_stdout_respects_default_log_level() {
	slevel := $d('log_default_level', 'info')
	expected := level_from_tag(slevel.to_upper()) or { panic('invalid test log level') }
	set_level(.disabled)
	use_stdout()
	assert get_level() == expected
}

fn test_default_log_instance() {
	previous_level := get_level()
	defer { set_level(previous_level) }
	println(@FN + ' start')
	info('info')
	warn('warn')
	error('error')
	debug('no output for debug')
	println('^^^ there should be no `no output for debug` shown above')
	set_level(.debug)
	debug('debug now')
	println('^^^ there should be `debug now` shown above')
	set_level(level_from_tag('INFO') or { Level.disabled })
	info('info again')
	debug('no output for debug')
	set_level(level_from_tag('') or { Level.disabled })
	error('no output anymore')
	println('^^^ there should be no `no output anymore` shown above')
	println(@FN + ' end')
}

fn log_messages(tidx int, mut barrier sync.Barrier) {
	_ = barrier.wait()
	for i in 0 .. 3 {
		debug('hi from thread ${tidx}')
	}
}

fn test_default_log_instance_used_in_multiple_threads() {
	previous_level := get_level()
	defer { set_level(previous_level) }
	eprintln('\n${@METHOD} start')
	set_level(.debug)
	thread_count := 3
	mut barrier := sync.new_barrier(thread_count)
	mut threads := []thread{cap: thread_count}
	for tidx in 0 .. thread_count {
		threads << spawn log_messages(tidx, mut barrier)
	}
	threads.wait()
}
