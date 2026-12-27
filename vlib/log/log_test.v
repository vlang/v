module log

import sync
import json2
import os
import rand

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

fn slog_setup() (string, string) {
	lfolder := os.join_path(os.vtmp_dir(), rand.ulid())
	lpath := os.join_path(lfolder, 'current.log')
	os.mkdir_all(lfolder) or { panic('mkdir: ${err}') }
	return lfolder, lpath
}

fn test_structured_json_fields() {
	lfolder, lpath := slog_setup()
	mut l := new_thread_safe_log()
	l.set_level(.debug)
	l.set_full_logpath(lpath)
	l.info_with('request done', {
		'method': 'GET'
		'path':   '/api/users'
		'status': '200'
	})
	l.flush()
	l.close()
	content := os.read_file(lpath) or { panic('read: ${err}') }
	assert content.starts_with('{'), 'structured output must be a JSON object'
	assert content.contains('"msg":"request done"')
	assert content.contains('"method":"GET"')
	assert content.contains('"path":"/api/users"')
	assert content.contains('"status":"200"')
	assert content.contains('"level":"info"')
	assert content.ends_with('\n'), 'one record per line'
	os.rmdir_all(lfolder) or {}
}

fn test_structured_stable_field_order() {
	lfolder, lpath := slog_setup()
	mut l := new_thread_safe_log()
	l.set_full_logpath(lpath)
	l.warn_with('m', {
		'zeta':  '1'
		'alpha': '2'
	})
	l.flush()
	l.close()
	content := os.read_file(lpath) or { panic('read: ${err}') }
	a := content.index('"alpha"') or { -1 }
	z := content.index('"zeta"') or { -1 }
	assert a >= 0 && z >= 0 && a < z, 'fields must be sorted by key'
	os.rmdir_all(lfolder) or {}
}

fn test_structured_escapes_values() {
	lfolder, lpath := slog_setup()
	mut l := new_thread_safe_log()
	l.set_full_logpath(lpath)
	l.error_with('say "hi" \\ path', {
		'key': 'v"a\\l'
	})
	l.flush()
	l.close()
	content := os.read_file(lpath) or { panic('read: ${err}') }
	assert content.contains(r'"msg":"say \"hi\" \\ path"'), 'quotes and backslashes must be escaped'
	assert content.contains(r'"key":"v\"a\\l"')
	assert content.trim_space().all_before('\n') == content.trim_space(), 'escaping must not break the single-line record'
	os.rmdir_all(lfolder) or {}
}

fn test_structured_respects_level() {
	lfolder, lpath := slog_setup()
	mut l := new_thread_safe_log()
	l.set_level(.warn)
	l.set_full_logpath(lpath)
	l.info_with('hidden', {
		'k': 'v'
	})
	l.warn_with('shown', {
		'k': 'v'
	})
	l.flush()
	l.close()
	content := os.read_file(lpath) or { panic('read: ${err}') }
	assert !content.contains('hidden'), 'level filtering must apply to structured calls'
	assert content.contains('shown')
	os.rmdir_all(lfolder) or {}
}

fn test_plain_text_mode_unchanged() {
	lfolder, lpath := slog_setup()
	mut l := new_thread_safe_log()
	l.set_full_logpath(lpath)
	l.info('plain message')
	l.flush()
	l.close()
	content := os.read_file(lpath) or { panic('read: ${err}') }
	assert !content.starts_with('{'), 'plain methods must stay text-formatted'
	assert content.contains('plain message')
	assert content.contains('[INFO'), 'plain tag must be unchanged'
	os.rmdir_all(lfolder) or {}
}

fn test_structured_control_characters_and_reserved_keys() {
	lfolder, lpath := slog_setup()
	defer { os.rmdir_all(lfolder) or {} }
	mut l := new_thread_safe_log()
	l.set_full_logpath(lpath)
	controls := []u8{len: 32, init: u8(index)}.bytestr()
	l.info_with(controls, {
		'time':   'fake time'
		'level':  'fake level'
		'msg':    'fake message'
		controls: controls
	})
	l.close()
	content := os.read_file(lpath)!
	record := json2.decode[map[string]string](content)!
	assert record['msg'] == controls
	assert record['level'] == 'info'
	assert record['time'] != 'fake time'
	assert record[controls] == controls
	assert content.count('\n') == 1
}

fn test_structured_thread_safe_records() {
	lfolder, lpath := slog_setup()
	defer { os.rmdir_all(lfolder) or {} }
	mut l := new_thread_safe_log()
	l.set_full_logpath(lpath)
	mut tasks := []thread{cap: 4}
	for worker in 0 .. 4 {
		tasks << spawn fn [mut l, worker] () {
			for entry in 0 .. 25 {
				l.info_with('parallel', {
					'worker': worker.str()
					'entry':  entry.str()
				})
			}
		}()
	}
	tasks.wait()
	l.close()
	lines := os.read_lines(lpath)!
	assert lines.len == 100
	mut seen := map[string]bool{}
	for line in lines {
		record := json2.decode[map[string]string](line)!
		assert record['msg'] == 'parallel'
		seen[record['worker'] + ':' + record['entry']] = true
	}
	assert seen.len == 100
}

fn test_reopen() {
	if os.user_os() == 'windows' && os.getenv('SKIP_TEST_REOPEN') == '' {
		eprintln('skip renaming and reopening a log file on windows')
		return
	}
	lfolder := os.join_path(os.vtmp_dir(), rand.ulid())
	lpath1 := os.join_path(lfolder, 'current.log')
	lpath2 := os.join_path(lfolder, 'current.log.2')
	os.mkdir_all(lfolder)!

	dump(lfolder)
	mut l := new_thread_safe_log()
	l.set_level(.debug)
	l.set_full_logpath(lpath1)
	l.warn('one warning')
	l.error('one error')
	// simulate a log rotation, by moving the log file
	os.rename(lpath1, lpath2)!
	l.warn('another warning')
	// call reopen, note that the message from above, should be in the new file lpath2:
	l.reopen()!
	l.warn('third warning')
	l.flush()
	l.close()
	lcontent1 := os.read_file(lpath1)!
	lcontent2 := os.read_file(lpath2)!
	assert lcontent1.len > 0
	assert lcontent2.len > 0
	// the rotated log should have all messages before the l.reopen() call:
	assert lcontent2.contains('one warning')
	assert lcontent2.contains('one error')
	assert lcontent2.contains('another warning')
	// the log file that was reopened, should have only the new message:
	assert lcontent1.contains('third warning')
	assert !lcontent1.contains('one warning')

	os.rmdir_all(lfolder) or {}
}

fn test_set_always_flush() {
	lfolder := os.join_path(os.vtmp_dir(), rand.ulid())
	lpath1 := os.join_path(lfolder, 'current.log')
	os.mkdir_all(lfolder)!
	defer {
		os.rmdir_all(lfolder) or {}
	}
	dump(lfolder)
	mut l := Log{}
	l.set_level(.info)
	l.set_full_logpath(lpath1)
	l.set_always_flush(true)
	l.warn('one warning')
	l.info('one info message')
	l.error('one error')
	l.close()
	lcontent1 := os.read_file(lpath1)!
	assert lcontent1.len > 0
	assert lcontent1.contains('one warning')
	assert lcontent1.contains('one error')
	assert lcontent1.contains('one info message')
}

fn log_mutable_statements(mut l Log) {
	println(@FN + ' start')
	l.info('info')
	l.warn('warn')
	l.error('error')
	l.debug('no output for debug')
	l.set_level(.debug)
	l.debug('debug now')
	l.set_level(level_from_tag('INFO') or { Level.disabled })
	l.info('info again')
	l.set_level(level_from_tag('') or { Level.disabled })
	l.error('no output anymore')
	println(@FN + ' end')
}

fn logger_mutable_statements(mut l Logger) {
	println(@FN + ' start')
	// the given logger instance could have a level to filter some levels used here
	l.info('info')
	l.warn('warn')
	l.error('error')
	l.debug('no output for debug')
	l.set_level(.debug) // change logging level, now part of the Logger interface
	l.debug('output for debug now')
	l.info('output for info now')
	println(@FN + ' end')
}

// Note that Log and Logger methods requires a mutable instance

// new_log create and return a new Log reference
pub fn new_log() &Log {
	return &Log{
		level: .info
	} // reference needed for its parallel usage
}

// new_log_as_logger create and return a new Log reference as a generic Logger
pub fn new_log_as_logger() &Logger {
	return &Log{
		level: .info
	} // reference needed for its parallel usage
}

fn test_log_mutable() {
	println(@FN + ' start')
	mut l := Log{}
	l.set_level(.info)
	log_mutable_statements(mut l)
	assert true
	println(@FN + ' end')
}

fn test_log_mutable_reference() {
	println(@FN + ' start')
	mut l := new_log()
	assert typeof(l).name == '&log.Log'
	t := spawn log_mutable_statements(mut l)
	t.wait()
	assert true
	println(@FN + ' end')
}

fn test_logger_mutable_reference() {
	println(@FN + ' start')
	// get log as Logger and use it
	mut logger := new_log_as_logger()
	logger.set_level(.warn)
	assert typeof(logger).name == '&log.Logger'
	t := spawn logger_mutable_statements(mut logger)
	t.wait()
	assert true
	println(@FN + ' end')
}

fn test_log_mutable_short_tag() {
	println(@FN + ' start')
	mut l := Log{}
	l.set_level(.info)
	l.set_short_tag(true)
	log_mutable_statements(mut l)
	assert true
	println(@FN + ' end')
}

fn test_level_from_tag() ? {
	assert level_from_tag('INFO')? == .info
	assert level_from_tag('FATAL')? == .fatal
	assert level_from_tag('WARN')? == .warn
	assert level_from_tag('ERROR')? == .error
	assert level_from_tag('DEBUG')? == .debug
	assert level_from_tag('I')? == .info
	assert level_from_tag('F')? == .fatal
	assert level_from_tag('W')? == .warn
	assert level_from_tag('E')? == .error
	assert level_from_tag('D')? == .debug

	invalid := ['', 'FOO', 'nope']

	for value in invalid {
		mut passed := false
		level_from_tag(value) or { passed = true }
		assert passed
	}
}

fn test_target_from_label() ? {
	assert target_from_label('console')? == .console
	assert target_from_label('file')? == .file
	assert target_from_label('both')? == .both

	invalid := ['', 'FOO', 'nope']

	for value in invalid {
		mut passed := false
		target_from_label(value) or { passed = true }
		assert passed
	}
}

fn test_log_time_format() {
	println(@FN + ' start')
	mut l := Log{}
	l.set_level(.info)
	l.set_time_format(.tf_rfc3339_nano)
	assert TimeFormat.tf_rfc3339_nano == l.get_time_format()
	l.info('${@FN} rfc3339_nano == YYYY-MM-DDTHH:mm:ss.123456789Z')
	l.set_time_format(.tf_ymmdd)
	assert TimeFormat.tf_ymmdd == l.get_time_format()
	l.info('${@FN} ymmdd == YYYY-MM-DD')
	l.set_custom_time_format('MMMM Do YY N kk:mm:ss A')
	assert TimeFormat.tf_custom_format == l.get_time_format()
	l.info('${@FN} custom like January 1st 22 AD 13:45:33 PM')
	assert true
	l.set_time_format(.tf_default)
	l.set_local_time(true)
	l.info('${@FN} time log in local time')
	assert l.get_local_time()
	l.set_local_time(false)
	l.info('${@FN} time log in utc time')
	assert !l.get_local_time()
	println(@FN + ' end')
}

fn make_error() ?string {
	return 'ok'
}

fn test_log_default_fatal_has_noreturn() {
	_ := make_error() or { fatal('error') }
}

// RecordingWriter implements io.Writer inside this module so the interface
// method table is generated locally.
struct RecordingWriter {
mut:
	lines []string
}

fn (mut w RecordingWriter) write(buf []u8) !int {
	w.lines << buf.bytestr()
	return buf.len
}

fn messages_that_passed(mut l Log) []string {
	mut w := RecordingWriter{}
	l.set_output_stream(&w)
	l.debug('m-debug')
	l.info('m-info')
	l.warn('m-warn')
	l.error('m-error')
	mut passed := []string{}
	for name in ['m-debug', 'm-info', 'm-warn', 'm-error'] {
		for line in w.lines {
			if line.contains(name) {
				passed << name
				break
			}
		}
	}
	return passed
}

fn restore_default_logger() {
	set_logger(new_thread_safe_log())
}

fn test_log_get_level_starts_at_debug() {
	mut l := Log{}
	assert l.get_level() == .debug
}

fn test_log_set_level_changes_get_level() {
	mut l := Log{}
	for level in [Level.disabled, .fatal, .error, .warn, .info, .debug] {
		l.set_level(level)
		assert l.get_level() == level
	}
}

fn test_log_level_filter_passes_the_requested_level_and_above() {
	mut l := Log{
		level: .debug
	}
	assert messages_that_passed(mut l) == ['m-debug', 'm-info', 'm-warn', 'm-error']
	l.set_level(.info)
	assert messages_that_passed(mut l) == ['m-info', 'm-warn', 'm-error']
	l.set_level(.warn)
	assert messages_that_passed(mut l) == ['m-warn', 'm-error']
	l.set_level(.error)
	assert messages_that_passed(mut l) == ['m-error']
	l.set_level(.fatal)
	assert messages_that_passed(mut l) == []string{}
	l.set_level(.disabled)
	assert messages_that_passed(mut l) == []string{}
}

fn test_default_get_level_reads_the_default_logger() {
	assert get_level() == .info
	set_level(.warn)
	assert get_level() == .warn
	set_level(.debug)
	assert get_level() == .debug
	set_level(.info)
	assert get_level() == .info
}

fn test_set_logger_swaps_the_default_logger() {
	mut custom := &ThreadSafeLog{}
	custom.set_level(.error)
	set_logger(custom)
	assert get_level() == .error
	assert unsafe { get_logger().get_level() } == .error
	// The module-level helpers follow the default logger.
	set_level(.warn)
	assert unsafe { get_logger().get_level() } == .warn
}

fn test_use_stdout_installs_a_fresh_usable_default_logger() {
	slevel := $d('log_default_level', 'info')
	expected := level_from_tag(slevel.to_upper()) or { panic('invalid test log level') }
	use_stdout()
	assert get_level() == expected
	set_level(.warn)
	assert get_level() == .warn
	set_level(expected)
	assert get_level() == expected
}

fn test_log_to_console_too_writes_to_stream_and_file() {
	lfolder, lpath := slog_setup()
	defer { os.rmdir_all(lfolder) or {} }
	mut l := Log{}
	l.set_full_logpath(lpath)
	// It has to come after the output path is set.
	l.log_to_console_too()
	mut w := RecordingWriter{}
	l.set_output_stream(&w)
	l.warn('to both places')
	l.flush()
	l.close()
	content := os.read_file(lpath)!
	assert content.contains('to both places')
	assert w.lines.len > 0
	assert w.lines[0].contains('to both places')
}

fn test_log_reopen_on_console_is_a_noop() {
	mut l := Log{}
	l.reopen()!
}

fn test_log_accessors_round_trip() {
	mut l := Log{}
	assert !l.get_short_tag()
	l.set_short_tag(true)
	assert l.get_short_tag()
	assert l.get_custom_time_format() == 'MMMM Do YY N kk:mm:ss A'
	l.set_custom_time_format('YYYY-MM-DD')
	assert l.get_custom_time_format() == 'YYYY-MM-DD'
	assert l.get_time_format() == .tf_custom_format
}

fn test_thread_safe_error_and_debug_with() {
	lfolder, lpath := slog_setup()
	defer { os.rmdir_all(lfolder) or {} }
	mut l := new_thread_safe_log()
	l.set_level(.debug)
	l.set_full_logpath(lpath)
	l.set_always_flush(true)
	l.set_always_flush(false)
	l.error('plain error through the mutex')
	l.debug_with('structured debug', {
		'k': 'v'
	})
	l.flush()
	l.close()
	content := os.read_file(lpath)!
	assert content.contains('plain error through the mutex')
	assert content.contains('"msg":"structured debug"')
	assert content.contains('"k":"v"')
}

fn test_default_logger_set_always_flush() {
	// The default logger is a ThreadSafeLog, so the module level wrapper
	// covers both forwarding and the mutex protected implementation.
	set_always_flush(true)
	set_always_flush(false)
}

fn test_thread_safe_log_reconfiguration_retains_both_targets() ! {
	lfolder, lpath := slog_setup()
	defer { os.rmdir_all(lfolder) or {} }
	mut logger := new_thread_safe_log()
	mut w := RecordingWriter{}
	logger.set_output_stream(&w)
	logger.set_full_logpath(lpath)
	logger.log_to_console_too()
	logger.log_to_console_too()
	logger.set_output_label('rotated.log')
	logger.set_output_path(lfolder)
	logger.reopen()!
	logger.set_short_tag(true)
	assert logger.get_short_tag()
	logger.set_local_time(true)
	assert logger.get_local_time()
	logger.set_custom_time_format('YYYY')
	assert logger.get_custom_time_format() == 'YYYY'
	logger.warn('after rotation')
	logger.flush()
	logger.close()
	assert w.lines.last().contains('after rotation')
	assert os.read_file(os.join_path(lfolder, 'rotated.log'))!.contains('after rotation')
}
