module log

import io
import sync

// ThreadSafeLog embeds Log, and adds a mutex field.
// It uses the mutex to synchronise accesses to the embedded Log.
pub struct ThreadSafeLog {
	Log
pub mut:
	mu &sync.Mutex = sync.new_mutex()
}

// new_thread_safe_log returns a new log structure, whose methods are safe
// to call by multiple threads.
pub fn new_thread_safe_log() &ThreadSafeLog {
	slevel := $d('log_default_level', 'info')
	level := level_from_tag(slevel.to_upper()) or { panic('invalid log_default_level: ${slevel}') }
	mut x := &ThreadSafeLog{
		level: level
	}
	return x
}

// free frees the given ThreadSafeLog instance. It must not be called while
// another thread can still use the logger.
@[unsafe]
pub fn (mut x ThreadSafeLog) free() {
	unsafe {
		// make sure other threads are not in the blocks protected by the mutex:
		if x.mu.try_lock() {
			x.mu.unlock()
		}
		x.mu.destroy()
		free(x.mu)
		x.mu = nil
		x.Log.free()
	}
}

// set_level changes the log level
pub fn (mut x ThreadSafeLog) set_level(level Level) {
	if unsafe { x.mu == 0 } {
		return
	}
	x.mu.lock()
	x.Log.set_level(level)
	x.mu.unlock()
}

// set_always_flush called with true, will make the log flush after every single .fatal(), .error(), .warn(), .info(), .debug() call.
// That can be much slower, if you plan to do lots of frequent calls, but if your program exits early or crashes, your logs will be more complete.
pub fn (mut x ThreadSafeLog) set_always_flush(should_flush bool) {
	if unsafe { x.mu == 0 } {
		return
	}
	x.mu.lock()
	x.Log.set_always_flush(should_flush)
	x.mu.unlock()
}

// set_output_stream changes the output stream, while no other thread is writing to it.
// See `Log.set_output_stream` for who owns `stream`.
pub fn (mut x ThreadSafeLog) set_output_stream(stream io.Writer) {
	if unsafe { x.mu == 0 } {
		return
	}
	x.mu.lock()
	x.Log.set_output_stream(stream)
	x.mu.unlock()
}

// debug logs a debug message
pub fn (mut x ThreadSafeLog) debug(s string) {
	if unsafe { x.mu == 0 } {
		return
	}
	x.mu.lock()
	x.Log.debug(s)
	x.mu.unlock()
}

// info logs an info messagep
pub fn (mut x ThreadSafeLog) info(s string) {
	if unsafe { x.mu == 0 } {
		return
	}
	x.mu.lock()
	x.Log.info(s)
	x.mu.unlock()
}

// warn logs a warning message
pub fn (mut x ThreadSafeLog) warn(s string) {
	if unsafe { x.mu == 0 } {
		return
	}
	x.mu.lock()
	x.Log.warn(s)
	x.mu.unlock()
}

// error logs an error message
pub fn (mut x ThreadSafeLog) error(s string) {
	if unsafe { x.mu == 0 } {
		return
	}
	x.mu.lock()
	x.Log.error(s)
	x.mu.unlock()
}

// fatal logs a fatal message, and panics
@[noreturn]
pub fn (mut x ThreadSafeLog) fatal(s string) {
	if unsafe { x.mu == 0 } {
		panic(s)
	}
	x.mu.lock()
	defer {
		// TODO: Log.fatal() is marked as noreturn, but this defer is allowed.
		// Think whether it should be, or if it should be a compiler notice at least,
		// since it would not be reached at all (.fatal() panics).
		x.mu.unlock()
	}
	x.Log.fatal(s)
}

// get_level calls Log.get_level while holding the logger mutex.
pub fn (x &ThreadSafeLog) get_level() Level {
	mut mu := x.mu
	mu.lock()
	defer { mu.unlock() }
	return x.Log.get_level()
}

// set_full_logpath calls Log.set_full_logpath while holding the logger mutex.
pub fn (mut x ThreadSafeLog) set_full_logpath(full_log_path string) {
	x.mu.lock()
	defer { x.mu.unlock() }
	x.Log.set_full_logpath(full_log_path)
}

// set_output_label calls Log.set_output_label while holding the logger mutex.
pub fn (mut x ThreadSafeLog) set_output_label(label string) {
	x.mu.lock()
	defer { x.mu.unlock() }
	x.Log.set_output_label(label)
}

// set_output_path calls Log.set_output_path while holding the logger mutex.
pub fn (mut x ThreadSafeLog) set_output_path(output_file_path string) {
	x.mu.lock()
	defer { x.mu.unlock() }
	x.Log.set_output_path(output_file_path)
}

// log_to_console_too calls Log.log_to_console_too while holding the logger mutex.
pub fn (mut x ThreadSafeLog) log_to_console_too() {
	x.mu.lock()
	defer { x.mu.unlock() }
	x.Log.log_to_console_too()
}

// flush calls Log.flush while holding the logger mutex.
pub fn (mut x ThreadSafeLog) flush() {
	x.mu.lock()
	defer { x.mu.unlock() }
	x.Log.flush()
}

// close calls Log.close while holding the logger mutex.
pub fn (mut x ThreadSafeLog) close() {
	x.mu.lock()
	defer { x.mu.unlock() }
	x.Log.close()
}

// reopen calls Log.reopen while holding the logger mutex.
pub fn (mut x ThreadSafeLog) reopen() ! {
	x.mu.lock()
	defer { x.mu.unlock() }
	x.Log.reopen()!
}

// send_output calls Log.send_output while holding the logger mutex.
pub fn (mut x ThreadSafeLog) send_output(s &string, level Level) {
	x.mu.lock()
	defer { x.mu.unlock() }
	x.Log.send_output(s, level)
}

// set_time_format calls Log.set_time_format while holding the logger mutex.
pub fn (mut x ThreadSafeLog) set_time_format(f TimeFormat) {
	x.mu.lock()
	defer { x.mu.unlock() }
	x.Log.set_time_format(f)
}

// get_time_format calls Log.get_time_format while holding the logger mutex.
pub fn (x &ThreadSafeLog) get_time_format() TimeFormat {
	mut mu := x.mu
	mu.lock()
	defer { mu.unlock() }
	return x.Log.get_time_format()
}

// set_custom_time_format calls Log.set_custom_time_format while holding the logger mutex.
pub fn (mut x ThreadSafeLog) set_custom_time_format(f string) {
	x.mu.lock()
	defer { x.mu.unlock() }
	x.Log.set_custom_time_format(f)
}

// get_custom_time_format calls Log.get_custom_time_format while holding the logger mutex.
pub fn (x &ThreadSafeLog) get_custom_time_format() string {
	mut mu := x.mu
	mu.lock()
	defer { mu.unlock() }
	return x.Log.get_custom_time_format()
}

// set_short_tag calls Log.set_short_tag while holding the logger mutex.
pub fn (mut x ThreadSafeLog) set_short_tag(enabled bool) {
	x.mu.lock()
	defer { x.mu.unlock() }
	x.Log.set_short_tag(enabled)
}

// get_short_tag calls Log.get_short_tag while holding the logger mutex.
pub fn (x &ThreadSafeLog) get_short_tag() bool {
	mut mu := x.mu
	mu.lock()
	defer { mu.unlock() }
	return x.Log.get_short_tag()
}

// set_local_time calls Log.set_local_time while holding the logger mutex.
pub fn (mut x ThreadSafeLog) set_local_time(enabled bool) {
	x.mu.lock()
	defer { x.mu.unlock() }
	x.Log.set_local_time(enabled)
}

// get_local_time calls Log.get_local_time while holding the logger mutex.
pub fn (x &ThreadSafeLog) get_local_time() bool {
	mut mu := x.mu
	mu.lock()
	defer { mu.unlock() }
	return x.Log.get_local_time()
}
