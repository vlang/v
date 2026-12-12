// vtest build: (linux || macos) && !sanitized_job?
// vtest vflags: -gc none
// Without a GC every allocation that is not freed explicitly is leaked, so the
// growth of RSS shows whether `Log.free()` and `set_output_stream()` release the
// boxed default `output_stream` (a heap copy of stderr) that each Log owns.
// Each create/free cycle used to leak 24-32 bytes, see issue #33871.
module log

import runtime

const cycles = 200_000
// the leak was ~6 MB for `cycles` iterations; allow for allocator noise
const max_growth = 1024 * 1024

struct NullWriter {
mut:
	writes int
}

fn (mut w NullWriter) write(buf []u8) !int {
	w.writes++
	return buf.len
}

fn rss_growth(cb fn ()) i64 {
	// warm up, so that one-time allocations are not counted
	cb()
	before := runtime.used_memory() or { panic(err) }
	for _ in 0 .. cycles {
		cb()
	}
	after := runtime.used_memory() or { panic(err) }
	return i64(after) - i64(before)
}

fn create_and_free_log() {
	mut l := &Log{}
	unsafe {
		l.free()
		free(l)
	}
}

fn create_and_free_thread_safe_log() {
	mut l := &ThreadSafeLog{}
	unsafe {
		l.free()
		free(l)
	}
}

fn replace_stream_and_free_log() {
	mut w := NullWriter{}
	mut l := &Log{}
	l.set_output_stream(&w)
	unsafe {
		l.free()
		free(l)
	}
}

fn test_log_free_releases_the_default_output_stream() {
	growth := rss_growth(create_and_free_log)
	assert growth < max_growth, 'Log.free() leaked: RSS grew by ${growth} bytes'
}

fn test_thread_safe_log_free_releases_the_default_output_stream() {
	growth := rss_growth(create_and_free_thread_safe_log)
	assert growth < max_growth, 'ThreadSafeLog.free() leaked: RSS grew by ${growth} bytes'
}

fn test_set_output_stream_releases_the_default_output_stream() {
	growth := rss_growth(replace_stream_and_free_log)
	assert growth < max_growth, 'set_output_stream() leaked: RSS grew by ${growth} bytes'
}

fn test_a_stream_set_by_the_caller_is_not_freed_by_the_log() {
	mut w := &NullWriter{}
	mut l := &Log{}
	assert l.owns_output_stream
	l.set_output_stream(w)
	assert !l.owns_output_stream
	l.info('still owned by the caller')
	unsafe { l.free() }
	assert w.writes == 1
	w.writes = 42
	assert w.writes == 42
}

fn test_use_stdout_logger_owns_its_stdout_box() {
	use_stdout()
	logger := unsafe { &ThreadSafeLog(default_logger) }
	assert logger.owns_output_stream
	set_logger(new_thread_safe_log())
}
