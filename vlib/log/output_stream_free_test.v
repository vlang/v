// vtest build: (linux || macos) && !sanitized_job?
// vtest vflags: -gc none
// Without a GC every allocation that is not freed explicitly is leaked, so the
// growth of RSS shows whether a Log allocates anything for its default
// `output_stream`, that `Log.free()` or `set_output_stream()` do not release.
// Each create/free cycle used to leak a 24-32 byte heap copy of stderr, see
// issue #33871. All loggers now share one stderr stream instead.
module log

import io
import os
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

// stream_object returns the address of the os.File that `w` writes to, or nil.
fn stream_object(w io.Writer) voidptr {
	if w is os.File {
		return voidptr(&w)
	}
	return unsafe { nil }
}

fn test_loggers_share_the_default_streams() {
	a := Log{}
	b := &ThreadSafeLog{}
	assert stream_object(a.output_stream) == voidptr(stderr)
	assert stream_object(b.output_stream) == voidptr(stderr)
	use_stdout()
	logger := unsafe { &ThreadSafeLog(default_logger) }
	assert stream_object(logger.output_stream) == voidptr(stdout)
	set_logger(new_thread_safe_log())
}

fn test_copies_of_a_log_can_be_freed_and_used_independently() {
	mut a := Log{}
	a.set_level(.disabled)
	mut b := a
	unsafe {
		a.free()
		b.free()
	}
	mut w := &NullWriter{}
	b.set_output_stream(w)
	b.set_level(.info)
	b.info('through the copy')
	assert w.writes == 1
	assert stream_object(a.output_stream) == voidptr(stderr)
	unsafe { free(w) }
}

fn log_from_thread(mut x ThreadSafeLog, n int) {
	for _ in 0 .. n {
		x.info('x')
	}
}

fn test_thread_safe_log_set_output_stream_while_another_thread_logs() {
	n := 20_000
	mut x := new_thread_safe_log()
	x.set_level(.info)
	mut w1 := &NullWriter{}
	mut w2 := &NullWriter{}
	x.set_output_stream(w1)
	t := spawn log_from_thread(mut x, n)
	for i in 0 .. 1000 {
		x.set_output_stream(if i % 2 == 0 { w2 } else { w1 })
	}
	t.wait()
	assert w1.writes + w2.writes == n
	unsafe {
		x.free()
		free(x)
	}
}
