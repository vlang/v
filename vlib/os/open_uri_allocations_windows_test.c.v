// vtest vflags: -gc none -d track_heap -nocache
// On Windows `os.open_uri` converts the verb `open` and the uri to UTF-16 buffers for
// `ShellExecuteW`. Without a collector a buffer that is not freed stays allocated, so the test
// counts the live blocks of the size each buffer has, `(len + 1) * 2` bytes, around many calls.
// A block counts only when it starts with the text that buffer holds, so a block of the same
// size that holds something else, such as an error message, is not counted.
// The uri names a file that does not exist, so no program is started: `ShellExecuteW` returns
// an error, which `open_uri` does not report.
import os

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_watch_text(ascii &char, size u64)
fn C.rename_heap_live_count() int

const calls = 100

// wide_size is the size of the UTF-16 buffer that `to_wide` allocates for the ASCII text `p`.
fn wide_size(p string) u64 {
	return u64((p.len + 1) * 2)
}

// live_after_open_uri counts the live UTF-16 copies of `text` after `calls` calls with `uri`.
fn live_after_open_uri(uri string, text string) int {
	C.rename_heap_watch_text(&char(text.str), wide_size(text))
	for _ in 0 .. calls {
		os.open_uri(uri) or { panic(err) }
	}
	return C.rename_heap_live_count()
}

fn test_open_uri_frees_the_buffers_of_its_verb_and_uri() {
	// `VOPEN_URI_CMD` makes `open_uri` run a command instead of calling `ShellExecuteW`.
	os.unsetenv('VOPEN_URI_CMD')
	uri := os.join_path(os.vtmp_dir(), 'open_uri_allocations_${os.getpid()}_missing.txt')
	assert !os.exists(uri)
	assert wide_size(uri) != wide_size('open')
	// The count sees a buffer: one `to_wide` of a text that long is one live block until freed.
	C.rename_heap_watch_text(&char(uri.str), wide_size(uri))
	probe := uri.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	uri_live := live_after_open_uri(uri, uri)
	verb_live := live_after_open_uri(uri, 'open')
	assert [uri_live, verb_live] == [0, 0], 'live buffers after: the uri, the verb'
}
