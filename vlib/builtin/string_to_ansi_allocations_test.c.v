// vtest vflags: -gc none -d track_heap -nocache
// `string_to_ansi_not_null_terminated` converts its argument to a UTF-16 buffer with `to_wide`,
// on every OS. Without a collector a buffer that is not freed stays allocated, so the test counts
// the live blocks of the size that buffer has, `(len + 1) * 2` bytes, around many calls.

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_live_count() int

const calls = 100

fn test_string_to_ansi_not_null_terminated_frees_its_wide_buffer() {
	text := 'an ASCII text for string_to_ansi'
	size := u64((text.len + 1) * 2)
	// The count sees a buffer: one `to_wide` of a text that long is one live block until freed.
	C.rename_heap_watch(size)
	probe := text.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	C.rename_heap_watch(size)
	expected := text.bytes()
	for _ in 0 .. calls {
		actual := string_to_ansi_not_null_terminated(text)
		assert actual == expected
		// With no collector the caller owns each returned array.
		unsafe { actual.free() }
	}
	assert C.rename_heap_live_count() == 0, 'live wide buffers after the calls'
	// Release the test's reference bytes as well.
	unsafe { expected.free() }
}
