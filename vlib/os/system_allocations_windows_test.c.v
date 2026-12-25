// vtest vflags: -gc none -d track_heap -nocache
// On Windows `os.system` converts its command to a UTF-16 buffer for `_wsystem`. Without a
// collector a buffer that is not freed stays allocated, so the test counts the live blocks of the
// size that buffer has, `(len + 1) * 2` bytes, around several calls.
// A block counts only when it starts with the text that buffer holds, so a block of the same
// size that holds something else, such as an error message, is not counted.
import os

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_watch_text(ascii &char, size u64)
fn C.rename_heap_live_count() int

// Each call would leave a block, so a few calls show it. Every one of them asks Windows to start
// a program, which takes about a second on a busy CI runner.
const calls = 5

// wide_size is the size of the UTF-16 buffer that `to_wide` allocates for the ASCII text `s`.
fn wide_size(s string) u64 {
	return u64((s.len + 1) * 2)
}

// live_after_system watches the buffers of `text`, runs `command` through `os.system` `calls`
// times, checks each exit code is 0 and returns how many of those blocks are still allocated.
fn live_after_system(text string, command string) int {
	C.rename_heap_watch_text(&char(text.str), wide_size(text))
	for _ in 0 .. calls {
		assert os.system(command) == 0, command
	}
	return C.rename_heap_live_count()
}

fn test_system_frees_the_buffer_of_its_command() {
	plain := 'exit 0'
	// A command that starts with a quote is wrapped in one more pair, so its buffer is that of
	// the wrapped text.
	quoted := '"cmd.exe" /c exit 0'
	wrapped := '"${quoted}"'
	assert wide_size(plain) != wide_size(wrapped)
	// The count sees a buffer: one `to_wide` of a text that long is one live block until freed.
	C.rename_heap_watch_text(&char(plain.str), wide_size(plain))
	probe := plain.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	live := [live_after_system(plain, plain), live_after_system(wrapped, quoted)]
	assert live == [0, 0], 'live buffers after: a plain command, a command that starts with a quote'
}
