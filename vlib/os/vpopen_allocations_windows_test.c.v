// vtest vflags: -gc none -d track_heap -nocache
// On Windows `vpopen` converts its command and its mode to UTF-16 buffers for `_wpopen`. Without a
// collector a buffer that is not freed stays allocated, so the test counts the live blocks of the
// size each buffer has, `(len + 1) * 2` bytes, around several calls. `vpopen` is private, so the test
// is in module os.
// A block counts only when it starts with the text that buffer holds, so a block of the same
// size that holds something else, such as an error message, is not counted.
module os

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_watch_text(ascii &char, size u64)
fn C.rename_heap_live_count() int

// Each call would leave a block, so a few calls show it. Every one of them asks Windows to start
// a program, which takes about a second on a busy CI runner.
const vpopen_calls = 5

// vpopen_wide_size is the size of the UTF-16 buffer that `to_wide` allocates for the ASCII text `s`.
fn vpopen_wide_size(s string) u64 {
	return u64((s.len + 1) * 2)
}

// live_after_vpopen watches the buffers of `text`, runs `command` through `vpopen` `vpopen_calls`
// times, closing each stream, and returns how many of those blocks are still allocated.
fn live_after_vpopen(text string, command string) int {
	C.rename_heap_watch_text(&char(text.str), vpopen_wide_size(text))
	for _ in 0 .. vpopen_calls {
		f := vpopen(command)
		assert !isnil(f), command
		assert C._pclose(f) == 0, command
	}
	return C.rename_heap_live_count()
}

fn test_vpopen_frees_the_buffers_of_its_command_and_mode() {
	command := 'exit 0'
	mode := 'rb'
	assert vpopen_wide_size(command) != vpopen_wide_size(mode)
	// The count sees a buffer: one `to_wide` of a text that long is one live block until freed.
	C.rename_heap_watch_text(&char(command.str), vpopen_wide_size(command))
	probe := command.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	live := [live_after_vpopen(command, command), live_after_vpopen(mode, command)]
	assert live == [0, 0], 'live buffers after: the command, the mode'
}
