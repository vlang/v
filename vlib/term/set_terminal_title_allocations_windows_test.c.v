// vtest vflags: -gc none -d track_heap -nocache
// On Windows `term.set_terminal_title` converts the title to a UTF-16 buffer for
// `SetConsoleTitle`. Without a collector a buffer that is not freed stays allocated, so the test
// counts the live blocks of the size that buffer has, `(len + 1) * 2` bytes, around many calls.
import term

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_live_count() int
fn C.GetConsoleTitleW(title &u16, size u32) u32
fn C.SetConsoleTitleW(title &u16) bool

const calls = 100

fn test_set_terminal_title_frees_the_buffer_of_its_title() {
	// The console title is put back afterwards. Without a console both calls fail, and the
	// conversion still happens before SetConsoleTitle is called.
	mut saved := []u16{len: 1024}
	saved_len := C.GetConsoleTitleW(saved.data, u32(saved.len))
	defer {
		if saved_len > 0 {
			C.SetConsoleTitleW(saved.data)
		}
	}
	title := 'a title from set_terminal_title_allocations'
	size := u64((title.len + 1) * 2)
	// The count sees a buffer: one `to_wide` of a title that long is one live block until freed.
	C.rename_heap_watch(size)
	probe := title.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	C.rename_heap_watch(size)
	for _ in 0 .. calls {
		term.set_terminal_title(title)
	}
	assert C.rename_heap_live_count() == 0, 'live title buffers after the calls'
}
