// vtest vflags: -gc none -d track_heap -nocache
// On Windows `new_clipboard` converts the window class name to a UTF-16 buffer for
// `RegisterClassEx` and `CreateWindowEx`. Without a collector a buffer that is not freed stays
// allocated, so the test counts the live blocks of the size that buffer has, `(len + 1) * 2`
// bytes, around many calls.
module clipboard

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_live_count() int

const heap_calls = 100

fn test_new_clipboard_frees_the_buffer_of_its_class_name() {
	class_name := 'clipboard'
	size := u64((class_name.len + 1) * 2)
	// The count sees a buffer: one `to_wide` of a name that long is one live block until freed.
	C.rename_heap_watch(size)
	probe := class_name.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	// The first call registers the class, the later ones find it registered. Each makes a
	// window, which shows that the class name was still valid for CreateWindowEx.
	C.rename_heap_watch(size)
	for _ in 0 .. heap_calls {
		mut cb := new_clipboard()
		assert cb.check_availability()
		cb.free()
		unsafe { free(cb) }
	}
	assert C.rename_heap_live_count() == 0, 'live class name buffers after the calls'
}
