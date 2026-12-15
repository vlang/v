// vtest vflags: -gc none -d track_heap -nocache
// On Windows `dl.open` converts the library name to a UTF-16 buffer for `LoadLibrary`. Without a
// collector a buffer that is not freed stays allocated, so the test counts the live blocks of the
// size that buffer has, `(len + 1) * 2` bytes, around many calls.
import dl

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_live_count() int

const calls = 100

// wide_size is the size of the UTF-16 buffer that `to_wide` allocates for the ASCII name `name`.
fn wide_size(name string) u64 {
	return u64((name.len + 1) * 2)
}

fn test_open_frees_the_buffer_of_its_library_name() {
	library := 'kernel32.dll'
	missing := 'a_library_that_is_not_there.dll'
	assert wide_size(library) != wide_size(missing)
	// The count sees a buffer: one `to_wide` of a name that long is one live block until freed.
	C.rename_heap_watch(wide_size(library))
	probe := library.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	// A system library reaches the success exit, a missing one the failure exit.
	C.rename_heap_watch(wide_size(library))
	for _ in 0 .. calls {
		handle := dl.open(library, dl.rtld_now)
		assert handle != unsafe { nil }
		dl.close(handle)
	}
	loaded := C.rename_heap_live_count()
	C.rename_heap_watch(wide_size(missing))
	for _ in 0 .. calls {
		handle := dl.open(missing, dl.rtld_now)
		assert handle == unsafe { nil }
		// ERROR_MOD_NOT_FOUND: the free does not change the code that dlerror reads afterwards.
		assert dl.dlerror() == 'error code 126'
	}
	failed := C.rename_heap_live_count()
	assert [loaded, failed] == [0, 0], 'live buffers after: a system library, a missing library'
}
