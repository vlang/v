// vtest vflags: -gc none -d track_heap -nocache
// On 64-bit Windows `get_adapters_addresses` converts the name `iphlpapi.dll` to a UTF-16 buffer
// for `LoadLibraryW`. Without a collector a buffer that is not freed stays allocated, so the test
// counts the live blocks of the size that buffer has, `(len + 1) * 2` bytes, around many calls.
module net

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_live_count() int

const heap_calls = 100

fn test_get_adapters_addresses_frees_the_buffer_of_the_library_name() ! {
	$if i386 {
		// The 32-bit build calls GetAdaptersAddresses directly and converts no name.
		return
	}
	library := 'iphlpapi.dll'
	size := u64((library.len + 1) * 2)
	// The count sees a buffer: one `to_wide` of a name that long is one live block until freed.
	C.rename_heap_watch(size)
	probe := library.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	// A buffer size of 0 makes every call ask for a bigger buffer, so nothing else is allocated.
	// Loading the library and finding the function cannot be made to fail here.
	C.rename_heap_watch(size)
	for _ in 0 .. heap_calls {
		mut needed := u32(0)
		status := get_adapters_addresses(0, 0, unsafe { nil }, &needed)!
		assert status == 111 // ERROR_BUFFER_OVERFLOW
	}
	assert C.rename_heap_live_count() == 0, 'live name buffers after the calls'
}
