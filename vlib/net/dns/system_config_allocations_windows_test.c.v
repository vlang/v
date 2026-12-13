// vtest vflags: -gc none -d track_heap -nocache
// On 64-bit Windows `system_config` converts the name `iphlpapi.dll` to a UTF-16 buffer for
// `LoadLibraryW`. Without a collector a buffer that is not freed stays allocated, so the test
// counts the live blocks of the size that buffer has, `(len + 1) * 2` bytes, around many calls.
module dns

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_live_count() int

const heap_calls = 100

fn test_system_config_frees_the_buffer_of_the_library_name() {
	$if i386 {
		// The 32-bit build returns before converting the name.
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
	// A host without a DNS server reaches an error exit after the library was loaded; either
	// exit counts, since the buffer is made before both.
	C.rename_heap_watch(size)
	mut servers := []string{}
	for _ in 0 .. heap_calls {
		conf := system_config() or { continue }
		servers = conf.servers
	}
	live := C.rename_heap_live_count()
	// A server string of the watched size, `size - 1` characters, would be counted as well.
	assert servers.all(it.len + 1 != int(size)), 'a DNS server name has the size of the buffer: ${servers}'
	assert live == 0, 'live name buffers after the calls'
}
