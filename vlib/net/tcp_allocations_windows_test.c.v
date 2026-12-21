// vtest vflags: -gc none -d track_heap -nocache
// Without a collector, an internal array that listen_tcp or dial_tcp does not free stays
// allocated for the life of the process. The test counts the live heap bytes around one
// loopback dial, with the address string prepared beforehand so only net allocates.
import net

#include "@VEXEROOT/vlib/net/testdata/heap_tracking.h"

fn C.net_heap_live_bytes() u64
fn C.net_heap_overflowed() int

fn test_listen_and_dial_release_their_resolved_addresses() {
	// The counting header only sees allocations if the hooks are linked.
	probe := unsafe { malloc(1234) }
	assert C.net_heap_live_bytes() >= 1234
	unsafe { free(probe) }
	mut l := net.listen_tcp(.ip, '127.0.0.1:0') or { panic(err) }
	port := l.addr() or { panic(err) }.port() or { panic(err) }
	address := '127.0.0.1:${port}'
	// Warm up module state, so the measured call is the only one allocating.
	mut warm := net.dial_tcp(address) or { panic(err) }
	warm.close() or {}
	unsafe { free(warm) }
	before := C.net_heap_live_bytes()
	mut c := net.dial_tcp(address) or { panic(err) }
	c.close() or {}
	unsafe { free(c) }
	after := C.net_heap_live_bytes()
	l.close() or {}
	unsafe { free(l) }
	assert C.net_heap_overflowed() == 0
	assert after == before, 'dial_tcp kept ${after - before} heap bytes alive'
}
