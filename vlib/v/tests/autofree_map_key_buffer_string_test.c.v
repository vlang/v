// vtest vflags: -gc none -autofree -d track_heap -nocache
module main

#include "@VEXEROOT/vlib/v/tests/testdata/autofree_map_key_heap_tracking.h"

fn C.map_key_heap_start()
fn C.map_key_heap_stop() int

// These functions build their result over a buffer that they allocate themselves, so the
// caller owns it just like the result of a concatenation.
fn buffer_key(n int) string {
	mut buf := unsafe { malloc_noscan(n + 1) }
	for i in 0 .. n {
		unsafe {
			buf[i] = `x`
		}
	}
	unsafe {
		buf[n] = 0
	}
	return unsafe { buf.vstring_with_len(n) }
}

fn tos_key(n int) string {
	mut buf := unsafe { malloc_noscan(n + 1) }
	unsafe {
		vmemset(buf, `y`, n)
		buf[n] = 0
	}
	return unsafe { tos(buf, n) }
}

fn forwarded_key(n int) string {
	return buffer_key(n)
}

// A string over storage that the function does not allocate stays borrowed. Freeing it
// after a map set would release a literal or another string's buffer.
fn view_key(s string) string {
	return unsafe { tos(s.str, 2) }
}

fn static_key() string {
	return unsafe { tos2(c'static') }
}

fn fill_map() int {
	mut m := map[string]int{}
	m[buffer_key(3)] = 1
	m[tos_key(4)] = 2
	m[forwarded_key(5)] = 3
	m[view_key('abcdef')] = 4
	m[static_key()] = 5
	local := buffer_key(6)
	m[local] = 6
	assert m['xxx'] == 1
	assert m['yyyy'] == 2
	assert m['xxxxx'] == 3
	assert m['ab'] == 4
	assert m['static'] == 5
	assert m['xxxxxx'] == 6
	return m.len
}

fn test_autofree_frees_map_keys_built_over_own_buffers() {
	C.map_key_heap_start()
	count := fill_map()
	live := C.map_key_heap_stop()
	assert count == 6
	assert live == 0
}
