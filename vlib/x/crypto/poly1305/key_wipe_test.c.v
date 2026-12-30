// vtest build: !sanitized_job?
// vtest vflags: -gc none -d track_heap
// Looks for copies of the key that the types of this old path leave in heap memory, live or
// released. See crypto/subtle/testdata/key_scan.c for how the search works.
module poly1305

#flag @VEXEROOT/vlib/crypto/subtle/testdata/key_scan.o
#include "@VEXEROOT/vlib/builtin/track_heap_decls.h"

@[c_extern]
fn C.key_scan_reset()

@[c_extern]
fn C.key_scan_add(pattern voidptr, size i32)

@[c_extern]
fn C.key_scan_begin()

@[c_extern]
fn C.key_scan_live_count() i32

@[c_extern]
fn C.key_scan_end() u64

fn test_a_freed_instance_leaves_no_key() ! {
	$if prealloc {
		eprintln('skipping: the heap search cannot see into -prealloc arenas')
		return
	}
	key := []u8{len: key_size, init: u8(index * 7 + 1)}
	msg := []u8{len: 21, init: u8(index)}
	C.key_scan_reset()
	// an instance holds the second half of the key as it is
	C.key_scan_add(&key[16], 16)

	key_a := key.clone()
	C.key_scan_begin()
	mut seen := new(key_a)!
	assert C.key_scan_end() == 0b1, 'the key is not where this test looks'
	unsafe { seen.free() }

	key_b := key.clone()
	msg_b := msg.clone()
	C.key_scan_begin()
	mut po := new(key_b)!
	po.update(msg_b)
	mut copied := po.clone()
	unsafe {
		copied.free()
		po.free()
	}
	found := C.key_scan_end()
	assert found == 0, 'found ${found:b}'
}

fn test_a_clone_leaves_its_two_blocks_and_free_leaves_one() ! {
	$if prealloc || autofree {
		eprintln('skipping: the count needs -gc none without -autofree or -prealloc')
		return
	}
	key := []u8{len: key_size}
	mut po := new(key)!
	C.key_scan_reset()
	C.key_scan_begin()
	mut copied := po.clone()
	after_clone := C.key_scan_live_count()
	unsafe { copied.free() }
	after_free := C.key_scan_live_count()
	C.key_scan_end()
	unsafe { po.free() }
	// the instance and its buffer
	assert after_clone == 2
	assert after_free == 1
}
