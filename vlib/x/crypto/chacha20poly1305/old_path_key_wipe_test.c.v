// vtest build: !sanitized_job?
// vtest vflags: -gc none -d track_heap
// Looks for copies of keys that the old path of the AEAD leaves in heap memory, live or released.
// See crypto/subtle/testdata/key_scan.c for how the search works. These tests are apart from those of
// PSIV in key_wipe_test.c.v, because the compiler refuses calls to `new` from 2027-12-27 on.
module chacha20poly1305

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

// part_size is how many bytes of a secret have to be in one place to count as a copy of it.
const part_size = 12

// add_pattern registers the first and the last part of `secret`.
fn add_pattern(secret []u8) {
	assert secret.len >= part_size
	C.key_scan_add(secret.data, part_size)
	last := secret[secret.len - part_size..].clone()
	C.key_scan_add(last.data, part_size)
}

// skip_prealloc reports whether to skip: with `-prealloc` the allocation hooks see the arena's
// blocks, not the memory of the cipher, so a search that finds nothing proves nothing.
fn skip_prealloc() bool {
	$if prealloc {
		eprintln('skipping: the heap search cannot see into -prealloc arenas')
		return true
	}
	return false
}

// skip_block_count reports whether to skip a count of live blocks. With `-autofree` the compiler
// decides what is released, and it keeps some temporaries.
fn skip_block_count() bool {
	$if autofree {
		return true
	}
	return skip_prealloc()
}

fn test_a_wiped_aead_of_the_old_path_leaves_no_key() ! {
	if skip_prealloc() {
		return
	}
	key := []u8{len: key_size, init: u8(index * 7 + 1)}
	C.key_scan_reset()
	add_pattern(key)

	key_a := key.clone()
	C.key_scan_begin()
	seen := new(key_a, nonce_size)!
	assert C.key_scan_end() == 0b11, 'the key is not where this test looks'
	assert seen.nonce_size() == nonce_size

	key_b := key.clone()
	C.key_scan_begin()
	mut c := new(key_b, nonce_size)!
	if mut c is Chacha20Poly1305 {
		c.wipe()
	}
	found := C.key_scan_end()
	assert found == 0, 'found ${found:b}'
}

fn test_new_of_the_old_path_leaves_two_blocks() ! {
	if skip_block_count() {
		return
	}
	key := []u8{len: key_size}
	C.key_scan_reset()
	C.key_scan_begin()
	c := new(key, nonce_size)!
	live := C.key_scan_live_count()
	C.key_scan_end()
	assert c.nonce_size() == nonce_size
	// the instance and the interface value around it
	assert live == 2
}
