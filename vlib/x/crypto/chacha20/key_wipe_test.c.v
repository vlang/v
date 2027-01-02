// vtest build: !sanitized_job?
// vtest vflags: -gc none -d track_heap
// Looks for copies of the key that the types of this old path leave in heap memory, live or
// released. See crypto/subtle/testdata/key_scan.c for how the search works.
module chacha20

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

fn test_a_wiped_cipher_leaves_no_key() ! {
	$if prealloc {
		eprintln('skipping: the heap search cannot see into -prealloc arenas')
		return
	}
	key := []u8{len: key_size, init: u8(index * 7 + 1)}
	nonce := []u8{len: nonce_size, init: u8(index + 100)}
	C.key_scan_reset()
	C.key_scan_add(&key[0], 12)
	C.key_scan_add(&key[20], 12)

	key_a := key.clone()
	nonce_a := nonce.clone()
	C.key_scan_begin()
	seen := new_cipher(key_a, nonce_a)!
	assert C.key_scan_end() == 0b11, 'the key is not where this test looks'
	assert seen.counter() == 0

	key_b := key.clone()
	nonce_b := nonce.clone()
	mut out := []u8{len: 10}
	C.key_scan_begin()
	mut c := new_cipher(key_b, nonce_b)!
	c.xor_key_stream(mut out, out)
	c.wipe()
	found := C.key_scan_end()
	assert found == 0, 'found ${found:b}'
}

fn test_new_cipher_leaves_one_block() ! {
	$if prealloc || autofree {
		eprintln('skipping: the count needs -gc none without -autofree or -prealloc')
		return
	}
	key := []u8{len: key_size}
	nonce := []u8{len: nonce_size}
	C.key_scan_reset()
	C.key_scan_begin()
	c := new_cipher(key, nonce)!
	live := C.key_scan_live_count()
	C.key_scan_end()
	assert c.counter() == 0
	assert live == 1
}
