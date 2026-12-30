// vtest build: !sanitized_job?
// vtest vflags: -gc none -d track_heap
// Looks for copies of the key and of the expected tag that this module leaves in heap memory, live
// or released. See crypto/subtle/testdata/key_scan.c for how the search works.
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

// skip_prealloc reports whether to skip: with `-prealloc` the allocation hooks see the arena's
// blocks, not the memory of the instance, so a search that finds nothing proves nothing.
fn skip_prealloc() bool {
	$if prealloc {
		eprintln('skipping: the heap search cannot see into -prealloc arenas')
		return true
	}
	return false
}

// add_patterns registers the two halves of the key as an instance holds them, `r` and `s`, and
// the tag of the message.
fn add_patterns(po &Poly1305, tag []u8) {
	C.key_scan_add(&po.r, int(sizeof(po.r)))
	C.key_scan_add(&po.s, int(sizeof(po.s)))
	C.key_scan_add(&tag[0], tag_size)
}

fn test_functions_leave_no_key_and_no_expected_tag() ! {
	if skip_prealloc() {
		return
	}
	key := []u8{len: key_size, init: u8(index * 7 + 1)}
	msg := []u8{len: 21, init: u8(index)}
	po := new(key)!
	mut tag := []u8{len: tag_size}
	create_tag(mut tag, msg, key)!
	C.key_scan_reset()
	add_patterns(po, tag)

	// the search sees what an instance and a copy of the tag hold
	key_a := key.clone()
	C.key_scan_begin()
	seen := new(key_a)!
	tag_copy := tag.clone()
	assert C.key_scan_end() == 0b111, 'the values are not where this test looks'
	assert !seen.done && tag_copy.len == tag_size

	msg_b := msg.clone()
	key_b := key.clone()
	mut out := []u8{len: tag_size}
	C.key_scan_begin()
	create_tag(mut out, msg_b, key_b)!
	found_create := C.key_scan_end()
	assert found_create == 0, 'create_tag: found ${found_create:b}'

	msg_c := msg.clone()
	key_c := key.clone()
	wrong := []u8{len: tag_size}
	C.key_scan_begin()
	assert !verify_tag(wrong, msg_c, key_c)
	found_verify_tag := C.key_scan_end()
	assert found_verify_tag == 0, 'verify_tag: found ${found_verify_tag:b}'

	mut mac := new(key)!
	mac.update(msg)
	wrong_too := []u8{len: tag_size}
	C.key_scan_begin()
	assert !mac.verify(wrong_too)
	found_verify := C.key_scan_end()
	assert found_verify == 0, 'verify: found ${found_verify:b}'
	unsafe { mac.free() }
}

// skip_block_count reports whether to skip a count of live blocks. With `-autofree` the compiler
// decides what is released, and it keeps some temporaries.
fn skip_block_count() bool {
	$if autofree {
		return true
	}
	return skip_prealloc()
}

// The limits below are what each call left on 2026-12-28, its result and error included, so a release
// that is dropped goes over the limit.
fn test_functions_release_their_memory() ! {
	if skip_block_count() {
		return
	}
	key := []u8{len: key_size, init: u8(index + 1)}
	msg := []u8{len: 32}
	mut tag := []u8{len: tag_size}
	mut mac := new(key)!
	mac.update(msg)
	C.key_scan_reset()
	C.key_scan_begin()
	create_tag(mut tag, msg, key)!
	a := C.key_scan_live_count()
	valid := verify_tag(tag, msg, key)
	b := C.key_scan_live_count()
	same := mac.verify(tag)
	c := C.key_scan_live_count()
	C.key_scan_end()
	assert valid && same
	assert a == 0, 'create_tag: ${a} blocks left'
	assert b >= 0 && b <= 1, 'verify_tag: ${b} blocks left'
	assert c >= 0 && c <= 2, 'verify: ${c - b} blocks left'
	unsafe { mac.free() }
}
