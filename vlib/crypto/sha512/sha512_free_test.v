// vtest build: !sanitized_job?
// vtest vflags: -prealloc -gc none
// With `-prealloc`, `free` does not release memory, so the state can be read after it.
// crypto/hmac/hmac_key_wipe_test.c.v checks the wipe for memory that is released.
module sha512

fn check_free(written []int) {
	mut d := new()
	for n in written {
		d.write([]u8{len: n, init: u8(index + 1)}) or { panic(err) }
	}
	assert d.x.any(it != 0)
	assert d.h.any(it != 0)
	unsafe { d.free() }
	assert d.x.len == chunk
	assert d.x.all(it == 0)
	assert d.h.len > 0
	assert d.h.all(it == 0)
	// a second call does nothing
	unsafe { d.free() }
}

fn test_digest_free_wipes_the_state_with_prealloc() {
	$if !prealloc {
		eprintln('skipping: this test needs -prealloc')
		return
	}
	check_free([30])
	// The second write fills the block. It stays in `x`, and `nx` is 0 again.
	check_free([30, chunk - 30])
}
