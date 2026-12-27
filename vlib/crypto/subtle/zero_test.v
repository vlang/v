import crypto.subtle

fn test_secure_zero_wipes_every_byte() {
	mut key := []u8{len: 64, init: u8(index + 1)}
	subtle.secure_zero(mut key)
	assert key.len == 64
	assert key.all(it == 0)
}

fn test_secure_zero_empty_slice() {
	mut empty := []u8{}
	subtle.secure_zero(mut empty)
	assert empty.len == 0
}

fn test_secure_zero_only_touches_the_slice() {
	mut buf := []u8{len: 16, init: 0xaa}
	// unsafe: share memory with `buf` instead of cloning, to check the wipe stays in bounds.
	mut middle := unsafe { buf[4..12] }
	subtle.secure_zero(mut middle)
	assert buf[..4].all(it == 0xaa)
	assert buf[4..12].all(it == 0)
	assert buf[12..].all(it == 0xaa)
}

fn test_secure_zero_fixed_array_slice() {
	mut nonce := [12]u8{init: 0xff}
	subtle.secure_zero(mut nonce[..])
	for b in nonce {
		assert b == 0
	}
}

fn test_secure_zero_leaves_bytes_past_len() {
	mut a := [u8(1), 2, 3, 4]
	a.trim(2)
	subtle.secure_zero(mut a)
	// unsafe: read the backing memory past `a.len`, which `trim` keeps allocated.
	p := unsafe { &u8(a.data) }
	assert unsafe { p[0] } == 0
	assert unsafe { p[1] } == 0
	assert unsafe { p[2] } == 3
	assert unsafe { p[3] } == 4
}

fn test_secure_zero_memory_only_touches_size_bytes() {
	mut words := [u32(0x01020304), 0x05060708, 0x090a0b0c]
	unsafe { subtle.secure_zero_memory(&words[1], int(sizeof(u32))) }
	assert words == [u32(0x01020304), 0, 0x090a0b0c]
	unsafe { subtle.secure_zero_memory(&words[0], 0) }
	unsafe { subtle.secure_zero_memory(&words[0], -1) }
	unsafe { subtle.secure_zero_memory(nil, 0) }
	assert words == [u32(0x01020304), 0, 0x090a0b0c]
}

fn test_secure_zero_slice_wipes_typed_slices() {
	mut words := [u32(0x01020304), 0x05060708, 0x090a0b0c]
	subtle.secure_zero_slice(mut words)!
	assert words == [u32(0), 0, 0]

	mut longs := [u64(0x1122334455667788), 0x99aabbccddeeff00]
	subtle.secure_zero_slice(mut longs)!
	assert longs == [u64(0), 0]

	mut empty := []u32{}
	subtle.secure_zero_slice(mut empty)!
	assert empty.len == 0
}

fn test_secure_zero_slice_only_touches_slice() {
	mut words := [u32(0x01020304), 0x05060708, 0x090a0b0c, 0x0d0e0f10]
	// unsafe: share memory with `words` instead of copying, to check the wipe stays in bounds.
	mut middle := unsafe { words[1..3] }
	subtle.secure_zero_slice(mut middle)!
	assert words == [u32(0x01020304), 0, 0, 0x0d0e0f10]
}

fn test_secure_zero_slice_does_not_wipe_past_len() {
	mut words := [u32(0x01020304), 0x05060708, 0x090a0b0c]
	mut first := unsafe { words[0..1] }
	subtle.secure_zero_slice(mut first)!
	assert words == [u32(0), 0x05060708, 0x090a0b0c]
}
