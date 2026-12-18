module maphash

import rand

const test_seed = Seed{
	s0: 0x0123456789abcdef
	s1: 0xfedcba9876543210
}

fn test_deterministic_with_same_seed() {
	mut h1 := new_hasher(test_seed)
	mut h2 := new_hasher(test_seed)
	h1.write_string('hello')
	h2.write_string('hello')
	assert h1.sum64() == h2.sum64()
}

fn test_different_data_differs() {
	mut h1 := new_hasher(test_seed)
	mut h2 := new_hasher(test_seed)
	h1.write_string('hello')
	h2.write_string('world')
	assert h1.sum64() != h2.sum64()
}

fn test_reset() {
	mut h := new_hasher(test_seed)
	h.write_string('hello')
	before := h.sum64()
	h.reset()
	h.write_string('hello')
	assert h.sum64() == before
}

fn test_write_u64() {
	mut h := new_hasher(test_seed)
	h.write_u64(42)
	assert h.sum64() != 0
}

fn test_zero_hasher_reset_preserves_initial_state() {
	mut h := Hasher{}
	initial := h.sum64()
	h.reset()
	assert h.sum64() == initial
	mut explicit := new_hasher(Seed{})
	assert h.sum64() == explicit.sum64()
	h.write_string('zero seed')
	explicit.write_string('zero seed')
	assert h.sum64() == explicit.sum64()
	h.reset()
	h.write_string('zero seed')
	assert h.sum64() == explicit.sum64()
}

fn test_make_seed_does_not_advance_global_rand() {
	rand.seed([u32(123), 456])
	expected := rand.u64()
	rand.seed([u32(123), 456])
	_ := make_seed()
	mut workers := []thread Seed{cap: 8}
	for _ in 0 .. 8 {
		workers << spawn make_seed()
	}
	seeds := workers.wait()
	assert seeds.len == 8
	assert rand.u64() == expected
}

fn test_chunked_writes_and_sum_do_not_change_stream() {
	input := '\x00\xff\xc3\xa9\x01\x02\x03\x04\x05'
	// Both write APIs read from the same fixture, including its NUL and invalid UTF-8.
	data := unsafe { input.str.vbytes(input.len) }
	mut whole := new_hasher(test_seed)
	whole.write(data)
	expected := whole.sum64()
	for split in 0 .. data.len + 1 {
		mut h := new_hasher(test_seed)
		h.write(data[..split])
		before := h.sum64()
		assert h.sum64() == before
		h.write([]u8{})
		assert h.sum64() == before
		// The split is within the fixture, and the suffix borrows its storage.
		h.write_string(input.substr_unsafe(split, input.len))
		assert h.sum64() == expected
	}
}

fn test_write_u64_uses_big_endian_bytes() {
	mut integers := new_hasher(test_seed)
	mut bytes := new_hasher(test_seed)
	integers.write_u64(0x0123456789abcdef)
	big_endian := [u8(0x01), 0x23, 0x45, 0x67, 0x89, 0xab, 0xcd, 0xef]!
	// The hasher reads the fixed eight-byte fixtures during each write.
	bytes.write(unsafe { (&big_endian[0]).vbytes(big_endian.len) })
	assert integers.sum64() == bytes.sum64()
	integers.write_u64(0)
	zero_bytes := [8]u8{}
	bytes.write(unsafe { (&zero_bytes[0]).vbytes(zero_bytes.len) })
	assert integers.sum64() == bytes.sum64()
}

fn test_hasher_copy_can_diverge_without_changing_original() {
	mut original := new_hasher(test_seed)
	original.write_string('prefix')
	before := original.sum64()
	mut copy := original
	copy.write_string('suffix')
	mut expected := new_hasher(test_seed)
	expected.write_string('prefixsuffix')
	assert copy.sum64() == expected.sum64()
	assert original.sum64() == before
}
