module binary

import math.bits

fn expected_little_endian_bytes(expected string) []u8 {
	// Test assertions only read this byte view of the static string fixture.
	return unsafe { expected.str.vbytes(expected.len) }
}

// Little Endian Tests

fn test_little_endian_u16() {
	boundary := expected_little_endian_bytes('\x00\x00')
	digits := expected_little_endian_bytes('\x05\x04')
	pattern := expected_little_endian_bytes('\x35\x57')
	assert little_endian_u16(boundary) == u16(0)
	assert little_endian_u16(digits) == u16(0x0405)
	assert little_endian_u16(pattern) == u16(0x5735)
	assert little_endian_u16(pattern) != u16(0x3557)
}

fn test_little_endian_u16_at() {
	boundary := expected_little_endian_bytes('\x01\x00\x00\x01')
	digits := expected_little_endian_bytes('\x05\x04\x09\x01')
	pattern := expected_little_endian_bytes('\xf8\xa2\x9e\x21')
	assert little_endian_u16_at(boundary, 1) == u16(0)
	assert little_endian_u16_at(digits, 1) == u16(0x0904)
	assert little_endian_u16_at(pattern, 1) == u16(0x9ea2)
	assert little_endian_u16_at(pattern, 1) != u16(0xa29e)
}

fn test_little_endian_u16_end() {
	boundary := expected_little_endian_bytes('\x01\x00\x00\x01')
	digits := expected_little_endian_bytes('\x05\x04\x09\x01')
	pattern := expected_little_endian_bytes('\xf8\xa2\x9e\x21')
	assert little_endian_u16_end(boundary) == u16(0x0100)
	assert little_endian_u16_end(digits) == u16(0x0109)
	assert little_endian_u16_end(pattern) == u16(0x219e)
	assert little_endian_u16_end(pattern) != u16(0x9e21)
}

fn test_little_endian_put_u16() {
	mut buf := []u8{len: 2}
	little_endian_put_u16(mut buf, 0x8725)
	assert buf == expected_little_endian_bytes('\x25\x87')
	little_endian_put_u16(mut buf, 0)
	assert buf == expected_little_endian_bytes('\x00\x00')
	little_endian_put_u16(mut buf, 0xfdff)
	assert buf == expected_little_endian_bytes('\xff\xfd')
}

fn test_little_endian_put_u16_at() {
	mut buf := []u8{len: 4}
	little_endian_put_u16_at(mut buf, 0x8725, 1)
	assert buf == expected_little_endian_bytes('\x00\x25\x87\x00')

	little_endian_put_u16_at(mut buf, 1, 1)
	assert buf == expected_little_endian_bytes('\x00\x01\x00\x00')

	little_endian_put_u16_at(mut buf, 0xfdff, 1)
	assert buf == expected_little_endian_bytes('\x00\xff\xfd\x00')
}

fn test_little_endian_put_u16_end() {
	mut buf := []u8{len: 4}
	little_endian_put_u16_end(mut buf, 0x8725)
	assert buf == expected_little_endian_bytes('\x00\x00\x25\x87')

	little_endian_put_u16_end(mut buf, 1)
	assert buf == expected_little_endian_bytes('\x00\x00\x01\x00')

	little_endian_put_u16_end(mut buf, 0xfdff)
	assert buf == expected_little_endian_bytes('\x00\x00\xff\xfd')
}

fn test_little_endian_get_u16() {
	assert little_endian_get_u16(u16(256)) == expected_little_endian_bytes('\x00\x01')
	assert little_endian_get_u16(u16(0x0405)) == expected_little_endian_bytes('\x05\x04')
	assert little_endian_get_u16(u16(0x5735)) == expected_little_endian_bytes('5W')
	assert little_endian_get_u16(u16(0x3557)) != expected_little_endian_bytes('5W')
}

fn test_little_endian_u32() {
	boundary := expected_little_endian_bytes('\x00\x00\x00\x00')
	digits := expected_little_endian_bytes('\x05\x04\x09\x01')
	pattern := expected_little_endian_bytes('\xf8\xa2\x9e\x21')
	assert little_endian_u32(boundary) == u32(0)
	assert little_endian_u32(digits) == u32(0x01090405)
	assert little_endian_u32(pattern) == u32(0x219ea2f8)
	assert little_endian_u32(pattern) != u32(0xf8a29e21)
}

fn test_little_endian_u32_at() {
	boundary := expected_little_endian_bytes('\x01\x00\x00\x00\x00\x00\x00\x00')
	digits := expected_little_endian_bytes('\x05\x04\x09\x01\x07\x03\x06\x08')
	pattern := expected_little_endian_bytes('\xf8\xa2\x9e\x21\x7f\x9f\x8e\x8f')
	assert little_endian_u32_at(boundary, 1) == u32(0)
	assert little_endian_u32_at(digits, 1) == u32(0x07010904)
	assert little_endian_u32_at(pattern, 1) == u32(0x7f219ea2)
	assert little_endian_u32_at(pattern, 1) != u32(0xa29e217f)
}

fn test_little_endian_u32_end() {
	boundary := expected_little_endian_bytes('\x01\x00\x00\x00\x00\x00\x00\x00')
	digits := expected_little_endian_bytes('\x05\x04\x09\x01\x07\x03\x06\x08')
	pattern := expected_little_endian_bytes('\xf8\xa2\x9e\x21\x7f\x9f\x8e\x8f')
	assert little_endian_u32_end(boundary) == u32(0)
	assert little_endian_u32_end(digits) == u32(0x08060307)
	assert little_endian_u32_end(pattern) == u32(0x8f8e9f7f)
	assert little_endian_u32_end(pattern) != u32(0x7f9f8e8f)
}

fn test_little_endian_put_u32() {
	mut buf := []u8{len: 4}
	little_endian_put_u32(mut buf, 0x872fea95)
	assert buf == expected_little_endian_bytes('\x95\xea\x2f\x87')
	little_endian_put_u32(mut buf, 0)
	assert buf == expected_little_endian_bytes('\x00\x00\x00\x00')
	little_endian_put_u32(mut buf, 0xfdf2e68f)
	assert buf == expected_little_endian_bytes('\x8f\xe6\xf2\xfd')
}

fn test_little_endian_put_u32_at() {
	mut buf := []u8{len: 8}
	little_endian_put_u32_at(mut buf, 0x872fea95, 1)
	assert buf == expected_little_endian_bytes('\x00\x95\xea\x2f\x87\x00\x00\x00')

	little_endian_put_u32_at(mut buf, 1, 1)
	assert buf == expected_little_endian_bytes('\x00\x01\x00\x00\x00\x00\x00\x00')

	little_endian_put_u32_at(mut buf, 0xfdf2e68f, 1)
	assert buf == expected_little_endian_bytes('\x00\x8f\xe6\xf2\xfd\x00\x00\x00')
}

fn test_little_endian_put_u32_end() {
	mut buf := []u8{len: 8}
	little_endian_put_u32_end(mut buf, 0x872fea95)
	assert buf == expected_little_endian_bytes('\x00\x00\x00\x00\x95\xea\x2f\x87')

	little_endian_put_u32_end(mut buf, 1)
	assert buf == expected_little_endian_bytes('\x00\x00\x00\x00\x01\x00\x00\x00')

	little_endian_put_u32_end(mut buf, 0xfdf2e68f)
	assert buf == expected_little_endian_bytes('\x00\x00\x00\x00\x8f\xe6\xf2\xfd')
}

fn test_little_endian_get_u32() {
	assert little_endian_get_u32(u32(16777216)) == expected_little_endian_bytes('\x00\x00\x00\x01')
	assert little_endian_get_u32(u32(0x01090405)) == expected_little_endian_bytes('\x05\x04\x09\x01')
	assert little_endian_get_u32(u32(0x2192a2f8)) == expected_little_endian_bytes('\xf8\xa2\x92\x21')
	assert little_endian_get_u32(u32(0xf8a29e21)) != expected_little_endian_bytes('\xf8\xa2\x9e\x21')
}

fn test_little_endian_u64() {
	boundary := expected_little_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x00')
	digits := expected_little_endian_bytes('\x05\x04\x09\x01\x07\x03\x06\x08')
	pattern := expected_little_endian_bytes('\xf8\xa2\x9e\x21\x7f\x9f\x8e\x8f')
	assert little_endian_u64(boundary) == u64(0)
	assert little_endian_u64(digits) == u64(0x0806030701090405)
	assert little_endian_u64(pattern) == u64(0x8f8e9f7f219ea2f8)
	assert little_endian_u64(pattern) != u64(0xf8a29e217f9f8e8f)
}

fn test_little_endian_u64_at() {
	boundary := expected_little_endian_bytes('\x01\x00\x00\x00\x00\x00\x00\x00\x00\x01\x01\x01\x01\x01\x01\x01')
	digits := expected_little_endian_bytes('\x00\x05\x04\x09\x01\x07\x03\x06\x08\x00\x00\x00\x00\x00\x00\x00')
	pattern := expected_little_endian_bytes('\x00\xf8\xa2\x9e\x21\x7f\x9f\x8e\x8f\x00\x00\x00\x00\x00\x00\x00')
	assert little_endian_u64_at(boundary, 1) == u64(0)
	assert little_endian_u64_at(digits, 1) == u64(0x0806030701090405)
	assert little_endian_u64_at(pattern, 1) == u64(0x8f8e9f7f219ea2f8)
	assert little_endian_u64_at(pattern, 1) != u64(0xf8a29e217f9f8e8f)
}

fn test_little_endian_f32_at() {
	boundary := expected_little_endian_bytes('\x01\x00\x00\x00\x00\x00\x00\x00\x00\x01\x01\x01\x01\x01\x01\x01')
	digits := expected_little_endian_bytes('\x00\x05\x04\x09\x01\x07\x03\x06\x08')
	assert little_endian_f32_at(boundary, 1) == f32(0)
	assert bits.f32_bits(little_endian_f32_at(digits, 1)) == 0x01090405
}

fn test_little_endian_u64_end() {
	boundary := expected_little_endian_bytes('\x01\x01\x01\x01\x01\x01\x01\x01\x00\x00\x00\x00\x00\x00\x00\x00')
	digits := expected_little_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x00\x05\x04\x09\x01\x07\x03\x06\x08')
	pattern := expected_little_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x00\xf8\xa2\x9e\x21\x7f\x9f\x8e\x8f')
	assert little_endian_u64_end(boundary) == u64(0)
	assert little_endian_u64_end(digits) == u64(0x0806030701090405)
	assert little_endian_u64_end(pattern) == u64(0x8f8e9f7f219ea2f8)
	assert little_endian_u64_end(pattern) != u64(0xf8a29e217f9f8e8f)
}

fn test_little_endian_put_u64() {
	mut buf := []u8{len: 8}
	little_endian_put_u64(mut buf, 0x872fea95fdf2e68f)
	assert buf == expected_little_endian_bytes('\x8f\xe6\xf2\xfd\x95\xea\x2f\x87')
	little_endian_put_u64(mut buf, 0)
	assert buf == expected_little_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x00')
	little_endian_put_u64(mut buf, 0xfdf2e68f8e9f7f21)
	assert buf == expected_little_endian_bytes('\x21\x7f\x9f\x8e\x8f\xe6\xf2\xfd')
}

fn test_little_endian_put_u64_at() {
	mut buf := []u8{len: 16}
	little_endian_put_u64_at(mut buf, 0x872fea95fdf2e68f, 1)
	assert buf == expected_little_endian_bytes('\x00\x8f\xe6\xf2\xfd\x95\xea\x2f\x87\x00\x00\x00\x00\x00\x00\x00')

	little_endian_put_u64_at(mut buf, 1, 1)
	assert buf == expected_little_endian_bytes('\x00\x01\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00')

	little_endian_put_u64_at(mut buf, 0xfdf2e68f8e9f7f21, 1)
	assert buf == expected_little_endian_bytes('\x00\x21\x7f\x9f\x8e\x8f\xe6\xf2\xfd\x00\x00\x00\x00\x00\x00\x00')
}

fn test_little_endian_put_u64_end() {
	mut buf := []u8{len: 16}
	little_endian_put_u64_end(mut buf, 0x872fea95fdf2e68f)
	assert buf == expected_little_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x00\x8f\xe6\xf2\xfd\x95\xea\x2f\x87')

	little_endian_put_u64_end(mut buf, 1)
	assert buf == expected_little_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x00\x01\x00\x00\x00\x00\x00\x00\x00')

	little_endian_put_u64_end(mut buf, 0xfdf2e68f8e9f7f21)
	assert buf == expected_little_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x00\x21\x7f\x9f\x8e\x8f\xe6\xf2\xfd')
}

fn test_little_endian_get_u64() {
	assert little_endian_get_u64(u64(72057594037927936)) == expected_little_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x01')
	assert little_endian_get_u64(u64(0x0806030701090405)) == expected_little_endian_bytes('\x05\x04\x09\x01\x07\x03\x06\x08')
	assert little_endian_get_u64(u64(0x8f8e9f7f219ea2f8)) == expected_little_endian_bytes('\xf8\xa2\x9e\x21\x7f\x9f\x8e\x8f')
	assert little_endian_get_u64(u64(0xf8a29e217f9f8e8f)) != expected_little_endian_bytes('\xf8\xa2\x9e\x21\x7f\x9f\x8e\x8f')
}

fn test_float32_endian_bit_patterns() {
	for pattern in [u32(0), 0x80000000, 1, 0x80000001, 0x007fffff, 0x00800000, 0x01090405, 0x3f800000,
		0xbf800000, 0x7f7fffff, 0x7f800000, 0xff800000, 0x7fc01234]! {
		mut little := []u8{len: 6, init: 0x5a}
		mut big := little.clone()
		value := bits.f32_from_bits(pattern)
		little_endian_put_f32_at(mut little, value, 1)
		big_endian_put_f32_at(mut big, value, 1)
		assert little[0] == 0x5a && little[5] == 0x5a
		assert big[0] == 0x5a && big[5] == 0x5a
		for i in 0 .. 4 {
			assert little[i + 1] == u8(pattern >> (8 * i))
			assert big[i + 1] == u8(pattern >> (8 * (3 - i)))
		}
		assert bits.f32_bits(little_endian_f32_at(little, 1)) == pattern
		assert bits.f32_bits(big_endian_f32_at(big, 1)) == pattern
	}
}

fn test_float64_endian_bit_patterns() {
	for pattern in [u64(0), 0x8000000000000000, 1, 0x8000000000000001, 0x000fffffffffffff,
		0x0010000000000000, 0x3ff0000000000000, 0xbff0000000000000, 0x7fefffffffffffff,
		0x7ff0000000000000, 0xfff0000000000000, 0x7ff8000000001234]! {
		mut little := []u8{len: 10, init: 0x5a}
		mut big := little.clone()
		value := bits.f64_from_bits(pattern)
		little_endian_put_f64_at(mut little, value, 1)
		big_endian_put_f64_at(mut big, value, 1)
		assert little[0] == 0x5a && little[9] == 0x5a
		assert big[0] == 0x5a && big[9] == 0x5a
		for i in 0 .. 8 {
			assert little[i + 1] == u8(pattern >> (8 * i))
			assert big[i + 1] == u8(pattern >> (8 * (7 - i)))
		}
		assert bits.f64_bits(little_endian_f64_at(little, 1)) == pattern
		assert bits.f64_bits(big_endian_f64_at(big, 1)) == pattern
	}
}

// Little Endian Tests

fn test_little_endian_u16_fixed() {
	assert little_endian_u16_fixed([u8(0), 0]!) == u16(0)
	assert little_endian_u16_fixed([u8(5), 4]!) == u16(0x0405)
	assert little_endian_u16_fixed([u8(0x35), 0x57]!) == u16(0x5735)
	assert little_endian_u16_fixed([u8(0x35), 0x57]!) != u16(0x3557)
}

fn test_little_endian_put_u16_fixed() {
	mut buf := [2]u8{}
	little_endian_put_u16_fixed(mut buf, 0x8725)
	assert buf == [u8(0x25), 0x87]!
	little_endian_put_u16_fixed(mut buf, 0)
	assert buf == [u8(0), 0]!
	little_endian_put_u16_fixed(mut buf, 0xfdff)
	assert buf == [u8(0xff), 0xfd]!
}

fn test_little_endian_u32_fixed() {
	assert little_endian_u32_fixed([u8(0), 0, 0, 0]!) == u32(0)
	assert little_endian_u32_fixed([u8(5), 4, 9, 1]!) == u32(0x01090405)
	assert little_endian_u32_fixed([u8(0xf8), 0xa2, 0x9e, 0x21]!) == u32(0x219ea2f8)
	assert little_endian_u32_fixed([u8(0xf8), 0xa2, 0x9e, 0x21]!) != u32(0xf8a29e21)
}

fn test_little_endian_put_u32_fixed() {
	mut buf := [4]u8{}
	little_endian_put_u32_fixed(mut buf, 0x872fea95)
	assert buf == [u8(0x95), 0xea, 0x2f, 0x87]!
	little_endian_put_u32_fixed(mut buf, 0)
	assert buf == [u8(0), 0, 0, 0]!
	little_endian_put_u32_fixed(mut buf, 0xfdf2e68f)
	assert buf == [u8(0x8f), 0xe6, 0xf2, 0xfd]!
}

fn test_little_endian_u64_fixed() {
	assert little_endian_u64_fixed([u8(0), 0, 0, 0, 0, 0, 0, 0]!) == u64(0)
	assert little_endian_u64_fixed([u8(5), 4, 9, 1, 7, 3, 6, 8]!) == u64(0x0806030701090405)
	assert little_endian_u64_fixed([u8(0xf8), 0xa2, 0x9e, 0x21, 0x7f, 0x9f, 0x8e, 0x8f]!) == u64(0x8f8e9f7f219ea2f8)
	assert little_endian_u64_fixed([u8(0xf8), 0xa2, 0x9e, 0x21, 0x7f, 0x9f, 0x8e, 0x8f]!) != u64(0xf8a29e217f9f8e8f)
}

fn test_little_endian_put_u64_fixed() {
	mut buf := [8]u8{}
	little_endian_put_u64_fixed(mut buf, 0x872fea95fdf2e68f)
	assert buf == [u8(0x8f), 0xe6, 0xf2, 0xfd, 0x95, 0xea, 0x2f, 0x87]!
	little_endian_put_u64_fixed(mut buf, 0)
	assert buf == [u8(0), 0, 0, 0, 0, 0, 0, 0]!
	little_endian_put_u64_fixed(mut buf, 0xfdf2e68f8e9f7f21)
	assert buf == [u8(0x21), 0x7f, 0x9f, 0x8e, 0x8f, 0xe6, 0xf2, 0xfd]!
}
