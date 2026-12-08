module binary

fn expected_big_endian_bytes(expected string) []u8 {
	// Test assertions only read this byte view of the static string fixture.
	return unsafe { expected.str.vbytes(expected.len) }
}

// Big Endian Tests
fn test_big_endian_u16() {
	assert big_endian_u16([u8(0), 1]) == u16(1)
	assert big_endian_u16([u8(5), 4]) == u16(0x0504)
	assert big_endian_u16([u8(0x35), 0x57]) == u16(0x3557)
	assert big_endian_u16([u8(0x35), 0x57]) != u16(0x5735)
}

fn test_big_endian_u16_at() {
	assert big_endian_u16_at([u8(0), 0, 1, 0], 1) == u16(1)
	assert big_endian_u16_at([u8(0), 5, 4, 0], 1) == u16(0x0504)
	assert big_endian_u16_at([u8(0), 0x35, 0x57, 0], 1) == u16(0x3557)
	assert big_endian_u16_at([u8(0), 0x35, 0x57, 0], 1) != u16(0x5735)
}

fn test_big_endian_u16_end() {
	assert big_endian_u16_end([u8(0), 0, 0, 1]) == u16(1)
	assert big_endian_u16_end([u8(0), 0, 5, 4]) == u16(0x0504)
	assert big_endian_u16_end([u8(0), 0, 0x35, 0x57]) == u16(0x3557)
	assert big_endian_u16_end([u8(0), 0, 0x35, 0x57]) != u16(0x5735)
}

fn test_big_endian_put_u16() {
	mut buf := []u8{len: 2}
	big_endian_put_u16(mut buf, 0x8725)
	assert buf == expected_big_endian_bytes('\x87\x25')
	big_endian_put_u16(mut buf, 0)
	assert buf == expected_big_endian_bytes('\x00\x00')
	big_endian_put_u16(mut buf, 0xfdff)
	assert buf == expected_big_endian_bytes('\xfd\xff')
}

fn test_big_endian_put_u16_at() {
	mut buf := []u8{len: 4}
	big_endian_put_u16_at(mut buf, 0x8725, 1)
	assert buf == expected_big_endian_bytes('\x00\x87\x25\x00')

	buf = []u8{len: 4}
	big_endian_put_u16_at(mut buf, 1, 1)
	assert buf == expected_big_endian_bytes('\x00\x00\x01\x00')

	buf = []u8{len: 4}
	big_endian_put_u16_at(mut buf, 0xfdff, 1)
	assert buf == expected_big_endian_bytes('\x00\xfd\xff\x00')
}

fn test_big_endian_get_u16() {
	assert big_endian_get_u16(u16(1)) == expected_big_endian_bytes('\x00\x01')
	assert big_endian_get_u16(u16(0x0504)) == expected_big_endian_bytes('\x05\x04')
	assert big_endian_get_u16(u16(0x3557)) == expected_big_endian_bytes('5W')
	assert big_endian_get_u16(u16(0x5735)) != expected_big_endian_bytes('5W')
}

fn test_big_endian_u32() {
	assert big_endian_u32([u8(0), 0, 0, 1]) == u32(1)
	assert big_endian_u32([u8(5), 4, 9, 1]) == u32(0x05040901)
	assert big_endian_u32([u8(0xf8), 0xa2, 0x9e, 0x21]) == u32(0xf8a29e21)
	assert big_endian_u32([u8(0xf8), 0xa2, 0x9e, 0x21]) != u32(0x2192a2f8)
}

fn test_big_endian_u32_at() {
	assert big_endian_u32_at([u8(0), 0, 0, 0, 1, 0, 0, 0], 1) == u32(1)
	assert big_endian_u32_at([u8(0), 5, 4, 9, 1, 0, 0, 0], 1) == u32(0x05040901)
	assert big_endian_u32_at([u8(0), 0xf8, 0xa2, 0x9e, 0x21, 0, 0, 0], 1) == u32(0xf8a29e21)
	assert big_endian_u32_at([u8(0), 0xf8, 0xa2, 0x9e, 0x21, 0, 0, 0], 1) != u32(0x2192a2f8)
}

fn test_big_endian_u32_end() {
	assert big_endian_u32_end([u8(0), 0, 0, 0, 0, 0, 1]) == u32(1)
	assert big_endian_u32_end([u8(0), 0, 0, 0, 5, 4, 9, 1]) == u32(0x05040901)
	assert big_endian_u32_end([u8(0), 0, 0, 0, 0xf8, 0xa2, 0x9e, 0x21]) == u32(0xf8a29e21)
	assert big_endian_u32_end([u8(0), 0, 0, 0, 0xf8, 0xa2, 0x9e, 0x21]) != u32(0x2192a2f8)
}

fn test_big_endian_put_u32() {
	mut buf := []u8{len: 4}
	big_endian_put_u32(mut buf, 0x872fea95)
	assert buf == expected_big_endian_bytes('\x87\x2f\xea\x95')
	big_endian_put_u32(mut buf, 0)
	assert buf == expected_big_endian_bytes('\x00\x00\x00\x00')
	big_endian_put_u32(mut buf, 0xfdf2e68f)
	assert buf == expected_big_endian_bytes('\xfd\xf2\xe6\x8f')
}

fn test_big_endian_put_u32_at() {
	mut buf := []u8{len: 8}
	big_endian_put_u32_at(mut buf, 0x872fea95, 1)
	assert buf == expected_big_endian_bytes('\x00\x87\x2f\xea\x95\x00\x00\x00')

	buf = []u8{len: 8}
	big_endian_put_u32_at(mut buf, 1, 1)
	assert buf == expected_big_endian_bytes('\x00\x00\x00\x00\x01\x00\x00\x00')

	buf = []u8{len: 8}
	big_endian_put_u32_at(mut buf, 0xfdf2e68f, 1)
	assert buf == expected_big_endian_bytes('\x00\xfd\xf2\xe6\x8f\x00\x00\x00')
}

fn test_big_endian_put_u32_end() {
	mut buf := []u8{len: 8}
	big_endian_put_u32_end(mut buf, 0x872fea95)
	assert buf == expected_big_endian_bytes('\x00\x00\x00\x00\x87\x2f\xea\x95')

	buf = []u8{len: 8}
	big_endian_put_u32_end(mut buf, 1)
	assert buf == expected_big_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x01')

	buf = []u8{len: 8}
	big_endian_put_u32_end(mut buf, 0xfdf2e68f)
	assert buf == expected_big_endian_bytes('\x00\x00\x00\x00\xfd\xf2\xe6\x8f')
}

fn test_big_endian_get_u32() {
	assert big_endian_get_u32(u32(1)) == expected_big_endian_bytes('\x00\x00\x00\x01')
	assert big_endian_get_u32(u32(0x05040901)) == expected_big_endian_bytes('\x05\x04\x09\x01')
	assert big_endian_get_u32(u32(0xf8a29e21)) == expected_big_endian_bytes('\xf8\xa2\x9e\x21')
	assert big_endian_get_u32(u32(0x2192a2f8)) != expected_big_endian_bytes('\xf8\xa2\x9e\x21')
}

fn test_big_endian_u64() {
	assert big_endian_u64([u8(0), 0, 0, 0, 0, 0, 0, 1]) == u64(1)
	assert big_endian_u64([u8(5), 4, 9, 1, 7, 3, 6, 8]) == u64(0x0504090107030608)
	assert big_endian_u64([u8(0xf8), 0xa2, 0x9e, 0x21, 0x7f, 0x9f, 0x8e, 0x8f]) == u64(0xf8a29e217f9f8e8f)
	assert big_endian_u64([u8(0xf8), 0xa2, 0x9e, 0x21, 0x7f, 0x9f, 0x8e, 0x8f]) != u64(0x8f8e9f7f219ea2f8)
}

fn test_big_endian_u64_at() {
	assert big_endian_u64_at([u8(0), 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0], 1) == u64(1)
	assert big_endian_u64_at([u8(0), 5, 4, 9, 1, 7, 3, 6, 8, 0, 0, 0, 0, 0, 0, 0], 1) == u64(0x0504090107030608)
	assert big_endian_u64_at([u8(0), 0xf8, 0xa2, 0x9e, 0x21, 0x7f, 0x9f, 0x8e, 0x8f, 0, 0, 0, 0,
		0, 0, 0], 1) == u64(0xf8a29e217f9f8e8f)
	assert big_endian_u64_at([u8(0), 0xf8, 0xa2, 0x9e, 0x21, 0x7f, 0x9f, 0x8e, 0x8f, 0, 0, 0, 0,
		0, 0, 0], 1) != u64(0x8f8e9f7f219ea2f8)
}

fn test_big_endian_u64_end() {
	assert big_endian_u64_end([u8(0), 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1]) == u64(1)
	assert big_endian_u64_end([u8(0), 0, 0, 0, 0, 0, 0, 0, 5, 4, 9, 1, 7, 3, 6, 8]) == u64(0x0504090107030608)
	assert big_endian_u64_end([u8(0), 0, 0, 0, 0, 0, 0, 0, 0xf8, 0xa2, 0x9e, 0x21, 0x7f, 0x9f,
		0x8e, 0x8f]) == u64(0xf8a29e217f9f8e8f)
	assert big_endian_u64_end([u8(0), 0, 0, 0, 0, 0, 0, 0, 0xf8, 0xa2, 0x9e, 0x21, 0x7f, 0x9f,
		0x8e, 0x8f]) != u64(0x8f8e9f7f219ea2f8)
}

fn test_big_endian_put_u64() {
	mut buf := []u8{len: 8}
	big_endian_put_u64(mut buf, 0x872fea95fdf2e68f)
	assert buf == expected_big_endian_bytes('\x87\x2f\xea\x95\xfd\xf2\xe6\x8f')
	big_endian_put_u64(mut buf, 0)
	assert buf == expected_big_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x00')
	big_endian_put_u64(mut buf, 0xfdf2e68f8e9f7f21)
	assert buf == expected_big_endian_bytes('\xfd\xf2\xe6\x8f\x8e\x9f\x7f\x21')
}

fn test_big_endian_put_u64_at() {
	mut buf := []u8{len: 16}
	big_endian_put_u64_at(mut buf, 0x872fea95fdf2e68f, 1)
	assert buf == expected_big_endian_bytes('\x00\x87\x2f\xea\x95\xfd\xf2\xe6\x8f\x00\x00\x00\x00\x00\x00\x00')

	buf = []u8{len: 16}
	big_endian_put_u64_at(mut buf, 1, 1)
	assert buf == expected_big_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x00\x01\x00\x00\x00\x00\x00\x00\x00')

	buf = []u8{len: 16}
	big_endian_put_u64_at(mut buf, 0xfdf2e68f8e9f7f21, 1)
	assert buf == expected_big_endian_bytes('\x00\xfd\xf2\xe6\x8f\x8e\x9f\x7f\x21\x00\x00\x00\x00\x00\x00\x00')
}

fn test_big_endian_put_u64_end() {
	mut buf := []u8{len: 16}
	big_endian_put_u64_end(mut buf, 0x872fea95fdf2e68f)
	assert buf == expected_big_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x00\x87\x2f\xea\x95\xfd\xf2\xe6\x8f')

	buf = []u8{len: 16}
	big_endian_put_u64_end(mut buf, 1)
	assert buf == expected_big_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x01')

	buf = []u8{len: 16}
	big_endian_put_u64_end(mut buf, 0xfdf2e68f8e9f7f21)
	assert buf == expected_big_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x00\xfd\xf2\xe6\x8f\x8e\x9f\x7f\x21')
}

fn test_big_endian_get_u64() {
	assert big_endian_get_u64(u64(1)) == expected_big_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x01')
	assert big_endian_get_u64(u64(0x0504090107030608)) == expected_big_endian_bytes('\x05\x04\x09\x01\x07\x03\x06\x08')
	assert big_endian_get_u64(u64(0xf8a29e217f9f8e8f)) == expected_big_endian_bytes('\xf8\xa2\x9e\x21\x7f\x9f\x8e\x8f')
	assert big_endian_get_u64(u64(0x8f8e9f7f219ea2f8)) != expected_big_endian_bytes('\xf8\xa2\x9e\x21\x7f\x9f\x8e\x8f')
}
