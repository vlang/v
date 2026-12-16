module binary

fn expected_big_endian_bytes(expected string) []u8 {
	// Test assertions only read this byte view of the static string fixture.
	return unsafe { expected.str.vbytes(expected.len) }
}

// Big Endian Tests
fn test_big_endian_u16() {
	one := expected_big_endian_bytes('\x00\x01')
	digits := expected_big_endian_bytes('\x05\x04')
	pattern := expected_big_endian_bytes('\x35\x57')
	assert big_endian_u16(one) == u16(1)
	assert big_endian_u16(digits) == u16(0x0504)
	assert big_endian_u16(pattern) == u16(0x3557)
	assert big_endian_u16(pattern) != u16(0x5735)
}

fn test_big_endian_u16_at() {
	one := expected_big_endian_bytes('\x00\x00\x01\x00')
	digits := expected_big_endian_bytes('\x00\x05\x04\x00')
	pattern := expected_big_endian_bytes('\x00\x35\x57\x00')
	assert big_endian_u16_at(one, 1) == u16(1)
	assert big_endian_u16_at(digits, 1) == u16(0x0504)
	assert big_endian_u16_at(pattern, 1) == u16(0x3557)
	assert big_endian_u16_at(pattern, 1) != u16(0x5735)
}

fn test_big_endian_u16_end() {
	one := expected_big_endian_bytes('\x00\x00\x00\x01')
	digits := expected_big_endian_bytes('\x00\x00\x05\x04')
	pattern := expected_big_endian_bytes('\x00\x00\x35\x57')
	assert big_endian_u16_end(one) == u16(1)
	assert big_endian_u16_end(digits) == u16(0x0504)
	assert big_endian_u16_end(pattern) == u16(0x3557)
	assert big_endian_u16_end(pattern) != u16(0x5735)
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

	for mut byte in buf {
		byte = 0
	}
	big_endian_put_u16_at(mut buf, 1, 1)
	assert buf == expected_big_endian_bytes('\x00\x00\x01\x00')

	for mut byte in buf {
		byte = 0
	}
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
	one := expected_big_endian_bytes('\x00\x00\x00\x01')
	digits := expected_big_endian_bytes('\x05\x04\x09\x01')
	pattern := expected_big_endian_bytes('\xf8\xa2\x9e\x21')
	assert big_endian_u32(one) == u32(1)
	assert big_endian_u32(digits) == u32(0x05040901)
	assert big_endian_u32(pattern) == u32(0xf8a29e21)
	assert big_endian_u32(pattern) != u32(0x2192a2f8)
}

fn test_big_endian_u32_at() {
	one := expected_big_endian_bytes('\x00\x00\x00\x00\x01\x00\x00\x00')
	digits := expected_big_endian_bytes('\x00\x05\x04\x09\x01\x00\x00\x00')
	pattern := expected_big_endian_bytes('\x00\xf8\xa2\x9e\x21\x00\x00\x00')
	assert big_endian_u32_at(one, 1) == u32(1)
	assert big_endian_u32_at(digits, 1) == u32(0x05040901)
	assert big_endian_u32_at(pattern, 1) == u32(0xf8a29e21)
	assert big_endian_u32_at(pattern, 1) != u32(0x2192a2f8)
}

fn test_big_endian_u32_end() {
	one := expected_big_endian_bytes('\x00\x00\x00\x00\x00\x00\x01')
	digits := expected_big_endian_bytes('\x00\x00\x00\x00\x05\x04\x09\x01')
	pattern := expected_big_endian_bytes('\x00\x00\x00\x00\xf8\xa2\x9e\x21')
	assert big_endian_u32_end(one) == u32(1)
	assert big_endian_u32_end(digits) == u32(0x05040901)
	assert big_endian_u32_end(pattern) == u32(0xf8a29e21)
	assert big_endian_u32_end(pattern) != u32(0x2192a2f8)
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

	big_endian_put_u32_at(mut buf, 1, 1)
	assert buf == expected_big_endian_bytes('\x00\x00\x00\x00\x01\x00\x00\x00')

	big_endian_put_u32_at(mut buf, 0xfdf2e68f, 1)
	assert buf == expected_big_endian_bytes('\x00\xfd\xf2\xe6\x8f\x00\x00\x00')
}

fn test_big_endian_put_u32_end() {
	mut buf := []u8{len: 8}
	big_endian_put_u32_end(mut buf, 0x872fea95)
	assert buf == expected_big_endian_bytes('\x00\x00\x00\x00\x87\x2f\xea\x95')

	big_endian_put_u32_end(mut buf, 1)
	assert buf == expected_big_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x01')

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
	one := expected_big_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x01')
	digits := expected_big_endian_bytes('\x05\x04\x09\x01\x07\x03\x06\x08')
	pattern := expected_big_endian_bytes('\xf8\xa2\x9e\x21\x7f\x9f\x8e\x8f')
	assert big_endian_u64(one) == u64(1)
	assert big_endian_u64(digits) == u64(0x0504090107030608)
	assert big_endian_u64(pattern) == u64(0xf8a29e217f9f8e8f)
	assert big_endian_u64(pattern) != u64(0x8f8e9f7f219ea2f8)
}

fn test_big_endian_u64_at() {
	one := expected_big_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x00\x01\x00\x00\x00\x00\x00\x00\x00')
	digits := expected_big_endian_bytes('\x00\x05\x04\x09\x01\x07\x03\x06\x08\x00\x00\x00\x00\x00\x00\x00')
	pattern := expected_big_endian_bytes('\x00\xf8\xa2\x9e\x21\x7f\x9f\x8e\x8f\x00\x00\x00\x00\x00\x00\x00')
	assert big_endian_u64_at(one, 1) == u64(1)
	assert big_endian_u64_at(digits, 1) == u64(0x0504090107030608)
	assert big_endian_u64_at(pattern, 1) == u64(0xf8a29e217f9f8e8f)
	assert big_endian_u64_at(pattern, 1) != u64(0x8f8e9f7f219ea2f8)
}

fn test_big_endian_u64_end() {
	one := expected_big_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x01')
	digits := expected_big_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x00\x05\x04\x09\x01\x07\x03\x06\x08')
	pattern := expected_big_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x00\xf8\xa2\x9e\x21\x7f\x9f\x8e\x8f')
	assert big_endian_u64_end(one) == u64(1)
	assert big_endian_u64_end(digits) == u64(0x0504090107030608)
	assert big_endian_u64_end(pattern) == u64(0xf8a29e217f9f8e8f)
	assert big_endian_u64_end(pattern) != u64(0x8f8e9f7f219ea2f8)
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

	big_endian_put_u64_at(mut buf, 1, 1)
	assert buf == expected_big_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x00\x01\x00\x00\x00\x00\x00\x00\x00')

	big_endian_put_u64_at(mut buf, 0xfdf2e68f8e9f7f21, 1)
	assert buf == expected_big_endian_bytes('\x00\xfd\xf2\xe6\x8f\x8e\x9f\x7f\x21\x00\x00\x00\x00\x00\x00\x00')
}

fn test_big_endian_put_u64_end() {
	mut buf := []u8{len: 16}
	big_endian_put_u64_end(mut buf, 0x872fea95fdf2e68f)
	assert buf == expected_big_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x00\x87\x2f\xea\x95\xfd\xf2\xe6\x8f')

	big_endian_put_u64_end(mut buf, 1)
	assert buf == expected_big_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x01')

	big_endian_put_u64_end(mut buf, 0xfdf2e68f8e9f7f21)
	assert buf == expected_big_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x00\xfd\xf2\xe6\x8f\x8e\x9f\x7f\x21')
}

fn test_big_endian_get_u64() {
	assert big_endian_get_u64(u64(1)) == expected_big_endian_bytes('\x00\x00\x00\x00\x00\x00\x00\x01')
	assert big_endian_get_u64(u64(0x0504090107030608)) == expected_big_endian_bytes('\x05\x04\x09\x01\x07\x03\x06\x08')
	assert big_endian_get_u64(u64(0xf8a29e217f9f8e8f)) == expected_big_endian_bytes('\xf8\xa2\x9e\x21\x7f\x9f\x8e\x8f')
	assert big_endian_get_u64(u64(0x8f8e9f7f219ea2f8)) != expected_big_endian_bytes('\xf8\xa2\x9e\x21\x7f\x9f\x8e\x8f')
}

// Big Endian Tests
fn test_big_endian_u16_fixed() {
	assert big_endian_u16_fixed([u8(0), 1]!) == u16(1)
	assert big_endian_u16_fixed([u8(5), 4]!) == u16(0x0504)
	assert big_endian_u16_fixed([u8(0x35), 0x57]!) == u16(0x3557)
	assert big_endian_u16_fixed([u8(0x35), 0x57]!) != u16(0x5735)
}

fn test_big_endian_put_u16_fixed() {
	mut buf := [2]u8{}
	big_endian_put_u16_fixed(mut buf, 0x8725)
	assert buf == [u8(0x87), 0x25]!
	big_endian_put_u16_fixed(mut buf, 0)
	assert buf == [u8(0), 0]!
	big_endian_put_u16_fixed(mut buf, 0xfdff)
	assert buf == [u8(0xfd), 0xff]!
}

fn test_big_endian_u32_fixed() {
	assert big_endian_u32_fixed([u8(0), 0, 0, 1]!) == u32(1)
	assert big_endian_u32_fixed([u8(5), 4, 9, 1]!) == u32(0x05040901)
	assert big_endian_u32_fixed([u8(0xf8), 0xa2, 0x9e, 0x21]!) == u32(0xf8a29e21)
	assert big_endian_u32_fixed([u8(0xf8), 0xa2, 0x9e, 0x21]!) != u32(0x2192a2f8)
}

fn test_big_endian_put_u32_fixed() {
	mut buf := [4]u8{}
	big_endian_put_u32_fixed(mut buf, 0x872fea95)
	assert buf == [u8(0x87), 0x2f, 0xea, 0x95]!
	big_endian_put_u32_fixed(mut buf, 0)
	assert buf == [u8(0), 0, 0, 0]!
	big_endian_put_u32_fixed(mut buf, 0xfdf2e68f)
	assert buf == [u8(0xfd), 0xf2, 0xe6, 0x8f]!
}

fn test_big_endian_u64_fixed() {
	assert big_endian_u64_fixed([u8(0), 0, 0, 0, 0, 0, 0, 1]!) == u64(1)
	assert big_endian_u64_fixed([u8(5), 4, 9, 1, 7, 3, 6, 8]!) == u64(0x0504090107030608)
	assert big_endian_u64_fixed([u8(0xf8), 0xa2, 0x9e, 0x21, 0x7f, 0x9f, 0x8e, 0x8f]!) == u64(0xf8a29e217f9f8e8f)
	assert big_endian_u64_fixed([u8(0xf8), 0xa2, 0x9e, 0x21, 0x7f, 0x9f, 0x8e, 0x8f]!) != u64(0x8f8e9f7f219ea2f8)
}

fn test_big_endian_put_u64_fixed() {
	mut buf := [8]u8{}
	big_endian_put_u64_fixed(mut buf, 0x872fea95fdf2e68f)
	assert buf == [u8(0x87), 0x2f, 0xea, 0x95, 0xfd, 0xf2, 0xe6, 0x8f]!
	big_endian_put_u64_fixed(mut buf, 0)
	assert buf == [u8(0), 0, 0, 0, 0, 0, 0, 0]!
	big_endian_put_u64_fixed(mut buf, 0xfdf2e68f8e9f7f21)
	assert buf == [u8(0xfd), 0xf2, 0xe6, 0x8f, 0x8e, 0x9f, 0x7f, 0x21]!
}

fn expected_binary_wire(expected string) []u8 {
	// Test assertions only read this byte view of the static wire fixture.
	return unsafe { expected.str.vbytes(expected.len) }
}

fn test_encode_decode_primitive_string() ! {
	a_u8 := u8(137)
	a_u16 := u16(5325)
	a_u32 := u32(255421)
	a_u64 := u64(2483294832)
	a_i8 := i8(-11)
	a_i16 := i16(-2321)
	a_i32 := i32(-54322)
	a_i64 := i64(-54212245)
	a_int := int(-32135)
	a_f32 := f32(1.37)
	a_f64 := f64(-32144.3133)
	a_bool := bool(true)
	a_rune := `♥`
	a_isize := int(-45433)
	a_usize := uint(432211)
	a_string := '♥🖊dsser333100'

	b_u8 := encode_binary(a_u8)!
	b_u16 := encode_binary(a_u16)!
	b_u32 := encode_binary(a_u32)!
	b_u64 := encode_binary(a_u64)!
	b_i8 := encode_binary(a_i8)!
	b_i16 := encode_binary(a_i16)!
	b_i32 := encode_binary(a_i32)!
	b_i64 := encode_binary(a_i64)!
	b_int := encode_binary(a_int)!
	b_f32 := encode_binary(a_f32)!
	b_f64 := encode_binary(a_f64)!
	b_bool := encode_binary(a_bool)!
	b_rune := encode_binary(a_rune)!
	b_isize := encode_binary(a_isize)!
	b_usize := encode_binary(a_usize)!
	b_string := encode_binary(a_string)!

	c_u8 := decode_binary[u8](b_u8)!
	c_u16 := decode_binary[u16](b_u16)!
	c_u32 := decode_binary[u32](b_u32)!
	c_u64 := decode_binary[u64](b_u64)!
	c_i8 := decode_binary[i8](b_i8)!
	c_i16 := decode_binary[i16](b_i16)!
	c_i32 := decode_binary[i32](b_i32)!
	c_i64 := decode_binary[i64](b_i64)!
	c_int := decode_binary[int](b_int)!
	c_f32 := decode_binary[f32](b_f32)!
	c_f64 := decode_binary[f64](b_f64)!
	c_bool := decode_binary[bool](b_bool)!
	c_rune := decode_binary[rune](b_rune)!
	c_isize := decode_binary[int](b_isize)!
	c_usize := decode_binary[uint](b_usize)!
	c_string := decode_binary[string](b_string)!

	assert a_u8 == c_u8
	assert a_u16 == c_u16
	assert a_u32 == c_u32
	assert a_u64 == c_u64
	assert a_i8 == c_i8
	assert a_i16 == c_i16
	assert a_i32 == c_i32
	assert a_i64 == c_i64
	assert a_int == c_int
	assert a_f32 == c_f32
	assert a_f64 == c_f64
	assert a_bool == c_bool
	assert a_rune == c_rune
	assert a_isize == c_isize
	assert a_usize == c_usize
	assert a_string == c_string

	assert b_u8 == expected_binary_wire('\x89')
	assert b_u16 == expected_binary_wire('\xcd\x14')
	assert b_u32 == expected_binary_wire('\xbd\xe5\x03\x00')
	assert b_u64 == expected_binary_wire('\x70\x12\x04\x94\x00\x00\x00\x00')
	assert b_i8 == expected_binary_wire('\xf5')
	assert b_i16 == expected_binary_wire('\xef\xf6')
	assert b_i32 == expected_binary_wire('\xce\x2b\xff\xff')
	assert b_i64 == expected_binary_wire('\x6b\xc9\xc4\xfc\xff\xff\xff\xff')
	assert b_int == expected_binary_wire('\x79\x82\xff\xff\xff\xff\xff\xff')
	assert b_f32 == expected_binary_wire('\x29\x5c\xaf\x3f')
	assert b_f64 == expected_binary_wire('\x76\x71\x1b\x0d\x14\x64\xdf\xc0')
	assert b_bool == expected_binary_wire('\x01')
	assert b_rune == expected_binary_wire('\x65\x26\x00\x00')
	assert b_string == expected_binary_wire('\x12\x00\x00\x00\x00\x00\x00\x00' +
		'\xe2\x99\xa5\xf0\x9f\x96\x8a\x64\x73\x73\x65\x72\x33\x33\x33\x31' +
		'\x30\x30')
	assert b_isize == expected_binary_wire('\x87\x4e\xff\xff\xff\xff\xff\xff')
	if sizeof(uint) == 8 {
		assert b_usize == expected_binary_wire('\x53\x98\x06\x00\x00\x00\x00\x00')
	} else {
		assert b_usize == expected_binary_wire('\x53\x98\x06\x00')
	}
}

fn test_encode_decode_array() {
	a_u8 := [u8(137), 21]
	a_u16 := [u16(5325), 322]
	a_u32 := [u32(255421), 34255]
	a_u64 := [u64(2483294832), 321554321]
	a_i8 := [i8(-11), 17]
	a_i16 := [i16(-2321), 6543]
	a_i32 := [i32(-54322), 23326]
	a_i64 := [i64(-54212245), 54223333]
	a_int := [int(-32135), 732561]
	a_f32 := [f32(1.37), -5442.3]
	a_f64 := [f64(-32144.3133), 432e-13]
	a_bool := [bool(true), false]
	a_rune := [`♥`, `🖊`]
	a_isize := [int(-45433), 24342]
	a_usize := [uint(432211), 888533]
	a_string := ['♥', '🖊', 'dfd21']

	b_u8 := encode_binary(a_u8)!
	b_u16 := encode_binary(a_u16)!
	b_u32 := encode_binary(a_u32)!
	b_u64 := encode_binary(a_u64)!
	b_i8 := encode_binary(a_i8)!
	b_i16 := encode_binary(a_i16)!
	b_i32 := encode_binary(a_i32)!
	b_i64 := encode_binary(a_i64)!
	b_int := encode_binary(a_int)!
	b_f32 := encode_binary(a_f32)!
	b_f64 := encode_binary(a_f64)!
	b_bool := encode_binary(a_bool)!
	b_rune := encode_binary(a_rune)!
	b_isize := encode_binary(a_isize)!
	b_usize := encode_binary(a_usize)!
	b_string := encode_binary(a_string)!

	c_u8 := decode_binary[[]u8](b_u8)!
	c_u16 := decode_binary[[]u16](b_u16)!
	c_u32 := decode_binary[[]u32](b_u32)!
	c_u64 := decode_binary[[]u64](b_u64)!
	c_i8 := decode_binary[[]i8](b_i8)!
	c_i16 := decode_binary[[]i16](b_i16)!
	c_i32 := decode_binary[[]i32](b_i32)!
	c_i64 := decode_binary[[]i64](b_i64)!
	c_int := decode_binary[[]int](b_int)!
	c_f32 := decode_binary[[]f32](b_f32)!
	c_f64 := decode_binary[[]f64](b_f64)!
	c_bool := decode_binary[[]bool](b_bool)!
	c_rune := decode_binary[[]rune](b_rune)!
	c_isize := decode_binary[[]int](b_isize)!
	c_usize := decode_binary[[]uint](b_usize)!
	c_string := decode_binary[[]string](b_string)!

	assert a_u8 == c_u8
	assert a_u16 == c_u16
	assert a_u32 == c_u32
	assert a_u64 == c_u64
	assert a_i8 == c_i8
	assert a_i16 == c_i16
	assert a_i32 == c_i32
	assert a_i64 == c_i64
	assert a_int == c_int
	assert a_f32 == c_f32
	assert a_f64 == c_f64
	assert a_bool == c_bool
	assert a_rune == c_rune
	assert a_isize == c_isize
	assert a_usize == c_usize
	assert a_string == c_string

	assert b_u8 == expected_binary_wire('\x02\x00\x00\x00\x00\x00\x00\x00' +
		'\x89\x15')
	assert b_u16 == expected_binary_wire('\x02\x00\x00\x00\x00\x00\x00\x00' +
		'\xcd\x14\x42\x01')
	assert b_u32 == expected_binary_wire('\x02\x00\x00\x00\x00\x00\x00\x00' +
		'\xbd\xe5\x03\x00\xcf\x85\x00\x00')
	assert b_u64 == expected_binary_wire('\x02\x00\x00\x00\x00\x00\x00\x00' +
		'\x70\x12\x04\x94\x00\x00\x00\x00\x91\x87\x2a\x13\x00\x00\x00\x00')
	assert b_i8 == expected_binary_wire('\x02\x00\x00\x00\x00\x00\x00\x00' +
		'\xf5\x11')
	assert b_i16 == expected_binary_wire('\x02\x00\x00\x00\x00\x00\x00\x00' +
		'\xef\xf6\x8f\x19')
	assert b_i32 == expected_binary_wire('\x02\x00\x00\x00\x00\x00\x00\x00' +
		'\xce\x2b\xff\xff\x1e\x5b\x00\x00')
	assert b_i64 == expected_binary_wire('\x02\x00\x00\x00\x00\x00\x00\x00' +
		'\x6b\xc9\xc4\xfc\xff\xff\xff\xff\xe5\x61\x3b\x03\x00\x00\x00\x00')
	assert b_int == expected_binary_wire('\x02\x00\x00\x00\x00\x00\x00\x00' +
		'\x79\x82\xff\xff\xff\xff\xff\xff\x91\x2d\x0b\x00\x00\x00\x00\x00')
	assert b_f32 == expected_binary_wire('\x02\x00\x00\x00\x00\x00\x00\x00' +
		'\x29\x5c\xaf\x3f\x66\x12\xaa\xc5')
	assert b_f64 == expected_binary_wire('\x02\x00\x00\x00\x00\x00\x00\x00' +
		'\x76\x71\x1b\x0d\x14\x64\xdf\xc0\xfd\xfb\xfd\x07\xdc\xbf\xc7\x3d')
	assert b_bool == expected_binary_wire('\x02\x00\x00\x00\x00\x00\x00\x00' +
		'\x01\x00')
	assert b_rune == expected_binary_wire('\x02\x00\x00\x00\x00\x00\x00\x00' +
		'\x65\x26\x00\x00\x8a\xf5\x01\x00')
	assert b_string == expected_binary_wire('\x03\x00\x00\x00\x00\x00\x00\x00' +
		'\x03\x00\x00\x00\x00\x00\x00\x00\xe2\x99\xa5\x04\x00\x00\x00\x00' +
		'\x00\x00\x00\xf0\x9f\x96\x8a\x05\x00\x00\x00\x00\x00\x00\x00\x64' +
		'\x66\x64\x32\x31')
	assert b_isize == expected_binary_wire('\x02\x00\x00\x00\x00\x00\x00\x00' +
		'\x87\x4e\xff\xff\xff\xff\xff\xff\x16\x5f\x00\x00\x00\x00\x00\x00')
	if sizeof(uint) == 8 {
		assert b_usize == expected_binary_wire('\x02\x00\x00\x00\x00\x00\x00\x00' +
			'\x53\x98\x06\x00\x00\x00\x00\x00\xd5\x8e\x0d\x00\x00\x00\x00\x00')
	} else {
		assert b_usize == expected_binary_wire('\x02\x00\x00\x00\x00\x00\x00\x00' +
			'\x53\x98\x06\x00\xd5\x8e\x0d\x00')
	}
}

struct St {
	i int
}

fn test_encode_decode_map() {
	a_map_string_string := {
		'abc': 'def'
	}
	a_map_string_int := {
		'abc': int(21343)
	}
	a_map_string_u8 := {
		'abc': u8(37)
	}
	a_map_string_u16 := {
		'abc': u16(3347)
	}
	a_map_string_u32 := {
		'abc': u32(333347)
	}
	a_map_string_u64 := {
		'abc': u64(64423)
	}
	a_map_string_i8 := {
		'abc': i8(-37)
	}
	a_map_string_i16 := {
		'abc': i16(-3347)
	}
	a_map_string_i32 := {
		'abc': i32(-333347)
	}
	a_map_string_i64 := {
		'abc': i64(-64423)
	}
	a_map_string_f32 := {
		'abc': f32(1.543)
	}
	a_map_string_f64 := {
		'abc': f64(1.54e31)
	}
	a_map_string_bool := {
		'abc': true
	}
	a_map_string_rune := {
		'abc': `♥`
	}
	a_map_string_isize := {
		'abc': int(-45433)
	}
	a_map_string_usize := {
		'abc': uint(432211)
	}

	a_map_string_struct := {
		's': St{1}
	}

	b_map_string_string := encode_binary(a_map_string_string)!
	b_map_string_int := encode_binary(a_map_string_int)!
	b_map_string_u8 := encode_binary(a_map_string_u8)!
	b_map_string_u16 := encode_binary(a_map_string_u16)!
	b_map_string_u32 := encode_binary(a_map_string_u32)!
	b_map_string_u64 := encode_binary(a_map_string_u64)!
	b_map_string_i8 := encode_binary(a_map_string_i8)!
	b_map_string_i16 := encode_binary(a_map_string_i16)!
	b_map_string_i32 := encode_binary(a_map_string_i32)!
	b_map_string_i64 := encode_binary(a_map_string_i64)!
	b_map_string_f32 := encode_binary(a_map_string_f32)!
	b_map_string_f64 := encode_binary(a_map_string_f64)!
	b_map_string_bool := encode_binary(a_map_string_bool)!
	b_map_string_rune := encode_binary(a_map_string_rune)!
	b_map_string_isize := encode_binary(a_map_string_isize)!
	b_map_string_usize := encode_binary(a_map_string_usize)!
	b_map_string_struct := encode_binary(a_map_string_struct)!

	c_map_string_string := decode_binary[map[string]string](b_map_string_string)!
	c_map_string_int := decode_binary[map[string]int](b_map_string_int)!
	c_map_string_u8 := decode_binary[map[string]u8](b_map_string_u8)!
	c_map_string_u16 := decode_binary[map[string]u16](b_map_string_u16)!
	c_map_string_u32 := decode_binary[map[string]u32](b_map_string_u32)!
	c_map_string_u64 := decode_binary[map[string]u64](b_map_string_u64)!
	c_map_string_i8 := decode_binary[map[string]i8](b_map_string_i8)!
	c_map_string_i16 := decode_binary[map[string]i16](b_map_string_i16)!
	c_map_string_i32 := decode_binary[map[string]i32](b_map_string_i32)!
	c_map_string_i64 := decode_binary[map[string]i64](b_map_string_i64)!
	c_map_string_f32 := decode_binary[map[string]f32](b_map_string_f32)!
	c_map_string_f64 := decode_binary[map[string]f64](b_map_string_f64)!
	c_map_string_bool := decode_binary[map[string]bool](b_map_string_bool)!
	c_map_string_rune := decode_binary[map[string]rune](b_map_string_rune)!
	c_map_string_isize := decode_binary[map[string]int](b_map_string_isize)!
	c_map_string_usize := decode_binary[map[string]uint](b_map_string_usize)!
	c_map_string_struct := decode_binary[map[string]St](b_map_string_struct)!

	assert a_map_string_string == c_map_string_string
	assert a_map_string_int == c_map_string_int
	assert a_map_string_u8 == c_map_string_u8
	assert a_map_string_u16 == c_map_string_u16
	assert a_map_string_u32 == c_map_string_u32
	assert a_map_string_u64 == c_map_string_u64
	assert a_map_string_i8 == c_map_string_i8
	assert a_map_string_i16 == c_map_string_i16
	assert a_map_string_i32 == c_map_string_i32
	assert a_map_string_i64 == c_map_string_i64
	assert a_map_string_f32 == c_map_string_f32
	assert a_map_string_f64 == c_map_string_f64
	assert a_map_string_bool == c_map_string_bool
	assert a_map_string_rune == c_map_string_rune
	assert a_map_string_isize == c_map_string_isize
	assert a_map_string_usize == c_map_string_usize
	assert a_map_string_struct == c_map_string_struct

	assert b_map_string_string == expected_binary_wire('\x01\x00\x00\x00\x00\x00\x00\x00\x03\x00\x00\x00\x00\x00\x00\x00abc' +
		'\x03\x00\x00\x00\x00\x00\x00\x00\x64\x65\x66')
	assert b_map_string_int == expected_binary_wire('\x01\x00\x00\x00\x00\x00\x00\x00\x03\x00\x00\x00\x00\x00\x00\x00abc' +
		'\x5f\x53\x00\x00\x00\x00\x00\x00')
	assert b_map_string_u8 == expected_binary_wire('\x01\x00\x00\x00\x00\x00\x00\x00\x03\x00\x00\x00\x00\x00\x00\x00abc' +
		'\x25')
	assert b_map_string_u16 == expected_binary_wire('\x01\x00\x00\x00\x00\x00\x00\x00\x03\x00\x00\x00\x00\x00\x00\x00abc' +
		'\x13\x0d')
	assert b_map_string_u32 == expected_binary_wire('\x01\x00\x00\x00\x00\x00\x00\x00\x03\x00\x00\x00\x00\x00\x00\x00abc' +
		'\x23\x16\x05\x00')
	assert b_map_string_u64 == expected_binary_wire('\x01\x00\x00\x00\x00\x00\x00\x00\x03\x00\x00\x00\x00\x00\x00\x00abc' +
		'\xa7\xfb\x00\x00\x00\x00\x00\x00')
	assert b_map_string_i8 == expected_binary_wire('\x01\x00\x00\x00\x00\x00\x00\x00\x03\x00\x00\x00\x00\x00\x00\x00abc' +
		'\xdb')
	assert b_map_string_i16 == expected_binary_wire('\x01\x00\x00\x00\x00\x00\x00\x00\x03\x00\x00\x00\x00\x00\x00\x00abc' +
		'\xed\xf2')
	assert b_map_string_i32 == expected_binary_wire('\x01\x00\x00\x00\x00\x00\x00\x00\x03\x00\x00\x00\x00\x00\x00\x00abc' +
		'\xdd\xe9\xfa\xff')
	assert b_map_string_i64 == expected_binary_wire('\x01\x00\x00\x00\x00\x00\x00\x00\x03\x00\x00\x00\x00\x00\x00\x00abc' +
		'\x59\x04\xff\xff\xff\xff\xff\xff')
	assert b_map_string_f32 == expected_binary_wire('\x01\x00\x00\x00\x00\x00\x00\x00\x03\x00\x00\x00\x00\x00\x00\x00abc' +
		'\x06\x81\xc5\x3f')
	assert b_map_string_f64 == expected_binary_wire('\x01\x00\x00\x00\x00\x00\x00\x00\x03\x00\x00\x00\x00\x00\x00\x00abc' +
		'\xd4\xba\xdd\xad\x02\x4c\x68\x46')
	assert b_map_string_bool == expected_binary_wire('\x01\x00\x00\x00\x00\x00\x00\x00\x03\x00\x00\x00\x00\x00\x00\x00abc' +
		'\x01')
	assert b_map_string_rune == expected_binary_wire('\x01\x00\x00\x00\x00\x00\x00\x00\x03\x00\x00\x00\x00\x00\x00\x00abc' +
		'\x65\x26\x00\x00')
	assert b_map_string_isize == expected_binary_wire('\x01\x00\x00\x00\x00\x00\x00\x00\x03\x00\x00\x00\x00\x00\x00\x00abc' +
		'\x87\x4e\xff\xff\xff\xff\xff\xff')
	if sizeof(uint) == 8 {
		assert b_map_string_usize == expected_binary_wire('\x01\x00\x00\x00\x00\x00\x00\x00\x03\x00\x00\x00\x00\x00\x00\x00abc' +
			'\x53\x98\x06\x00\x00\x00\x00\x00')
	} else {
		assert b_map_string_usize == expected_binary_wire('\x01\x00\x00\x00\x00\x00\x00\x00\x03\x00\x00\x00\x00\x00\x00\x00abc' +
			'\x53\x98\x06\x00')
	}
	assert b_map_string_struct == expected_binary_wire('\x01\x00\x00\x00\x00\x00\x00\x00' +
		'\x01\x00\x00\x00\x00\x00\x00\x00\x73\x01\x00\x00\x00\x00\x00\x00' +
		'\x00')
}

struct MyStruct {
	f_u8           u8
	f_u16          u16
	f_u32          u32
	f_u64          u64
	f_i8           i8
	f_i16          i16
	f_i32          i32
	f_i64          i64
	f_int          int
	f_f32          f32
	f_f64          f64
	f_bool         bool
	f_rune         rune
	f_isize        int
	f_usize        uint
	f_string       string
	f_array_u8     []u8
	f_array_string []string
}

fn test_encode_decode_struct() {
	a_struct := MyStruct{
		f_u8:           u8(31)
		f_u16:          u16(57)
		f_u32:          u32(6432)
		f_u64:          u64(7896423)
		f_i8:           i8(-22)
		f_i16:          i16(-5433)
		f_i32:          i32(-54244)
		f_i64:          i64(-8322234)
		f_int:          int(4235)
		f_f32:          f32(1.5382)
		f_f64:          f64(22421.32)
		f_bool:         bool(true)
		f_rune:         rune(`♥`)
		f_isize:        int(42323)
		f_usize:        uint(83842)
		f_string:       'fds♥323s'
		f_array_u8:     [u8(32), 22, 55, 72]
		f_array_string: ['dfdss', 'dfsd3', '54344']
	}

	b_struct := encode_binary(a_struct)!
	c_struct := decode_binary[MyStruct](b_struct)!

	assert a_struct == c_struct
}

struct MyStruct_SkipFields {
mut:
	f_u8           u8
	f_u16          u16 @[serialize: '-']
	f_u32          u32
	f_u64          u64
	f_i8           i8
	f_i16          i16
	f_i32          i32
	f_i64          i64
	f_int          int
	f_f32          f32
	f_f64          f64
	f_bool         bool
	f_rune         rune
	f_isize        int
	f_usize        uint
	f_string       string
	f_array_u8     []u8 @[serialize: '-']
	f_array_string []string
}

fn test_encode_decode_struct_skip_fields() {
	a_struct := MyStruct_SkipFields{
		f_u8:           u8(31)
		f_u16:          u16(57)
		f_u32:          u32(6432)
		f_u64:          u64(7896423)
		f_i8:           i8(-22)
		f_i16:          i16(-5433)
		f_i32:          i32(-54244)
		f_i64:          i64(-8322234)
		f_int:          int(4235)
		f_f32:          f32(1.5382)
		f_f64:          f64(22421.32)
		f_bool:         bool(true)
		f_rune:         rune(`♥`)
		f_isize:        int(42323)
		f_usize:        uint(83842)
		f_string:       'fds♥323s'
		f_array_u8:     [u8(32), 22, 55, 72]
		f_array_string: ['dfdss', 'dfsd3', '54344']
	}

	b_struct := encode_binary(a_struct)!
	mut c_struct := decode_binary[MyStruct_SkipFields](b_struct)!

	assert a_struct != c_struct

	c_struct.f_u16 = u16(57)
	c_struct.f_array_u8 = [u8(32), 22, 55, 72]
	assert a_struct == c_struct
}

struct ComplexStruct {
	f_u8      u8
	f_u32     u32
	f_u64     u64
	f_string  string
	f_structs []MyStruct
	f_maps    []map[string]string
}

fn test_encode_decode_complex() {
	a_complex := ComplexStruct{
		f_u8:      u8(78)
		f_u32:     u32(0x11223344)
		f_u64:     u64(0x55667788)
		f_string:  'complex'
		f_structs: [
			MyStruct{
				f_u8:           u8(31)
				f_u16:          u16(57)
				f_u32:          u32(6432)
				f_u64:          u64(7896423)
				f_i8:           i8(-22)
				f_i16:          i16(-5433)
				f_i32:          i32(-54244)
				f_i64:          i64(-8322234)
				f_int:          int(4235)
				f_f32:          f32(1.5382)
				f_f64:          f64(22421.32)
				f_bool:         bool(true)
				f_rune:         rune(`♥`)
				f_isize:        int(42323)
				f_usize:        uint(83842)
				f_string:       'fds♥323s'
				f_array_u8:     [u8(32), 22, 55, 72]
				f_array_string: ['dfdss', 'dfsd3', '54344']
			},
			MyStruct{
				f_u8:           u8(41)
				f_u16:          u16(67)
				f_u32:          u32(7432)
				f_u64:          u64(8896423)
				f_i8:           i8(-32)
				f_i16:          i16(-6433)
				f_i32:          i32(-64244)
				f_i64:          i64(-9322234)
				f_int:          int(5235)
				f_f32:          f32(2.5382)
				f_f64:          f64(32421.32)
				f_bool:         bool(true)
				f_rune:         rune(`♥`)
				f_isize:        int(52323)
				f_usize:        uint(93842)
				f_string:       'ads♥323s'
				f_array_u8:     [u8(22), 22, 55, 72]
				f_array_string: ['dxfdss', 'dsefsd3', 'po54344']
			},
		]
		f_maps:    [
			{
				'abc': 'def'
			},
			{
				'123': '456'
			},
			{
				',./': '!@#'
			},
		]
	}

	b_complex := encode_binary(a_complex)!
	c_complex := decode_binary[ComplexStruct](b_complex)!

	assert a_complex == c_complex

	// big endian test
	b_complex_big_endian := encode_binary(a_complex, big_endian: true)!
	c_complex_big_endian := decode_binary[ComplexStruct](b_complex_big_endian, big_endian: true)!

	assert b_complex != b_complex_big_endian
	assert a_complex == c_complex_big_endian
}

struct SharedFieldStruct {
pub mut:
	a int
	b shared map[string]string
	c int
}

fn test_skip_shared_field() {
	x := SharedFieldStruct{
		a: 100
		b: {
			'a': 'a'
			'b': 'b'
		}
		c: 200
	}
	x_u8 := encode_binary(x)!
	assert x_u8 == expected_binary_wire('\x64\x00\x00\x00\x00\x00\x00\x00\xc8\x00\x00\x00\x00\x00\x00\x00')
	y := decode_binary[SharedFieldStruct](x_u8)!
	assert '${y}' == 'binary.SharedFieldStruct{
    a: 100
    b: {}
    c: 200
}'
}

fn test_encode_decode_empty_compound() ! {
	// encode_binary accepts empty values, so decode_binary must too
	b_arr := encode_binary([]int{})!
	assert b_arr == expected_binary_wire('\x00\x00\x00\x00\x00\x00\x00\x00')
	c_arr := decode_binary[[]int](b_arr)!
	assert c_arr.len == 0

	b_u8 := encode_binary([]u8{})!
	c_u8 := decode_binary[[]u8](b_u8)!
	assert c_u8.len == 0

	b_str := encode_binary('')!
	assert b_str == expected_binary_wire('\x00\x00\x00\x00\x00\x00\x00\x00')
	c_str := decode_binary[string](b_str)!
	assert c_str == ''

	a_map := map[string]int{}
	b_map := encode_binary(a_map)!
	assert b_map == expected_binary_wire('\x00\x00\x00\x00\x00\x00\x00\x00')
	c_map := decode_binary[map[string]int](b_map)!
	assert c_map.len == 0
}

fn test_decode_crafted_invalid_lengths() {
	// a malformed length prefix close to `int` max must produce a clean error,
	// and never panic with an allocation failure or an out of range slice index
	mut crafted := []u8{len: 8, init: u8(255)}
	crafted[7] = u8(0x7f) // little endian 0x7fffffffffffffff
	mut err_arr := ''
	c_arr := decode_binary[[]u8](crafted, DecodeConfig{}) or {
		err_arr = err.msg()
		[]u8{}
	}
	assert err_arr.contains('invalid array length')
	assert c_arr.len == 0
	mut err_str := ''
	c_str := decode_binary[string](crafted, DecodeConfig{}) or {
		err_str = err.msg()
		''
	}
	assert err_str.contains('invalid string length')
	assert c_str == ''
	mut err_map := ''
	c_map := decode_binary[map[string]int](crafted, DecodeConfig{}) or {
		err_map = err.msg()
		map[string]int{}
	}
	assert err_map.contains('invalid map length')
	assert c_map.len == 0

	// a prefix that u64 -> int narrowing can truncate to 0 (32-bit targets) must still be rejected
	mut truncated := []u8{len: 8} // little endian 0x0000000100000000
	truncated[4] = 1
	mut err_zero_arr := ''
	c_zero_arr := decode_binary[[]u8](truncated, DecodeConfig{}) or {
		err_zero_arr = err.msg()
		[]u8{}
	}
	assert err_zero_arr.contains('invalid array length')
	assert c_zero_arr.len == 0
	mut err_zero_str := ''
	c_zero_str := decode_binary[string](truncated, DecodeConfig{}) or {
		err_zero_str = err.msg()
		''
	}
	assert err_zero_str.contains('invalid string length')
	assert c_zero_str == ''
	mut err_zero_map := ''
	c_zero_map := decode_binary[map[string]int](truncated, DecodeConfig{}) or {
		err_zero_map = err.msg()
		map[string]int{}
	}
	assert err_zero_map.contains('invalid map length')
	assert c_zero_map.len == 0
}
