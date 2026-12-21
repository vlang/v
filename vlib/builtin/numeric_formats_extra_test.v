// Tests for integer and float formatting helpers that the existing tests
// do not exercise.
module builtin

fn test_int_hex_full() {
	assert int(20).hex_full() == '00000014'
	assert int(-20).hex_full() == 'ffffffec'
	assert u8(5).hex_full() == '05'
	assert i8(-5).hex_full() == 'fb'
	assert u16(5).hex_full() == '0005'
	assert i16(-5).hex_full() == 'fffb'
	assert u32(5).hex_full() == '00000005'
	assert i64(-5).hex_full() == 'fffffffffffffffb'
	assert u64(2).hex_full() == '0000000000000002'
	assert voidptr(255).hex_full() == '00000000000000ff'
	assert 255.hex_full() == '00000000000000ff'
}

fn test_int_hex_variants() {
	assert i8(8).hex() == '08'
	assert i8(0).hex() == '00'
	assert u16(2).hex() == '2'
	assert u16(0).hex() == '0'
	assert u16(200).hex() == 'c8'
	assert i16(200).hex() == 'c8'
	assert int(8).hex2() == '0x8'
	assert int(18).hex2() == '0x12'
	assert 255.hex() == 'ff'
}

fn test_pointer_str() {
	p := voidptr(255)
	assert p.str() == '0xff'
	unsafe {
		assert byteptr(p).str() == '0xff'
		assert charptr(p).str() == '0xff'
	}
}

fn test_isize_and_char_str() {
	assert isize(5).str() == '5'
	assert isize(-3).str() == '-3'
	c := char(65)
	cp := &c
	assert cp.str() == u64(cp).hex()
}

fn test_u8_str_escaped() {
	assert u8(0).str_escaped() == r'`\0`'
	assert u8(7).str_escaped() == r'`\a`'
	assert u8(8).str_escaped() == r'`\b`'
	assert u8(9).str_escaped() == r'`\t`'
	assert u8(10).str_escaped() == r'`\n`'
	assert u8(11).str_escaped() == r'`\v`'
	assert u8(12).str_escaped() == r'`\f`'
	assert u8(13).str_escaped() == r'`\r`'
	assert u8(27).str_escaped() == r'`\e`'
	assert u8(`a`).str_escaped() == 'a'
	assert u8(200).str_escaped() == '0xc8'
}

fn test_float_scientific_and_long_formats() {
	assert f64(1.234).strsci(3) == '1.234e+00'
	assert f64(1.23456).strlong() == '1.23456'
	assert f32(1.234).strsci(3) == '1.234e+00'
	assert f32(1.5).strlong() == '1.5'
}

fn test_float_min() {
	assert f32_min(2.0, 3.0) == f32(2.0)
	assert f32_min(3.0, 2.0) == f32(2.0)
	assert f64_min(2.0, 3.0) == 2.0
	assert f64_min(3.0, 2.0) == 2.0
}

fn test_u128_i128_string_parsing() {
	assert '12345'.u128() == u128(12345)
	assert '+42'.u128() == u128(42)
	assert ''.u128() == u128(0)
	assert '12x'.u128() == u128(0)
	assert '-12345'.i128() == i128(-12345)
	assert '+7'.i128() == i128(7)
	assert '8'.i128() == i128(8)
	assert 'oops'.i128() == i128(0)
	s := 'abc'
	i := i128(1)
	assert s[i] == u8(`b`)
	u := u128(2)
	assert s[u] == u8(`c`)
}
