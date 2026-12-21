import strconv

struct StrInt { // test struct
	str_value string
	int_value int
}

// test what should be caught by atoi_common_check
fn test_common_check() {
	// Parsing of these strings should fail on all types.
	ko := [
		'', // Empty string
		'-', // Only sign
		'+', // Only sign
		'_', // Only Underscore
		'_10', // Start with underscore
		'+_10', // Start with underscore after sign.
		'-_16', // Start with underscore after sign.
		'123_', // End with underscore
	]!

	for v in ko {
		if r := strconv.atoi(v) {
			// These conversions should fail so force assertion !
			assert false, 'The string "${v}" should not succeed or be considered as valid ${r}).'
		} else {
			// println('Parsing fails as it should for : "${v}')
			assert true
		}
	}
}

// Test things accepted, and rejected in atoi_common function.
fn test_atoi_common() {
	// Parsing of theses value should succeed on all types.
	ok := [
		StrInt{'1', 1},
		StrInt{'-1', -1},
		StrInt{'0', 0},
		StrInt{'+0', 0},
		StrInt{'-0', 0},
		StrInt{'-0_00', 0},
		StrInt{'+0_00', 0},
		StrInt{'+1', 1},
		StrInt{'+123', 123},
		StrInt{'-1_2_1', -121},
		StrInt{'00000006', 6},
		StrInt{'0_0_0_0_0_0_0_6', 6},
	]!

	// Check that extracted int value matches its string.
	for v in ok {
		// println('Parsing ${v.str_value} should equals ${v.int_value}')
		assert strconv.atoi(v.str_value)! == v.int_value
	}

	ko := [ // Parsing of these strings should fail on all types.
		'-3__1', // Two consecutives underscore.
		'-3_1A', // Non radix 10 char.
		'A42', // Non radix 10 char.
	]!

	for v in ko {
		if r := strconv.atoi(v) {
			// These conversions should fail so force assertion !
			assert false, 'The string ${v} int extraction should not succeed or be considered as valid ${r}).'
		} else {
			// println('Parsing fails as it should for : "${v}')
			assert true
		}
	}
}

// performs numeric (bounds) tests over int type.
fn test_atoi() {
	ok := [
		StrInt{'1', 1},
		StrInt{'-1', -1},
		StrInt{'0', 0},
		StrInt{'+3_14159', 314159},
		StrInt{'-1_00_1', -1001},
		StrInt{'-1_024', -1024},
		StrInt{'123_456_789', 123456789},
		StrInt{'00000006', 6},
		StrInt{'0_0_0_0_0_0_0_6', 6},
		StrInt{'2147483647', max_i32},
		StrInt{'-2147483648', min_i32},
	]!

	// Check that extracted int value matches its string.
	for v in ok {
		// println('Parsing ${v.str_value} should equals ${v.int_value}')
		assert strconv.atoi(v.str_value)! == v.int_value
	}

	// Parsing of these values should fail !
	ko := [
		'-2147483649', // 32bits underflow by 1.
		'+2147483648', // 32 bit overflow by 1.
		'+3147483648', // 32 bit overflow by a lot.
		'-2147244836470', // Large underflow.
		'+86842255899621148766244',
	]!

	for v in ko {
		if r := strconv.atoi(v) {
			// These conversions should fail so force assertion !
			assert false, 'The string ${v} int extraction should not succeed or be considered as valid ${r}).'
		} else {
			// println('Parsing fails as it should for : "${v}')
			assert true
		}
	}
}

// performs numeric (bounds) tests over i8 type.
fn test_atoi8() {
	struct StrI8 { // Inner test struct
		str_value string
		int_value i8
	}

	ok := [
		StrI8{'0', 0}, // All kind of zeroes
		StrI8{'+0', 0},
		StrI8{'-0', 0},
		StrI8{'-0_00', 0},
		StrI8{'+0_00', 0},
		StrI8{'1', 1},
		StrI8{'+1', 1},
		StrI8{'-1', -1},
		StrI8{'+123', 123},
		StrI8{'-1_2_1', -121},
		StrI8{'0_0_0_0_0_0_0_6', 6},
		StrI8{'127', max_i8},
		StrI8{'-128', min_i8},
	]!

	// Check that extracted int value matches its string.
	for v in ok {
		// println('Parsing ${v.str_value} should equals ${v.int_value}')
		assert strconv.atoi8(v.str_value)! == v.int_value
	}

	// Parsing of these values should fail !
	ko := [
		'-129', // i8 bits underflow by 1.
		'+128', // i8 bit overflow by 1.
		'+256', // i8 overflow with value equal to max u8.
		'+3147483648', // i8 bit overflow by a lot.
		'-4836470', // Large i8 underflow.
	]!

	for v in ko {
		if r := strconv.atoi8(v) {
			// These conversions should fail so force assertion !
			assert false, 'The string ${v} int extraction should not succeed or be considered as valid ${r}).'
		} else {
			// println('Parsing fails as it should for : "${v}')
			assert true
		}
	}
}

// performs numeric (bounds) tests over i16 type.
fn test_atoi16() {
	struct StrI16 { // Inner test struct
		str_value string
		int_value i16
	}

	ok := [
		StrI16{'0', 0}, // All kind of zeroes
		StrI16{'+0', 0},
		StrI16{'-0', 0},
		StrI16{'-0_00', 0},
		StrI16{'+0_00', 0},
		StrI16{'1', 1},
		StrI16{'+1', 1},
		StrI16{'-1', -1},
		StrI16{'+123', 123},
		StrI16{'-1_2_1', -121},
		StrI16{'0_0_0_0_0_0_0_6', 6},
		StrI16{'32767', max_i16},
		StrI16{'-32768', min_i16},
	]!

	// Check that extracted int value matches its string.
	for v in ok {
		// println('Parsing ${v.str_value} should equals ${v.int_value}')
		assert strconv.atoi16(v.str_value)! == v.int_value
	}

	// Parsing of these values should fail !
	ko := [
		'-32769', // i16 bits underflow by 1.
		'+32768', // i16 bit overflow by 1.
		'+45_000', // i16 bit overflow by a lot.
		'65536', // i16 overflow with value equal to u16 max.
		'-483_647_909', // Large i16 underflow.
	]!

	for v in ko {
		if r := strconv.atoi16(v) {
			// These conversions should fail so force assertion !
			assert false, 'The string ${v} int extraction should not succeed or be considered as valid ${r}).'
		} else {
			// println('Parsing fails as it should for : "${v}')
			assert true
		}
	}
}

// performs numeric (bounds) tests over i32 type. This test is redundant with atoi
// which performs same on int (actually 32bits). In the future, int COULD be mapped
// on arch with (e.g 64bits). That's why this test exists.
fn test_atoi32() {
	struct StrI32 { // Inner test struct
		str_value string
		int_value i32
	}

	ok := [
		StrI32{'0', 0}, // All kind of zeroes
		StrI32{'+0', 0},
		StrI32{'-0', 0},
		StrI32{'-0_00', 0},
		StrI32{'+0_00', 0},
		StrI32{'1', 1},
		StrI32{'+1', 1},
		StrI32{'-1', -1},
		StrI32{'+123', 123},
		StrI32{'-1_2_1', -121},
		StrI32{'0_0_0_0_0_0_0_6', 6},
		StrI32{'2147483647', max_i32},
		StrI32{'-2147483648', min_i32},
	]!

	// Check that extracted int value matches its string.
	for v in ok {
		// println('Parsing ${v.str_value} should equals ${v.int_value}')
		assert strconv.atoi32(v.str_value)! == v.int_value
	}

	// Parsing of these values should fail !
	ko := [
		'-2147483649', // i32 bits underflow by 1.
		'+2147483648', // i32 bit overflow by 1.
		'+4294967295', // Large Overflow but equal to u32 max.
		'-483_647_909_912_754', // Large i32 underflow.
	]!

	for v in ko {
		if r := strconv.atoi32(v) {
			// These conversions should fail so force assertion !
			assert false, 'The string ${v} int extraction should not succeed or be considered as valid ${r}).'
		} else {
			// println('Parsing fails as it should for : "${v}')
			assert true
		}
	}
}

fn test_atoi64() {
	struct StrI64 { // Inner test struct
		str_value string
		int_value i64
	}

	ok := [
		StrI64{'0', 0}, // All kind of zeroes
		StrI64{'+0', 0},
		StrI64{'-0', 0},
		StrI64{'-0_00', 0},
		StrI64{'+0_00', 0},
		StrI64{'1', 1},
		StrI64{'+1', 1},
		StrI64{'-1', -1},
		StrI64{'+123', 123},
		StrI64{'-1_2_1', -121},
		StrI64{'0_0_0_0_0_0_0_6', 6},
		StrI64{'9223372036854775807', max_i64},
		StrI64{'-9223372036854775808', min_i64},
	]!

	// Check that extracted int value matches its string.
	for v in ok {
		// println('Parsing ${v.str_value} should equals ${v.int_value}')
		assert strconv.atoi64(v.str_value)! == v.int_value
	}

	// Parsing of these values should fail !
	ko := [
		'-9223372036854775809', // i64 bits underflow by 1.
		'+9223372036854775808', // i64 bit overflow by 1.
		'+18446744073709551615', // Large Overflow but equal to u64 max.
		'-483647909912754123456789', // Large i64 underflow.
	]!

	for v in ko {
		if r := strconv.atoi64(v) {
			// These conversions should fail so force assertion !
			assert false, 'The string ${v} int extraction should not succeed or be considered as valid ${r}).'
		} else {
			// println('Parsing fails as it should for : "${v}')
			assert true
		}
	}
}

fn test_parse_int() {
	// symbols coverage
	assert strconv.parse_int('1234567890', 10, 32)! == 1234567890
	assert strconv.parse_int('19aAbBcCdDeEfF', 16, 64)! == 0x19aAbBcCdDeEfF
	// Different bases
	assert strconv.parse_int('16', 16, 0)! == 0x16
	assert strconv.parse_int('16', 8, 0)! == 0o16
	assert strconv.parse_int('11', 2, 0)! == 3
	// Bit size 0 is `int`: 64 bits wide on 64-bit targets, 32 bits wide on 32-bit ones.
	if sizeof(int) == 8 {
		assert strconv.parse_int('5000000000', 10, 0)! == 5000000000
		assert strconv.parse_int('-5000000000', 10, 0)! == -5000000000
		assert strconv.parse_uint('5000000000', 10, 0)! == 5000000000
		assert strconv.parse_int('9223372036854775807', 10, 0)! == max_i64
		assert strconv.parse_int('-9223372036854775808', 10, 0)! == min_i64
		assert strconv.parse_uint('18446744073709551615', 10, 0)! == max_u64
		// One past the limits: parse_int saturates as it does for an explicit bit size,
		// the checked variants report the overflow.
		assert strconv.parse_int('9223372036854775808', 10, 0)! == max_i64
		assert strconv.parse_int('-9223372036854775809', 10, 0)! == min_i64
		assert strconv.common_parse_int('9223372036854775808', 10, 0, true, true) or { 1 } == 1
		assert strconv.common_parse_int('-9223372036854775809', 10, 0, true, true) or { 1 } == 1
		assert strconv.parse_uint('18446744073709551616', 10, 0) or { 1 } == 1
	} else {
		assert strconv.parse_int('2147483647', 10, 0)! == max_i32
		assert strconv.parse_int('-2147483648', 10, 0)! == min_i32
		assert strconv.parse_uint('4294967295', 10, 0)! == max_u32
		assert strconv.parse_int('2147483648', 10, 0)! == max_i32
		assert strconv.parse_int('-2147483649', 10, 0)! == min_i32
		assert strconv.common_parse_int('2147483648', 10, 0, true, true) or { 1 } == 1
		assert strconv.common_parse_int('-2147483649', 10, 0, true, true) or { 1 } == 1
		assert strconv.parse_uint('4294967296', 10, 0) or { 1 } == 1
		assert strconv.parse_int('5000000000', 10, 0) or { 1 } == 1
		assert strconv.parse_uint('5000000000', 10, 0) or { 1 } == 1
	}
	// Different bit sizes
	assert strconv.parse_int('127', 10, 8)! == 127
	assert strconv.parse_int('128', 10, 8)! == 127
	assert strconv.parse_int('32767', 10, 16)! == 32767
	assert strconv.parse_int('32768', 10, 16)! == 32767
	assert strconv.parse_int('2147483647', 10, 32)! == 2147483647
	assert strconv.parse_int('2147483648', 10, 32)! == 2147483647
	assert strconv.parse_int('9223372036854775807', 10, 64)! == 9223372036854775807
	assert strconv.parse_int('9223372036854775808', 10, 64)! == 9223372036854775807
	assert strconv.parse_int('baobab', 36, 64)! == 683058467
	// Invalid bit sizes
	if x := strconv.parse_int('123', 10, -1) {
		println(x)
		assert false
	} else {
		assert true
	}
	if x := strconv.parse_int('123', 10, 65) {
		println(x)
		assert false
	} else {
		assert true
	}
}

fn test_common_parse_int_error_on_high_digit() {
	assert strconv.common_parse_int('9223372036854775808', 0, 64, false, true) or { 1 } == 1
	assert strconv.common_parse_int('-9223372036854775809', 0, 64, false, true) or { 1 } == 1
	assert strconv.common_parse_int('9223372036854775808', 0, 64, false, false) or { 1 } == max_i64
	assert strconv.common_parse_int('-9223372036854775809', 0, 64, false, false) or { 1 } == min_i64
}

const empty_input_bases = [0, 2, 10, 16]!
const empty_input_bit_sizes = [0, 8, 16, 32, 64]!

fn test_parse_int_empty_string() {
	for base in empty_input_bases {
		for bit_size in empty_input_bit_sizes {
			if value := strconv.parse_int('', base, bit_size) {
				assert false, 'parse_int("", ${base}, ${bit_size}) returned ${value} instead of an error'
			} else {
				assert err.msg().starts_with('common_parse_int: syntax error')
			}
			if value := ''.parse_int(base, bit_size) {
				assert false, '"".parse_int(${base}, ${bit_size}) returned ${value} instead of an error'
			}
		}
	}
	// Like common_parse_uint, an empty string is an error only when the caller asks for errors.
	assert strconv.common_parse_int('', 10, 64, false, false)! == 0
	assert strconv.common_parse_uint('', 10, 64, false, false)! == 0
	assert strconv.common_parse_int('', 10, 64, true, false) or { -1 } == -1
	assert strconv.common_parse_int('', 10, 64, false, true) or { -1 } == -1
	assert strconv.common_parse_int('', 10, 64, true, true) or { -1 } == -1
	// A sign without digits is rejected as well.
	assert strconv.parse_int('+', 10, 64) or { -1 } == -1
	assert strconv.parse_int('-', 10, 64) or { -1 } == -1
	// The builtin string conversions never fail, and keep returning 0.
	assert ''.int() == 0
	assert ''.i64() == 0
	assert ''.i8() == 0
	assert ''.i16() == 0
	assert ''.i32() == 0
}

fn test_common_parse_uint2() {
	mut result, mut error := strconv.common_parse_uint2('1', 10, 8)
	assert result == 1
	assert error == 0
	result, error = strconv.common_parse_uint2('123', 10, 8)
	assert result == 123
	assert error == 0
	result, error = strconv.common_parse_uint2('123', 10, 65)
	assert result == 0
	assert error == -2
	result, error = strconv.common_parse_uint2('123', 10, -1)
	assert result == 0
	assert error == -2
	result, error = strconv.common_parse_uint2('', 10, 8)
	assert result == 0
	assert error == 1
	result, error = strconv.common_parse_uint2('1a', 10, 8)
	assert result == 1
	assert error == 2
	result, error = strconv.common_parse_uint2('12a', 10, 8)
	assert result == 12
	assert error == 3
	result, error = strconv.common_parse_uint2('123a', 10, 8)
	assert result == 123
	assert error == 4
}

fn test_common_parse_uint2_fail() {
	mut ascii_characters := [' ', '!', '"', '#', '\$', '%', '&', "'", '(', ')', '*', '+', ',',
		'-', '.', '/', ':', ';', '<', '=', '>', '?', '@', '[', '\\', ']', '^', '_', '`', '{', '|',
		'}', '~']
	mut special_characters := [':', ';', '<', '=', '>', '?', '@', 'X', 'Y', 'Z', '[', '\\', ']',
		'^', '_', '`']

	num0, err0 := strconv.common_parse_uint2('1Ab', 16, 32)
	assert num0 == 427
	assert err0 == 0

	for ch in ascii_characters {
		// println("ch: [${ch}]")
		txt_str := '${ch[0]:c}12Ab'
		_, err := strconv.common_parse_uint2(txt_str, 16, 32)
		assert err != 0
	}

	for ch in special_characters {
		// println("ch: [${ch}]")
		txt_str := '${ch[0]:c}12Ab'
		_, err := strconv.common_parse_uint2(txt_str, 16, 32)
		assert err != 0
	}
}

fn test_common_parse_uint2_compatibility() {
	test_list := [
		StrInt{'1234', 1234},
		StrInt{'1_234', 1234},
		StrInt{'1_2_34', 1234},
		StrInt{'_12__34', 1},
		StrInt{'12__34', 1},
		StrInt{'_1234', 1},
		StrInt{'1234_', 1},
		StrInt{'0x1234', 4660},
		StrInt{'0x_1234', 4660},
		StrInt{'0x1_234', 4660},
		StrInt{'0x1_2_3_4', 4660},
		StrInt{'0_x1234', 1},
		StrInt{'0x1234_', 1},
		StrInt{'0o1234', 668},
		StrInt{'0o_1234', 668},
		StrInt{'0o1_234', 668},
		StrInt{'0o1_2_3_4', 668},
		StrInt{'0_o1234', 1},
		StrInt{'0o1234_', 1},
		StrInt{'0b111', 7},
		StrInt{'0b_111', 7},
		StrInt{'0b1_11', 7},
		StrInt{'0b1_1_1', 7},
		StrInt{'0_b111', 1},
		StrInt{'0b111_', 1},
		StrInt{'0xa', 10},
		StrInt{'0xA', 10},
		StrInt{'0xf', 15},
		StrInt{'0xf', 15},
		StrInt{'0_xf', 1},
		StrInt{'0x_0_0_f_', 1},
		StrInt{'0x_0_0__f', 1},
		StrInt{'0x_0_0_f', 15},
	]!

	for tst in test_list {
		value := strconv.common_parse_uint(tst.str_value, 0, 32, true, true) or { 1 }
		assert value == u64(tst.int_value), tst.str_value
	}
}

struct ExplicitBaseSeparator { // test struct
	input string // digits of `base` with underscores between them
	base  int
	value u64 // of the same digits without the underscores
}

const separator_bit_sizes = [0, 64]!

// The table above only uses base 0. With an explicit base, parse_int and
// parse_uint treat an underscore as any other character that is not a digit.
fn test_parse_explicit_base_rejects_underscores() {
	cases := [
		ExplicitBaseSeparator{'1_000', 10, 1000},
		ExplicitBaseSeparator{'1_000_000', 10, 1000000},
		ExplicitBaseSeparator{'0_10', 10, 10},
		ExplicitBaseSeparator{'ff_ff', 16, 0xffff},
		ExplicitBaseSeparator{'FF_FF', 16, 0xffff},
		ExplicitBaseSeparator{'7_7', 8, 0o77},
		ExplicitBaseSeparator{'1_0', 2, 2},
		ExplicitBaseSeparator{'z_z', 36, 1295},
	]!
	for c in cases {
		for bit_size in separator_bit_sizes {
			if value := strconv.parse_uint(c.input, c.base, bit_size) {
				assert false, 'parse_uint("${c.input}", ${c.base}, ${bit_size}) returned ${value}'
			} else {
				assert err.msg().contains('syntax error'), err.msg()
			}
			for signed in [c.input, '+' + c.input, '-' + c.input]! {
				if value := strconv.parse_int(signed, c.base, bit_size) {
					assert false, 'parse_int("${signed}", ${c.base}, ${bit_size}) returned ${value}'
				} else {
					assert err.msg().contains('syntax error'), err.msg()
				}
			}
		}
		// The `string` methods expose the same functions.
		if value := c.input.parse_uint(c.base, 64) {
			assert false, '"${c.input}".parse_uint(${c.base}, 64) returned ${value}'
		}
		if value := c.input.parse_int(c.base, 64) {
			assert false, '"${c.input}".parse_int(${c.base}, 64) returned ${value}'
		}
		// The digits themselves are valid in that base.
		digits := c.input.replace('_', '')
		assert strconv.parse_uint(digits, c.base, 0)! == c.value
		assert strconv.parse_int(digits, c.base, 0)! == i64(c.value)
		assert strconv.parse_int('-' + digits, c.base, 64)! == -i64(c.value)
	}
	// Base 0 keeps the separators, with and without a base prefix.
	for input, expected in {
		'1_000':       u64(1000)
		'0x1_0':       16
		'0xFF_FF':     0xffff
		'0b1010_1010': 0b10101010
		'0o7_7':       0o77
	} {
		for bit_size in separator_bit_sizes {
			assert strconv.parse_uint(input, 0, bit_size)! == expected
			assert strconv.parse_int(input, 0, bit_size)! == i64(expected)
			assert strconv.parse_int('-' + input, 0, bit_size)! == -i64(expected)
		}
	}
	// `string.int()` and its siblings read `1_000` in base 10 through the
	// common_parse_* functions, which accept the separators in every base.
	value, code := strconv.common_parse_uint2('1_000', 10, 64)
	assert value == 1000
	assert code == 0
	assert strconv.common_parse_uint('ff_ff', 16, 64, true, true)! == 0xffff
	assert strconv.common_parse_int('-1_000', 10, 64, false, false)! == -1000
	assert '1_000'.int() == 1000
	assert '-1_000'.i64() == -1000
	assert '1_000'.u64() == 1000
}

const invalid_octal_inputs = ['08', '09', '099', '0_8', '0_', '0__7']!

fn test_parse_base_zero_implicit_octal() {
	for input, expected in {
		'0':    u64(0)
		'00':   0
		'07':   7
		'010':  8
		'0777': 511
		'0644': 420
		'0_10': 8
		'07_7': 63
	} {
		assert strconv.parse_uint(input, 0, 64)! == expected
		assert strconv.parse_int(input, 0, 64)! == i64(expected)
		assert strconv.parse_int('+' + input, 0, 64)! == i64(expected)
		assert strconv.parse_int('-' + input, 0, 64)! == -i64(expected)
	}
	for input in invalid_octal_inputs {
		if value := strconv.parse_uint(input, 0, 64) {
			assert false, '${input} parsed as ${value}'
		}
		if value := strconv.parse_int(input, 0, 64) {
			assert false, '${input} parsed as ${value}'
		}
	}
	assert strconv.parse_int('0777', 10, 64)! == 777
	assert strconv.parse_uint('08', 10, 64)! == 8
	assert strconv.parse_int('0o777', 0, 64)! == 511
	assert strconv.parse_uint('0b101', 0, 64)! == 5
	assert strconv.parse_int('0x10', 0, 64)! == 16
}

const prefixes_without_digits = ['0b', '0B', '0o', '0O', '0x', '0X', '0b_', '0B_', '0o_', '0O_',
	'0x_', '0X_']!
const invalid_bit_sizes = [-1, 65]!
const prefixed_zero_inputs = ['0b_0', '0B_0', '0o_0', '0O_0', '0x_0', '0X_0']!

fn test_parse_base_zero_prefix_requires_digits() {
	for input in prefixes_without_digits {
		value, code := strconv.common_parse_uint2(input, 0, 64)
		assert value == 0
		assert code > 0
		if parsed := strconv.parse_uint(input, 0, 64) {
			assert false, '${input} parsed as ${parsed}'
		}
		for signed in [input, '+' + input, '-' + input]! {
			if parsed := strconv.parse_int(signed, 0, 64) {
				assert false, '${signed} parsed as ${parsed}'
			}
		}
		for bits in invalid_bit_sizes {
			_, bit_code := strconv.common_parse_uint2(input, 0, bits)
			assert bit_code == -2
		}
	}
	for input in prefixed_zero_inputs {
		assert strconv.parse_uint(input, 0, 64)! == 0
		assert strconv.parse_int(input, 0, 64)! == 0
	}
}

fn test_byte_to_lower_folds_ascii_letters() {
	assert strconv.byte_to_lower(`A`) == `a`
	assert strconv.byte_to_lower(`Z`) == `z`
	assert strconv.byte_to_lower(`M`) == `m`
}

fn test_byte_to_lower_leaves_already_lower_bytes_untouched() {
	assert strconv.byte_to_lower(`a`) == `a`
	assert strconv.byte_to_lower(`z`) == `z`
}

fn test_byte_to_lower_leaves_digits_untouched() {
	assert strconv.byte_to_lower(`0`) == `0`
	assert strconv.byte_to_lower(`9`) == `9`
}
