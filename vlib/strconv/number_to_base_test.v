import strconv

fn test_format_int() {
	assert strconv.format_int(0, 2) == '0'
	assert strconv.format_int(0, 10) == '0'
	assert strconv.format_int(0, 16) == '0'
	assert strconv.format_int(0, 36) == '0'
	assert strconv.format_int(1, 2) == '1'
	assert strconv.format_int(1, 10) == '1'
	assert strconv.format_int(1, 16) == '1'
	assert strconv.format_int(1, 36) == '1'
	assert strconv.format_int(-1, 2) == '-1'
	assert strconv.format_int(-1, 10) == '-1'
	assert strconv.format_int(-1, 16) == '-1'
	assert strconv.format_int(-1, 36) == '-1'
	assert strconv.format_int(255, 2) == '11111111'
	assert strconv.format_int(255, 8) == '377'
	assert strconv.format_int(255, 10) == '255'
	assert strconv.format_int(255, 16) == 'ff'
	assert strconv.format_int(-255, 2) == '-11111111'
	assert strconv.format_int(-255, 8) == '-377'
	assert strconv.format_int(-255, 10) == '-255'
	assert strconv.format_int(-255, 16) == '-ff'
	for i in -256 .. 256 {
		assert strconv.format_int(i, 10) == i.str()
	}
}

fn test_format_uint() {
	assert strconv.format_uint(0, 2) == '0'
	assert strconv.format_int(255, 2) == '11111111'
	assert strconv.format_int(255, 8) == '377'
	assert strconv.format_int(255, 10) == '255'
	assert strconv.format_int(255, 16) == 'ff'
	assert strconv.format_uint(18446744073709551615, 2) == '1111111111111111111111111111111111111111111111111111111111111111'
	assert strconv.format_uint(18446744073709551615, 16) == 'ffffffffffffffff'
	assert strconv.format_uint(683058467, 36) == 'baobab'
}

const radix_boundaries = [min_i64, min_i64 + 1, max_i64]!

fn test_format_int_min_i64() {
	assert strconv.format_int(min_i64, 2) == '-1000000000000000000000000000000000000000000000000000000000000000'
	assert strconv.format_int(min_i64, 8) == '-1000000000000000000000'
	assert strconv.format_int(min_i64, 10) == '-9223372036854775808'
	assert strconv.format_int(min_i64, 16) == '-8000000000000000'
	assert strconv.format_int(min_i64, 36) == '-1y2p0ij32e8e8'
	for radix in 2 .. 37 {
		for value in radix_boundaries {
			assert strconv.parse_int(strconv.format_int(value, radix), radix, 64)! == value
		}
	}
}

fn dec_to_string(n i64) string {
	mut buf := []u8{len: 21, init: `x`}
	written := strconv.write_dec(n, mut buf)
	assert written >= 0
	return buf[..written].bytestr()
}

fn dec_u_to_string(n u64) string {
	mut buf := []u8{len: 20, init: `x`}
	written := strconv.write_dec_u(n, mut buf)
	assert written >= 0
	return buf[..written].bytestr()
}

fn test_write_dec_signed_values() {
	assert dec_to_string(0) == '0'
	assert dec_to_string(1) == '1'
	assert dec_to_string(-1) == '-1'
	assert dec_to_string(1001) == '1001'
	assert dec_to_string(-1001) == '-1001'
	assert dec_to_string(1234567890) == '1234567890'
	assert dec_to_string(-1234567890) == '-1234567890'
	assert dec_to_string(max_i64) == '9223372036854775807'
	assert dec_to_string(-9223372036854775807) == '-9223372036854775807'
	assert dec_to_string(min_i64) == '-9223372036854775808'
	assert dec_to_string('-9223372036854775808'.i64()) == '-9223372036854775808'
}

fn test_write_dec_unsigned_values() {
	assert dec_u_to_string(0) == '0'
	assert dec_u_to_string(1) == '1'
	assert dec_u_to_string(1001) == '1001'
	assert dec_u_to_string(1234567890) == '1234567890'
	assert dec_u_to_string(u64(max_i64)) == '9223372036854775807'
	assert dec_u_to_string(u64(max_i64) + 1) == '9223372036854775808'
	assert dec_u_to_string(max_u64) == '18446744073709551615'
}

fn test_write_dec_returns_count_and_preserves_tail() {
	mut buf := []u8{len: 8, init: `x`}
	assert strconv.write_dec(42, mut buf) == 2
	assert buf.bytestr() == '42xxxxxx'

	buf = []u8{len: 8, init: `x`}
	assert strconv.write_dec(-42, mut buf) == 3
	assert buf.bytestr() == '-42xxxxx'

	buf = []u8{len: 8, init: `x`}
	assert strconv.write_dec_u(42, mut buf) == 2
	assert buf.bytestr() == '42xxxxxx'
}

fn test_write_dec_returns_minus_one_for_small_buffer() {
	mut buf := []u8{len: 2, init: `x`}
	assert strconv.write_dec(123, mut buf) == -1
	assert buf.bytestr() == 'xx'
	assert strconv.write_dec(-12, mut buf) == -1
	assert buf.bytestr() == 'xx'
	assert strconv.write_dec_u(123, mut buf) == -1
	assert buf.bytestr() == 'xx'

	assert strconv.write_dec(-1, mut buf) == 2
	assert buf.bytestr() == '-1'
	assert strconv.write_dec_u(99, mut buf) == 2
	assert buf.bytestr() == '99'
}
