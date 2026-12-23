module hex

fn assert_decoded_bytes(input string, expected string) {
	decoded := decode(input) or { panic('decode `${input}`: ${err}') }
	assert decoded.len == expected.len, input
	// All callers supply nonempty fixtures, and the lengths are equal.
	assert unsafe { vmemcmp(decoded.data, expected.str, expected.len) == 0 }, input
}

fn test_decode() {
	assert decode('')! == []
	assert_decoded_bytes('0', '\x00')
	assert_decoded_bytes('f', '\x0f')
	assert_decoded_bytes('0f', '\x0f')
	assert_decoded_bytes('ff', '\xff')
	assert_decoded_bytes('123', '\x01\x23')
	assert_decoded_bytes('1234', '\x12\x34')
	assert_decoded_bytes('12345', '\x01\x23\x45')
	assert_decoded_bytes('0123456789abcdef', '\x01\x23\x45\x67\x89\xab\xcd\xef')
	assert_decoded_bytes('123456789ABCDEF', '\x01\x23\x45\x67\x89\xab\xcd\xef')
}

fn test_decode_fails() ! {
	if x := decode('foo') {
		return error('expected decode to fail, got ${x}')
	}
	if x := decode('g') {
		return error('expected decode to fail, got ${x}')
	}
	if x := decode('000000000g') {
		return error('expected decode to fail, got ${x}')
	}
	if x := decode('_') {
		return error('expected decode to fail, got ${x}')
	}
	if x := decode('!') {
		return error('expected decode to fail, got ${x}')
	}
}

fn test_encode() {
	assert encode(decode('')!) == ''
	assert encode(decode('0')!) == '00'
	assert encode(decode('f')!) == '0f'
	assert encode(decode('0f')!) == '0f'
	assert encode(decode('ff')!) == 'ff'
	assert encode(decode('123')!) == '0123'
	assert encode(decode('1234')!) == '1234'
	assert encode(decode('12345')!) == '012345'
	assert encode(decode('abcdef')!) == 'abcdef'
	assert encode(decode('ABCDEF')!) == 'abcdef'
}

const encode_params_data = [u8(0xab), 0xcd]!

fn test_encode_params() {
	// encode only reads its input, so the four calls can share the static fixture.
	data := unsafe { (&encode_params_data[0]).vbytes(encode_params_data.len) }
	assert encode(data, uppercase: true) == 'ABCD'
	assert encode(data, with_prefix: '0x') == '0xabcd'
	assert encode(data, uppercase: true, with_prefix: '0X') == '0XABCD'
	assert encode(data, with_prefix: 'hex:') == 'hex:abcd'
}

fn test_encode_empty_with_prefix() {
	assert encode([]u8{}) == ''
	assert encode([]u8{}, with_prefix: '0x') == '0x'
	assert encode([]u8{}, uppercase: true, with_prefix: '0X') == '0X'
	assert encode([]u8{}, with_prefix: 'hex:') == 'hex:'
	assert encode([]u8{}, with_prefix: '字:') == '字:'
	assert decode(encode([]u8{}, with_prefix: '0x'))! == []u8{}
}

fn test_decode_0x() {
	assert decode('0x') or { []u8{} } == []u8{}
	assert_decoded_bytes('0x0', '\x00')
	assert_decoded_bytes('0X1234', '\x12\x34')
	assert_decoded_bytes('0x12345', '\x01\x23\x45')
	assert_decoded_bytes('0x0123456789abcdef', '\x01\x23\x45\x67\x89\xab\xcd\xef')
	assert_decoded_bytes('0X123456789ABCDEF', '\x01\x23\x45\x67\x89\xab\xcd\xef')
}

fn test_decode_error_indexes() {
	assert_decode_error('g', 'invalid hex char g at index 0')
	assert_decode_error('0xg', 'invalid hex char g at index 2')
}

fn assert_decode_error(input string, expected string) {
	decode(input) or {
		assert err.msg() == expected
		return
	}
	assert false
}

const hello_data = [u8(`H`), `e`, `l`, `l`, `o`]!
const multiline_data = [17]u8{init: u8(index)}
const full_row_data = [16]u8{init: u8(index)}

// hexdump only reads these byte views of the fixed fixtures.
const hello_bytes = unsafe { (&hello_data[0]).vbytes(hello_data.len) }
const multiline_bytes = unsafe { (&multiline_data[0]).vbytes(multiline_data.len) }
const full_row_bytes = unsafe { (&full_row_data[0]).vbytes(full_row_data.len) }

fn test_hexdump() {
	d := hexdump(hello_bytes)
	assert d.starts_with('00000000')
	assert d.contains('48 65 6c 6c 6f')
	assert d.contains('|Hello|')
	assert d.ends_with('\n')
}

fn test_hexdump_empty() {
	assert hexdump([]u8{}) == ''
}

fn test_hexdump_multiline() {
	d := hexdump(multiline_bytes)
	assert d.starts_with('00000000')
	assert d.contains('00000010')
}

fn test_hexdump_exact_partial_row() {
	// Exact Go Dump-compatible output for a 5-byte partial row:
	// full-width 49-char hex field (incl. the extra gap after byte 8),
	// space-padded, then the ASCII column.
	assert hexdump(hello_bytes) == '00000000  48 65 6c 6c 6f                                    |Hello|\n'
}

fn test_hexdump_exact_full_row() {
	// A complete 16-byte row is 79 bytes and carries the double-space
	// separator after the 8th byte.
	d := hexdump(full_row_bytes)
	assert d == '00000000  00 01 02 03 04 05 06 07  08 09 0a 0b 0c 0d 0e 0f  |................|\n'
	assert d.len == 79
}
