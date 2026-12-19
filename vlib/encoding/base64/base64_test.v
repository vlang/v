import encoding.base64

struct TestPair {
	decoded string
	encoded string
}

const pairs = [
	// RFC 3548 examples
	TestPair{'\x14\xfb\x9c\x03\xd9\x7e', 'FPucA9l+'},
	TestPair{'\x14\xfb\x9c\x03\xd9', 'FPucA9k='},
	TestPair{'\x14\xfb\x9c\x03', 'FPucAw=='},
	// RFC 4648 examples
	TestPair{'', ''},
	TestPair{'f', 'Zg=='},
	TestPair{'fo', 'Zm8='},
	TestPair{'foo', 'Zm9v'},
	TestPair{'foob', 'Zm9vYg=='},
	TestPair{'fooba', 'Zm9vYmE='},
	TestPair{'foobar', 'Zm9vYmFy'},
	// Wikipedia examples
	TestPair{'sure.', 'c3VyZS4='},
	TestPair{'sure', 'c3VyZQ=='},
	TestPair{'sur', 'c3Vy'},
	TestPair{'su', 'c3U='},
	TestPair{'leasure.', 'bGVhc3VyZS4='},
	TestPair{'easure.', 'ZWFzdXJlLg=='},
	TestPair{'asure.', 'YXN1cmUu'},
	TestPair{'sure.', 'c3VyZS4='},
]!

const man_pair = TestPair{'Man is distinguished, not only by his reason, but by this singular passion from other animals, which is a lust of the mind, that by a perseverance of delight in the continued and indefatigable generation of knowledge, exceeds the short vehemence of any carnal pleasure.', 'TWFuIGlzIGRpc3Rpbmd1aXNoZWQsIG5vdCBvbmx5IGJ5IGhpcyByZWFzb24sIGJ1dCBieSB0aGlzIHNpbmd1bGFyIHBhc3Npb24gZnJvbSBvdGhlciBhbmltYWxzLCB3aGljaCBpcyBhIGx1c3Qgb2YgdGhlIG1pbmQsIHRoYXQgYnkgYSBwZXJzZXZlcmFuY2Ugb2YgZGVsaWdodCBpbiB0aGUgY29udGludWVkIGFuZCBpbmRlZmF0aWdhYmxlIGdlbmVyYXRpb24gb2Yga25vd2xlZGdlLCBleGNlZWRzIHRoZSBzaG9ydCB2ZWhlbWVuY2Ugb2YgYW55IGNhcm5hbCBwbGVhc3VyZS4='}

fn decoded_bytes_match(got []u8, expected string) bool {
	if got.len != expected.len {
		return false
	}
	if got.len == 0 {
		return true
	}
	// The nonempty buffers have the same length, so the comparison stays within both.
	return unsafe { vmemcmp(got.data, expected.str, got.len) == 0 }
}

fn test_decode() {
	assert decoded_bytes_match(base64.decode(man_pair.encoded), man_pair.decoded)

	// Test for incorrect padding.
	assert base64.decode('aGk').len == 0
	assert decoded_bytes_match(base64.decode('aGk='), 'hi')
	assert base64.decode('aGk==').len == 0

	for i, p in pairs {
		got := base64.decode(p.encoded)
		if !decoded_bytes_match(got, p.decoded) {
			eprintln('pairs[${i}]: expected = ${p.decoded}, got = ${got}')
			assert false
		}
	}
}

fn test_decode_str() {
	assert base64.decode_str(man_pair.encoded) == man_pair.decoded

	// Test for incorrect padding.
	assert base64.decode_str('aGk') == ''
	assert base64.decode_str('aGk=') == 'hi'
	assert base64.decode_str('aGk==') == ''

	for i, p in pairs {
		got := base64.decode_str(p.encoded)
		if got != p.decoded {
			eprintln('pairs[${i}]: expected = ${p.decoded}, got = ${got}')
			assert false
		}
	}
}

fn test_encode() {
	assert base64.encode(man_pair.decoded.bytes()) == man_pair.encoded

	for i, p in pairs {
		got := base64.encode(p.decoded.bytes())
		if got != p.encoded {
			eprintln('pairs[${i}]: expected = ${p.encoded}, got = ${got}')
			assert false
		}
	}
}

fn test_encode_str() {
	assert base64.encode_str(man_pair.decoded) == man_pair.encoded

	for i, p in pairs {
		got := base64.encode_str(p.decoded)
		if got != p.encoded {
			eprintln('pairs[${i}]: expected = ${p.encoded}, got = ${got}')
			assert false
		}
	}
}

fn test_url_encode() {
	test := base64.url_encode('Hello Base64Url encoding!'.bytes())
	assert test == 'SGVsbG8gQmFzZTY0VXJsIGVuY29kaW5nIQ'
}

fn test_url_encode_str() {
	test := base64.url_encode_str('Hello Base64Url encoding!')
	assert test == 'SGVsbG8gQmFzZTY0VXJsIGVuY29kaW5nIQ'
}

fn test_url_decode() {
	test := base64.url_decode('SGVsbG8gQmFzZTY0VXJsIGVuY29kaW5nIQ')
	assert decoded_bytes_match(test, 'Hello Base64Url encoding!')
}

fn test_url_decode_str() {
	test := base64.url_decode_str('SGVsbG8gQmFzZTY0VXJsIGVuY29kaW5nIQ')
	assert test == 'Hello Base64Url encoding!'
}

const embedded_nul_data = [u8(`A`), 0, `C`]!

// The byte APIs only read this view of the static fixture.
const embedded_nul_bytes = unsafe { (&embedded_nul_data[0]).vbytes(embedded_nul_data.len) }

fn test_encode_null_u8() {
	assert base64.encode(embedded_nul_bytes) == 'QQBD'
}

fn test_encode_null_byte_str() {
	assert base64.encode_str('A\x00C') == 'QQBD'
}

fn test_decode_null_u8() {
	assert base64.decode('QQBD') == embedded_nul_bytes
}

fn test_decode_null_byte_str() {
	assert base64.decode_str('QQBD') == 'A\x00C'
}

fn test_decode_in_buffer_bytes() {
	rfc4648_pairs := [
		TestPair{'foob', 'Zm9vYg=='},
		TestPair{'fooba', 'Zm9vYmE='},
		TestPair{'foobar', 'Zm9vYmFy'},
	]
	out_buf := []u8{len: 8}

	for p in rfc4648_pairs {
		n := base64.decode_in_buffer_bytes(p.encoded.bytes(), out_buf.data)
		assert decoded_bytes_match(out_buf[..n], p.decoded)
	}
}

// test_junk_characters_do_not_decode_as_alphabet_digits guards the `index`
// table: the `,` entry used to behave exactly like `/` (digit 63) and `.`
// exactly like `+` (digit 62), in no RFC 4648 alphabet. All bytes outside the
// alphabets now follow the same lenient path (digit 0), while the URL
// alphabet characters keep their meaning.
fn test_junk_characters_do_not_decode_as_alphabet_digits() ! {
	space := base64.decode_str('AAA ')
	comma := base64.decode_str('AAA,')
	dot := base64.decode_str('AAA.')
	slash := base64.decode_str('AAA/')
	plus := base64.decode_str('AAA+')
	assert comma == space
	assert dot == space
	assert comma != slash
	assert dot != plus
	// URL alphabet characters are unchanged:
	assert base64.decode_str('AAA-') == plus
	assert base64.decode_str('AAA_') == slash
}

fn test_decode_strict_accepts_canonical_base64() {
	for p in pairs {
		assert decoded_bytes_match(base64.decode_strict(p.encoded)!, p.decoded)
	}
	input := []u8{len: 63, init: u8(index * 37 + 11)}
	for n in 0 .. input.len + 1 {
		data := input[..n]
		assert base64.decode_strict(base64.encode(data))! == data
	}
}

struct InvalidInput {
	input  string
	offset int
}

fn test_decode_strict_reports_the_offset_of_invalid_input() {
	for invalid in [
		InvalidInput{'!!!!', 0},
		InvalidInput{'QUJ', 3},
		InvalidInput{'QUJDR', 5},
		InvalidInput{'Zm9v\n', 4},
		InvalidInput{'Zm9 ', 3},
		InvalidInput{'Zm9v\r\nZm9v', 4},
		InvalidInput{'ab-_', 2},
		InvalidInput{'QQ=A', 3},
		InvalidInput{'=QQQ', 0},
		InvalidInput{'====', 0},
		InvalidInput{'Q===', 1},
		InvalidInput{'Zm9vYmFy===', 8},
		InvalidInput{'QQQ==', 4},
		InvalidInput{'QQ=', 3},
		InvalidInput{'Zh==', 1},
		InvalidInput{'Zm9=', 2},
		InvalidInput{'Zm\xc3\xa9', 2},
		InvalidInput{'Zh==A', 1},
		InvalidInput{'Zh=A', 1},
	]! {
		input, offset := invalid.input, invalid.offset
		if decoded := base64.decode_strict(input) {
			assert false, '`${input}` decoded as ${decoded}'
		} else {
			if err is base64.CorruptInputError {
				assert err.offset == offset, '`${input}`'
				assert err.msg() == 'base64: invalid input at byte ${offset}'
			} else {
				assert false, '`${input}`: ${err}'
			}
		}
	}
}

fn test_decode_strict_rejects_what_decode_accepts_silently() {
	assert decoded_bytes_match(base64.decode('!!!!'), '\x00\x00\x00')
	assert decoded_bytes_match(base64.decode('Zh=='), 'f')
	assert base64.decode_strict('!!!!') or { []u8{} } == []u8{}
	assert base64.decode_strict('Zh==') or { []u8{} } == []u8{}
}

fn test_decode_strict_accepts_a_padded_group_only_if_it_is_canonical() {
	alphabet := 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/'
	mut one_byte_group := [u8(`Q`), 0, `=`, `=`, 0]!
	mut two_byte_group := [u8(`Q`), `Q`, 0, `=`, 0]!
	for digit, c in alphabet {
		one_byte_group[1] = c
		two_byte_group[2] = c
		// View the NUL-terminated buffers for the duration of each check.
		one_byte := unsafe { tos(&one_byte_group[0], one_byte_group.len - 1) }
		two_bytes := unsafe { tos(&two_byte_group[0], two_byte_group.len - 1) }
		// One decoded byte leaves four unused bits; two bytes leave two.
		assert_strict_padded_group(one_byte, digit % 16 == 0)
		assert_strict_padded_group(two_bytes, digit % 4 == 0)
	}
}

fn assert_strict_padded_group(group string, canonical bool) {
	if _ := base64.decode_strict(group) {
		assert canonical, group
	} else {
		assert !canonical, group
	}
}

fn test_long_encoding() {
	repeats := 1000
	input_size := 3000

	s_original := []u8{len: input_size, init: `a`}
	s_encoded := base64.encode(s_original)
	s_decoded := base64.decode(s_encoded)

	assert s_encoded.len > s_original.len
	assert s_original == s_decoded

	ebuffer := unsafe { malloc(s_encoded.len) }
	dbuffer := unsafe { malloc(s_decoded.len) }
	defer {
		unsafe { free(ebuffer) }
		unsafe { free(dbuffer) }
	}

	encoded_size := base64.encode_in_buffer(s_original, ebuffer)
	assert input_size * 4 / 3 == encoded_size
	assert encoded_size == s_encoded.len
	// Read the output in place after checking its reported length against its allocation.
	encoded_in_buf := unsafe { ebuffer.vbytes(encoded_size) }
	assert encoded_in_buf[0] == `Y`
	assert encoded_in_buf[1] == `W`
	assert encoded_in_buf[2] == `F`
	assert encoded_in_buf[3] == `h`

	assert encoded_in_buf[encoded_size - 4] == `Y`
	assert encoded_in_buf[encoded_size - 3] == `W`
	assert encoded_in_buf[encoded_size - 2] == `F`
	assert encoded_in_buf[encoded_size - 1] == `h`

	// The expected string backs a read-only byte view for the comparison.
	assert encoded_in_buf == unsafe { s_encoded.str.vbytes(s_encoded.len) }

	decoded_size := base64.decode_in_buffer(s_encoded, dbuffer)
	assert decoded_size == input_size
	// The earlier round-trip assertion established that dbuffer holds input_size bytes.
	decoded_in_buf := unsafe { dbuffer.vbytes(decoded_size) }
	assert decoded_in_buf == s_original

	mut s := 0
	for _ in 0 .. repeats {
		resultsize := base64.encode_in_buffer(s_original, ebuffer)
		s += resultsize
		assert resultsize == s_encoded.len
	}

	for _ in 0 .. repeats {
		resultsize := base64.decode_in_buffer(s_encoded, dbuffer)
		s += resultsize
		assert resultsize == s_decoded.len
	}

	println('Final s: ${s}')
	//	assert s == 39147008
}
