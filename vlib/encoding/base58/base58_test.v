module base58

const custom_alphabet = new_alphabet('abcdefghij\$lmnopqrstuvwxyz0123456789_ABCDEFGHIJLMNOPQRSTUV') or { panic(err) }

fn test_encode_int() {
	a := 0x24 // should be 'd' in base58
	assert encode_int(a)! == 'd'
}

fn test_encode_int_zero_round_trips() {
	assert encode_int(0)! == '1'
	assert encode_int(0)! == btc_alphabet.encode[0].ascii_str()
	assert decode_int('1')! == 0
	assert encode_int_walpha(0, custom_alphabet)! == custom_alphabet.encode[0].ascii_str()
	assert decode_int_walpha(custom_alphabet.encode[0].ascii_str(), custom_alphabet)! == 0
}

fn test_encode_int_walpha() {
	a := 0x24 // should be '_' in base58 with our custom alphabet
	assert encode_int_walpha(a, custom_alphabet)! == '_'
}

fn test_decode_int() {
	a := 'd'
	assert decode_int(a)! == 0x24
}

fn test_decode_int_walpha() {
	a := '_'
	assert decode_int_walpha(a, custom_alphabet)! == 0x24
}

fn test_encode_string() {
	// should be 'TtaR6twpTGu8VpY' in base58 and '0P7yfPSL0pQh2L5' with our custom alphabet
	a := 'lorem ipsum'
	assert encode(a) == 'TtaR6twpTGu8VpY'

	aa := '0JHRktAz1yEtdGl6RnO'
	assert encode(aa) == '9qkYDxBXPdc6nW825HkNx7oFMY'

	assert encode_walpha(a, custom_alphabet) == '0P7yfPSL0pQh2L5'
}

fn test_decode_string() {
	a := 'TtaR6twpTGu8VpY'
	assert decode(a)! == 'lorem ipsum'

	b := '0P7yfPSL0pQh2L5'
	assert decode_walpha(b, custom_alphabet)! == 'lorem ipsum'
}

fn test_fails() ! {
	a := -238
	if z := encode_int(a) {
		return error(@MOD + '.' + @FN + ': expected encode_int to fail, got ${z}')
	} else {
		assert err.msg() == 'base58.encode_int_walpha: input must not be negative'
	}

	c := '!'
	if z := decode_int(c) {
		return error(@MOD + '.' + @FN + ': expected decode_int to fail, got ${z}')
	}
	if z := decode(c) {
		return error(@MOD + '.' + @FN + ': expected decode to fail, got ${z}')
	}

	// repeating character
	if abc := new_alphabet('aaaaafghij\$lmnopqrstuvwxyz0123456789_ABCDEFGHIJLMNOPQRSTUV') {
		return error(@MOD + '.' + @FN + ': expected new_alphabet to fail, got ${abc}')
	}
	// more than 58 characters long
	if abc := new_alphabet('abcdefghij\$lmnopqrstuvwxyz0123456789_ABCDEFGHIJLMNOPQRSTUVWXYZ') {
		return error(@MOD + '.' + @FN + ': expected new_alphabet to fail, got ${abc}')
	}
}

fn test_decode_rejects_non_ascii_input() {
	// a byte above 127 is just a malformed digit, so it errors like one
	input := [u8(`a`), `b`, 0xff]
	if z := decode_bytes(input) {
		assert false, 'decode_bytes accepted a non-ASCII digit: ${z}'
	} else {
		assert err.msg().contains('invalid base58 digit (255)')
	}
	if z := decode_walpha_bytes(input, btc_alphabet) {
		assert false, 'decode_walpha_bytes accepted a non-ASCII digit: ${z}'
	} else {
		assert err.msg().contains('invalid base58 digit (255)')
	}
	if z := decode_walpha(input.bytestr(), btc_alphabet) {
		assert false, 'decode_walpha accepted a non-ASCII digit: ${z}'
	} else {
		assert err.msg().contains('invalid base58 digit (255)')
	}
}

fn test_alphabet_rejects_non_ascii_bytes() {
	mut input := btc_alphabet.str().bytes()
	input[0] = 0x80
	if alphabet := new_alphabet(input.bytestr()) {
		assert false, 'accepted non-ASCII alphabet: ${alphabet}'
	} else {
		assert err.msg() == 'base58.new_alphabet: alphabet must contain only ASCII characters'
	}
}

fn test_decode_int_exact_and_overflow() ! {
	assert decode_int('4GmR58')! == 2147483647
	max_encoded := if sizeof(int) == 8 { 'NQm6nKp8qFC' } else { '4GmR58' }
	overflow_encoded := if sizeof(int) == 8 { 'NQm6nKp8qFD' } else { '4GmR59' }
	assert decode_int(max_encoded)! == max_int
	assert decode_int('111' + max_encoded)! == max_int
	if v := decode_int(overflow_encoded) {
		assert false, 'overflowing input decoded as ${v}'
	} else {
		assert err.msg().contains('does not fit in an int')
	}
	if sizeof(int) == 8 {
		// Integer accumulation remains exact above the precision limit of f64.
		assert i64(decode_int('zzzzzzzzzz')!) == i64(430804206899405823)
	}
	assert decode_int('z')! == 57
	assert decode_int('zz')! == 57 * 58 + 57
	assert decode_int('2')! == 1
	for alphabet in [btc_alphabet, flickr_alphabet, ripple_alphabet] {
		encoded := encode_int_walpha(max_int, alphabet)!
		assert decode_int_walpha(encoded, alphabet)! == max_int
	}
}

fn test_alphabet_str_returns_the_encode_table() {
	assert btc_alphabet.str() == '123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz'
	assert flickr_alphabet.str() == '123456789abcdefghijkmnopqrstuvwxyzABCDEFGHJKLMNPQRSTUVWXYZ'
	assert ripple_alphabet.str() == 'rpshnaf39wBUDNEGHJKLM4PQRST7VWXYZ2bcdeCg65jkm8oFqi1tuvAxyz'
	for _, a in alphabets {
		assert a.str().len == 58
	}
}

fn test_alphabet_decode_maps_every_byte_back_to_its_index() {
	for _, a in alphabets {
		for i, b in a.encode {
			assert a.decode[b] == i8(i), '${a.str()} at ${int(b)}'
		}
	}
}

// The Bitcoin alphabet deliberately leaves out the four characters that are
// hardest to tell apart in a font, and the decode table is what enforces that.
fn test_btc_alphabet_omits_the_visually_ambiguous_characters() {
	assert btc_alphabet.decode[`1`] == 0
	assert btc_alphabet.decode[`z`] == 57
	assert btc_alphabet.decode[`0`] == -1
	assert btc_alphabet.decode[`O`] == -1
	assert btc_alphabet.decode[`I`] == -1
	assert btc_alphabet.decode[`l`] == -1
}

fn test_alphabets_map_names_each_builtin_alphabet() {
	assert alphabets.len == 3
	assert alphabets['btc'].encode == btc_alphabet.encode
	assert alphabets['flickr'].encode == flickr_alphabet.encode
	assert alphabets['ripple'].encode == ripple_alphabet.encode
}

const invalid_alphabet_lengths = [57, 59]!

fn test_new_alphabet_rejects_a_length_other_than_58() ! {
	for length in invalid_alphabet_lengths {
		s := 'a'.repeat(length)
		if _ := new_alphabet(s) {
			return error('new_alphabet accepted a ${s.len} character alphabet')
		} else {
			assert err.msg() == 'base58.new_alphabet: string must be 58 characters in length'
		}
	}
}

fn test_new_alphabet_rejects_repeating_characters() ! {
	dupe := btc_alphabet.str()[..57] + '2'
	assert dupe.len == 58
	if _ := new_alphabet(dupe) {
		return error('new_alphabet accepted an alphabet with a repeated character')
	} else {
		assert err.msg() == 'base58.new_alphabet: string must not contain repeating characters'
	}
}

const round_trip_inputs = ['', 'hello world', '\x00\x00hello world']!

fn fixture_bytes(text string) []u8 {
	// The round-trip inputs are static strings and the encoders only read the view.
	return unsafe { text.str.vbytes(text.len) }
}

fn test_each_named_alphabet_round_trips_its_own_output() {
	for input in round_trip_inputs {
		data := fixture_bytes(input)
		for _, a in alphabets {
			enc := encode_walpha_bytes(data, a)
			dec := decode_walpha_bytes(enc, a) or { panic(err) }
			assert dec == data, '${a.str()} round trip of `${input}`'
		}
	}
}

fn test_named_alphabets_do_not_share_an_encoding() {
	// Three alphabets over the same bytes, so a single expected value per
	// alphabet is enough to show they are really wired up separately.
	assert encode_walpha('hello world', btc_alphabet) == 'StV1DL6CwTryKyV'
	assert encode_walpha('hello world', flickr_alphabet) == 'rTu1dk6cWsRYjYu'
	assert encode_walpha('hello world', ripple_alphabet) == 'StVrDLaUATiyKyV'
}

fn test_encode_bytes_agrees_with_encode_on_strings() {
	for input in round_trip_inputs {
		assert encode_bytes(fixture_bytes(input)) == encode(input).bytes(), '`${input}`'
	}
}

fn test_decode_bytes_round_trips() {
	for input in round_trip_inputs {
		data := fixture_bytes(input)
		dec := decode_bytes(encode_bytes(data)) or { panic(err) }
		assert dec == data, '`${input}`'
	}
}

const invalid_btc_digits = [`0`, `O`, `I`, `l`]!

fn test_decode_bytes_reports_the_offending_byte_value() ! {
	for c in invalid_btc_digits {
		if _ := decode_bytes([c]) {
			return error('decoded `${c}`, which the Bitcoin alphabet does not contain')
		} else {
			assert err.msg() == 'base58.decode_walpha_bytes: invalid base58 digit (${int(c)})'
		}
	}
}

struct StringVector {
	input    string
	expected string
}

fn test_encode() {
	for vector in [
		StringVector{'', ''},
		StringVector{'6263', '2PMCRQ'},
		StringVector{'hello world', 'StV1DL6CwTryKyV'},
		StringVector{'\x00\x00hello world', '11StV1DL6CwTryKyV'},
	]! {
		input, expected := vector.input, vector.expected
		output := base58.encode(input)
		println('> input: `${input}` | ${input.hex()} | => output: `${output}`')
		assert output == expected
	}
}

struct IntVector {
	input    int
	expected string
}

fn test_encode_int_vectors() {
	for vector in [
		IntVector{0x6263, '8VG'},
		IntVector{0x61, '2g'},
		IntVector{0x626262, 'a3gV'},
		IntVector{0x636363, 'aPEr'},
	]! {
		input, expected := vector.input, vector.expected
		output := base58.encode_int(input)!
		println('> input: 0x${input:x} | => output: `${output}`')
		assert output == expected
	}
}

fn test_decode() {
	for vector in [
		StringVector{'USm3fpXnKG5EUBx2ndxBDMPVciP5hGey2Jh4NDv6gmeo1LkMeiKrLJUUBk6Z', 'The quick brown fox jumps over the lazy dog.'},
		StringVector{'11StV1DL6CwTryKyV', '\x00\x00hello world'},
		StringVector{'2NEpo7TZRRrLZSi2U', 'Hello World!'},
		StringVector{'14cxpo3MBCYYWCgF74SWTdcmxipnGUsPw3', '\x00\x27\xb5\x89\x1b\x01\xda\x2d\xb7\x4c\xde\x16\x89\xa9\x7a\x2a\xcb\xe2\x3d\x5f\xb1\xc0\x20\x5b\xf6'},
		StringVector{'3vQB7B6MrGQZaxCuFg4oh', 'hello world\xbc\x62\xd4\xb8'},
	]! {
		output, expected := vector.input, vector.expected
		input := base58.decode(output)!
		println('> output: `${output}` | decoded input: `${input}` | bytes: ${input.hex()}')
		assert input == expected
	}
}
