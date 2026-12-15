module base32

// TODO: add more tests

fn test_encode_and_decode() {
	input := 'hello v'

	encoded := base32.encode_string_to_string(input)
	assert encoded == 'NBSWY3DPEB3A===='

	decoded := base32.decode_string_to_string(encoded) or { panic('error decoding: ${err}') }
	assert decoded == input

	encoder_no_padding := base32.new_std_encoding_with_padding(base32.no_padding)
	encoded2 := encoder_no_padding.encode_string_to_string(input)
	assert encoded2 == 'NBSWY3DPEB3A'

	decoded2 := encoder_no_padding.decode_string_to_string(encoded2) or {
		panic('error decoding: ${err}')
	}
	assert decoded2 == input
}

fn test_decoder_rejects_out_of_alphabet_bytes() {
	for alphabet in [base32.std_alphabet, base32.hex_alphabet]! {
		for padding in [base32.std_padding, base32.no_padding]! {
			enc := base32.new_encoding_with_padding(alphabet, padding)
			mut input := enc.encode_string_to_string('abcde').bytes()
			for invalid in [u8(`?`), `!`, 0, 0x80, 0xff]! {
				input[3] = invalid
				if result := enc.decode(input) {
					assert false, 'accepted invalid byte ${invalid}: ${result}'
				} else {
					assert err.msg() == 'illegal base32 data at input byte 3'
				}
			}
		}
	}
}

fn test_unpadded_invalid_final_quantum_lengths() {
	for alphabet in [base32.std_alphabet, base32.hex_alphabet] {
		enc := base32.new_encoding_with_padding(alphabet, base32.no_padding)
		encoded := alphabet[0].ascii_str().repeat(16 + 6)
		for prefix_length in [0, 8, 16] {
			for tail_length in [1, 3, 6] {
				input := encoded[..prefix_length + tail_length]
				if decoded := enc.decode_string(input) {
					assert false, 'accepted ${input}: ${decoded}'
				} else {
					assert err.msg() == 'illegal base32 data at input byte ${prefix_length}'
				}
			}
		}
	}
}

fn test_unpadded_valid_final_quantum_lengths() {
	data := []u8{len: 15, init: u8(index * 17 + 5)}
	for alphabet in [base32.std_alphabet, base32.hex_alphabet] {
		enc := base32.new_encoding_with_padding(alphabet, base32.no_padding)
		for length in 0 .. data.len + 1 {
			input := data[..length]
			assert enc.decode(enc.encode_string_to_string(input.bytestr()).bytes())! == input
		}
	}
}

struct WrappedCase {
	payload string
	want    string
}

// Exercise CR and LF before, after, and inside the encoded payload.
const wrapped_cases = [
	WrappedCase{'MZXW6===', 'foo'},
	WrappedCase{'MZXW6===\r\n', 'foo'},
	WrappedCase{'MZXW6===\n', 'foo'},
	WrappedCase{'\r\nMZXW6===', 'foo'},
	WrappedCase{'MZXW6\r\nYTB', 'fooba'},
	WrappedCase{'MZ\rXW6\r===\n', 'foo'},
]

fn test_decode_ignores_newlines_as_documented() {
	e := new_std_encoding()
	for c in wrapped_cases {
		got := e.decode_string_to_string(c.payload) or {
			assert false, 'decode should have accepted "${c.payload}": ${err}'
			''
		}
		assert got == c.want, 'decoded "${got}" from "${c.payload}", want "${c.want}"'
	}
}

fn test_decode_leaves_a_clean_payload_unchanged() {
	e := new_std_encoding()
	assert e.decode_string_to_string('MZXW6===')! == 'foo'
}

fn test_the_package_level_decoder_agrees() {
	assert base32.decode('MZXW\n6==='.bytes())! == 'foo'.bytes()
	assert base32.decode('MZXW6==='.bytes())! == 'foo'.bytes()
}
