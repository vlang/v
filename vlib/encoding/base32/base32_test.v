module base32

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

const padding_modes = [base32.std_padding, base32.no_padding]!
const invalid_input_bytes = [u8(`?`), `!`, 0, 0x80, 0xff]!

fn test_decoder_rejects_out_of_alphabet_bytes() {
	for alphabet in [base32.std_alphabet, base32.hex_alphabet]! {
		for padding in padding_modes {
			enc := base32.new_encoding_with_padding(alphabet, padding)
			mut input := enc.encode_string_to_string('abcde').bytes()
			for invalid in invalid_input_bytes {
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

const complete_prefix_lengths = [0, 8, 16]!
const invalid_tail_lengths = [1, 3, 6]!

fn test_unpadded_invalid_final_quantum_lengths() {
	for alphabet in [base32.std_alphabet, base32.hex_alphabet]! {
		enc := base32.new_encoding_with_padding(alphabet, base32.no_padding)
		encoded := alphabet[0].ascii_str().repeat(16 + 6)
		for prefix_length in complete_prefix_lengths {
			for tail_length in invalid_tail_lengths {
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
	for alphabet in [base32.std_alphabet, base32.hex_alphabet]! {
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
	assert base32.decode(fixture_bytes('MZXW\n6==='))! == fixture_bytes('foo')
	assert base32.decode(fixture_bytes('MZXW6==='))! == fixture_bytes('foo')
}

struct Vector {
	decoded string
	encoded string
}

// Every sample from RFC 4648 section 10, in order, for the standard alphabet.
const rfc4648_std_vectors = [
	Vector{'', ''},
	Vector{'f', 'MY======'},
	Vector{'fo', 'MZXQ===='},
	Vector{'foo', 'MZXW6==='},
	Vector{'foob', 'MZXW6YQ='},
	Vector{'fooba', 'MZXW6YTB'},
	Vector{'foobar', 'MZXW6YTBOI======'},
]!

// The same inputs against the extended hex alphabet from RFC 4648 section 6.
const rfc4648_hex_vectors = [
	Vector{'', ''},
	Vector{'f', 'CO======'},
	Vector{'fo', 'CPNG===='},
	Vector{'foo', 'CPNMU==='},
	Vector{'foob', 'CPNMUOG='},
	Vector{'fooba', 'CPNMUOJ1'},
	Vector{'foobar', 'CPNMUOJ1E8======'},
]!

const byte_pattern = []u8{len: 20, init: u8(index * 29 + 3)}
const short_byte_pattern = byte_pattern[..12]

fn test_rfc4648_standard_alphabet_vectors() {
	for v in rfc4648_std_vectors {
		assert base32.encode_string_to_string(v.decoded) == v.encoded, v.decoded
		assert base32.decode_string_to_string(v.encoded)! == v.decoded, v.encoded
	}
}

fn test_rfc4648_hex_alphabet_vectors() {
	hex_encoding := base32.new_encoding(base32.hex_alphabet)
	for v in rfc4648_hex_vectors {
		assert hex_encoding.encode_string_to_string(v.decoded) == v.encoded, v.decoded
		assert hex_encoding.decode_string_to_string(v.encoded)! == v.decoded, v.encoded
	}
}

fn fixture_bytes(text string) []u8 {
	// These fixtures are static strings and the Base32 APIs only read the view.
	return unsafe { text.str.vbytes(text.len) }
}

fn bytes_match_string(bytes []u8, text string) bool {
	if bytes.len != text.len {
		return false
	}
	// The nonempty buffers have equal lengths, so the comparison stays within both.
	return bytes.len == 0 || unsafe { vmemcmp(bytes.data, text.str, bytes.len) == 0 }
}

// The free byte-array entry points and their string wrappers must agree.
fn test_free_byte_api_matches_the_string_api() {
	input := byte_pattern
	for n in 0 .. input.len + 1 {
		b := input[..n]
		plain := b.bytestr()
		encoded_bytes := base32.encode(b)
		encoded_string := base32.encode_string_to_string(plain)
		assert bytes_match_string(encoded_bytes, encoded_string), 'n=${n}'
		assert base32.encode_to_string(b) == encoded_string, 'n=${n}'
		decoded_bytes := base32.decode(encoded_bytes)!
		assert bytes_match_string(decoded_bytes, base32.decode_string_to_string(encoded_string)!), 'n=${n}'
		assert base32.decode_to_string(encoded_bytes)! == plain, 'n=${n}'
	}
}

fn test_encode_empty_input_yields_no_output() {
	empty := []u8{}
	assert base32.encode(empty) == empty
	assert base32.encode_to_string(empty) == ''
	assert base32.encode_string_to_string('') == ''
	assert base32.decode(empty)! == empty
	assert base32.decode_to_string(empty)! == ''
	assert base32.decode_string_to_string('')! == ''
}

// encode pads its output to a multiple of 8 characters unless padding is off.
fn test_encode_output_length_is_a_multiple_of_eight() {
	input := byte_pattern
	for n in 0 .. input.len + 1 {
		assert base32.encode_string_to_string(input[..n].bytestr()).len % 8 == 0, 'n=${n}'
	}
}

fn test_encoding_methods_cover_every_wrapper() {
	b := fixture_bytes('foobar')
	std := base32.new_std_encoding()
	assert std.encode_to_string(b) == 'MZXW6YTBOI======'
	assert std.encode_string_to_string('foobar') == 'MZXW6YTBOI======'
	decoded := std.decode_string('MZXW6YTBOI======')!
	assert decoded == b
	assert std.decode_string_to_string('MZXW6YTBOI======')! == 'foobar'
	// decode_string and decode_string_to_string take a string, not bytes.
	assert decoded.len == b.len
}

fn test_new_std_encoding_and_new_encoding_agree() {
	std := base32.new_std_encoding()
	explicit := base32.new_encoding(base32.std_alphabet)
	input := short_byte_pattern
	for n in 0 .. input.len + 1 {
		b := input[..n]
		encoded := explicit.encode(b)
		assert std.encode(b) == encoded, 'n=${n}'
		assert std.decode(encoded)! == b, 'n=${n}'
	}
}

fn test_new_encoding_with_padding_uses_the_given_character() {
	starred := base32.new_encoding_with_padding(base32.std_alphabet, `*`)
	assert starred.encode_string_to_string('foo') == 'MZXW6***'
	assert starred.decode_string_to_string('MZXW6***')! == 'foo'

	// `=` is the default, so an explicit `=` matches new_std_encoding.
	equals := base32.new_encoding_with_padding(base32.std_alphabet, base32.std_padding)
	assert equals.encode_string_to_string('foo') == 'MZXW6==='
}

fn test_no_padding_round_trips_at_every_length() {
	// NOTE: no_padding is u8(-1), so an `int` literal has to be avoided here.
	unpadded := base32.new_std_encoding_with_padding(base32.no_padding)
	input := short_byte_pattern
	for n in 0 .. input.len + 1 {
		plain := input[..n].bytestr()
		encoded := unpadded.encode_string_to_string(plain)
		assert encoded.len == (n * 8 + 4) / 5, 'n=${n}: got ${encoded.len}'
		assert unpadded.decode_string_to_string(encoded)! == plain, 'n=${n}'
	}
}

fn test_padding_round_trips_at_every_length() {
	input := short_byte_pattern
	for n in 0 .. input.len + 1 {
		plain := input[..n].bytestr()
		encoded := base32.encode_string_to_string(plain)
		assert base32.decode_string_to_string(encoded)! == plain, 'n=${n}'
	}
}

const unusable_padding_cases = ['AAA=====', 'AAAAAA==']!

// RFC 4648 section 6: 1, 3 and 6 data characters in the final quantum do not
// carry enough bits to produce a whole output byte, so those lengths are
// rejected. (A leading single `=` is consumed as data because the decoder
// requires j >= 2 before it starts looking for padding, so 1 never reaches
// this check in practice -- only 3 and 6 do.)
fn test_decode_rejects_unusable_padding_lengths() {
	for s in unusable_padding_cases {
		if _ := base32.decode(fixture_bytes(s)) {
			assert false, '${s} must be rejected'
		}
	}
	// The usable lengths decode.
	assert base32.decode(fixture_bytes('AA======'))!.len == 1
	assert base32.decode(fixture_bytes('AAAA===='))!.len == 2
	assert base32.decode(fixture_bytes('AAAAA==='))!.len == 3
	assert base32.decode(fixture_bytes('AAAAAAA='))!.len == 4
}

const missing_padding_cases = ['=', 'A', 'AA', 'AAA', 'AAAA', 'AAAAA', 'AAAAAA', 'AAAAAAA']!

// A quantum shorter than 8 characters without full padding is an error.
fn test_decode_rejects_missing_padding() {
	for s in missing_padding_cases {
		if _ := base32.decode(fixture_bytes(s)) {
			assert false, '${s} must be rejected'
		}
	}
	// Eight characters is the first well-formed quantum.
	assert base32.decode(fixture_bytes('AAAAAAAA'))!.len == 5
}

struct ErrorCase {
	input    string
	expected string
}

fn test_decode_error_messages_name_the_offset() {
	cases := [
		ErrorCase{'MZXW6=', 'illegal base32 data at input byte 6'},
		ErrorCase{'MZXW6==', 'illegal base32 data at input byte 7'},
		ErrorCase{'AAA=====', 'illegal base32 data at input byte 3'},
		ErrorCase{'AAAAAA==', 'illegal base32 data at input byte 6'},
	]!
	for c in cases {
		base32.decode(fixture_bytes(c.input)) or {
			assert err.msg() == c.expected, c.input
			continue
		}
		assert false, '${c.input} must be rejected'
	}
}

// Extra padding after a complete quantum is currently accepted, but a padding
// byte read as a data symbol is rejected by the alphabet validation.
fn test_decode_padding_bytes_are_not_data_symbols() {
	assert base32.decode(fixture_bytes('MZXW6===='))!.bytestr() == 'foo'
	assert base32.decode(fixture_bytes('MZXW6====='))!.bytestr() == 'foo'
	if _ := base32.decode(fixture_bytes('MY==========')) {
		assert false, 'padding read as a data symbol must be rejected'
	}
}

fn test_decode_rejects_data_after_padding() {
	for c in [
		ErrorCase{'MZXW6===A', 'illegal base32 data at input byte 8'},
		ErrorCase{'MZXW6===?', 'illegal base32 data at input byte 8'},
		ErrorCase{'MZXW6====A', 'illegal base32 data at input byte 9'},
		ErrorCase{'MZXW6YTBMY======A', 'illegal base32 data at input byte 16'},
	]! {
		base32.decode(fixture_bytes(c.input)) or {
			assert err.msg() == c.expected, c.input
			continue
		}
		assert false, '${c.input} must be rejected'
	}
}

fn test_decode_rejects_data_after_custom_padding() {
	enc := base32.new_std_encoding_with_padding(`*`)
	enc.decode_string('MZXW6***\r\nA') or {
		return
	}
	assert false, 'data after custom padding must be rejected'
}

// The doc comment on `decode` says "\r and \n are ignored", and now the
// implementation matches it.
fn test_decode_ignores_newlines() {
	assert bytes_match_string(base32.decode(fixture_bytes('MZXW\n6==='))!, 'foo')
	assert bytes_match_string(base32.decode(fixture_bytes('\nMZXW6===\n'))!, 'foo')
}

const invalid_symbol_cases = ['MZX?6===', 'MZXW?6===']!

fn test_decode_rejects_bytes_outside_the_alphabet() {
	for source in invalid_symbol_cases {
		if _ := base32.decode(fixture_bytes(source)) {
			assert false, source
		}
	}
	hex_encoding := base32.new_encoding(base32.hex_alphabet)
	if _ := hex_encoding.decode(fixture_bytes('CPNM?===')) {
		assert false, 'unknown byte in hex alphabet must be rejected'
	}
	assert bytes_match_string(hex_encoding.decode(fixture_bytes('CPNMU==='))!, 'foo')
}

// Standard base32 is case sensitive; lowercase input is outside its alphabet.
fn test_decode_does_not_case_fold() {
	if _ := base32.decode(fixture_bytes('mzxw6===')) {
		assert false, 'lowercase input must be rejected'
	}
}

const forbidden_alphabet_bytes = [u8(`\r`), `\n`, std_padding]!

fn test_validate_encoding_alphabet() {
	validate_encoding_alphabet(std_alphabet, std_padding)!
	for alphabet in [std_alphabet[..31], std_alphabet.repeat(2), []u8{len: 32, init: `A`}]! {
		mut rejected := false
		validate_encoding_alphabet(alphabet, std_padding) or { rejected = true }
		assert rejected, 'accepted malformed alphabet'
	}
	mut alphabet := std_alphabet.clone()
	for ch in forbidden_alphabet_bytes {
		alphabet[0] = ch
		mut rejected := false
		validate_encoding_alphabet(alphabet, std_padding) or { rejected = true }
		assert rejected, 'accepted forbidden alphabet byte ${ch}'
	}
}

fn test_high_byte_custom_alphabet_round_trip() {
	alphabet := []u8{len: 32, init: u8(0x80 + index)}
	enc := new_encoding_with_padding(alphabet, no_padding)
	input := fixture_bytes('hello')
	assert enc.decode(enc.encode(input))! == input
}

fn test_encoding_keeps_a_copy_of_its_alphabet() {
	mut alphabet := std_alphabet.clone()
	enc := new_encoding(alphabet)
	input := [u8(0)]
	alphabet[0] = `!`

	assert enc.encode_to_string(input) == 'AA======'
	assert enc.decode_string('AA======')! == input
}
