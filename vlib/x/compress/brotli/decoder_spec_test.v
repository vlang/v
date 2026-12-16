module brotli

import encoding.hex

fn test_decode_dictionary_utf8_uppercase_first() {
	// Reference Brotli decodes this static dictionary transform as "За".
	data := [u8(0x62), 0, 0, 0, 0x04, 0x40, 0x08, 0x12, 0xe6, 0xeb, 0x01]!
	assert decompress(data[..])!.bytestr() == 'За'
}

fn test_decode_dictionary_utf8_uppercase_all() {
	data := [u8(0x62), 0, 0, 0, 0x04, 0x40, 0x08, 0x12, 0xea, 0xeb, 0x0c]!
	assert decompress(data[..])!.bytestr() == 'ЗА'
}

fn test_decode_dictionary_three_byte_uppercase_first() {
	data := [u8(0x62), 0, 0, 0, 0x04, 0x40, 0x08, 0x12, 0xe6, 0x84, 0x01]!
	assert decompress(data[..])!.bytestr() == '“s'
}

fn test_decode_dictionary_three_byte_uppercase_all() {
	data := [u8(0x62), 0, 0, 0, 0x04, 0x40, 0x08, 0x12, 0xea, 0x84, 0x0c]!
	assert decompress(data[..])!.bytestr() == '“S'
}

fn test_decode_dictionary_copy_shortened_below_base_word_length() {
	data := [u8(0x42), 0, 0, 0, 0x04, 0x40, 0x08, 0x12, 0x27, 0x01, 0]!
	assert decompress(data[..])!.bytestr() == 'tim'
}

fn test_decode_dictionary_copy_omitting_entire_word_before_literal() {
	data := [u8(0x02), 0, 0, 0, 0x44, 0x50, 0x09, 0x82, 0x48, 0xb0, 0x08, 0, 0x01]!
	assert decompress(data[..])!.bytestr() == 'A'
}

fn test_reject_dictionary_transform_exceeding_metablock() {
	data := [u8(0x62), 0, 0, 0, 0x04, 0x40, 0x08, 0x12, 0x20, 0x01]!
	if _ := decompress(data[..]) {
		assert false, 'the transformed dictionary word must fit the remaining metablock'
	} else {
		assert err.msg() == 'brotli: transformed dictionary word exceeds metablock'
	}
}

fn test_reject_metadata_alignment_padding() {
	data := [u8(0x8c), 0x03]!
	if _ := decompress(data[..]) {
		assert false, 'metadata alignment padding must be zero'
	} else {
		assert err.msg() == 'brotli: non-zero padding before metadata block'
	}
}

fn test_reject_uncompressed_alignment_padding() {
	data := [u8(0x00), 0, 0x30, 0x41, 0x03]!
	if _ := decompress(data[..]) {
		assert false, 'uncompressed alignment padding must be zero'
	} else {
		assert err.msg() == 'brotli: non-zero padding before uncompressed block'
	}
}

fn test_reject_noncanonical_metadata_length() {
	data := [u8(0x4c), 0, 0, 0x42, 0x03]!
	if _ := decompress(data[..]) {
		assert false, 'metadata length must not have a redundant high byte'
	} else {
		assert err.msg() == 'brotli: non-canonical metadata length'
	}
}

fn test_decode_metadata_with_zero_alignment_padding() {
	assert decompress(hex.decode('0c03')!)! == []u8{}
}

fn test_decode_uncompressed_with_zero_alignment_padding() {
	assert decompress(hex.decode('0000104103')!)!.bytestr() == 'A'
}

fn test_decode_metadata_with_canonical_length() {
	assert decompress(hex.decode('2c004203')!, comment: 'B'.bytes())! == []u8{}
}

fn test_decompress_rejects_missing_stream() {
	if _ := decompress([]u8{}) {
		assert false, 'empty input is not an encoded empty stream'
	} else {
		assert err.msg() == 'brotli: empty input'
	}
	if _ := decompress([]u8{}, concatenated: true) {
		assert false, 'concatenated decoding requires an encoded stream'
	} else {
		assert err.msg() == 'brotli: empty input'
	}
}

fn test_decompress_rejects_reserved_window_marker() {
	if _ := decompress([u8(0x91), 0x03]) {
		assert false, 'a reserved window marker must not decode as an empty stream'
	} else {
		assert err.msg() == 'brotli: invalid large window marker'
	}
}

fn test_decompress_accepts_encoded_empty_streams() {
	assert decompress([u8(6)])! == []u8{}
	assert decompress([u8(6), 6], concatenated: true)! == []u8{}
	encoded := compress('payload'.bytes())!
	mut streams := [u8(6)]
	streams << encoded
	streams << u8(6)
	assert decompress(streams, concatenated: true)! == 'payload'.bytes()
}

const callback_input = 'abcdefghij'.bytes().repeat(10_000)
// Generated with compress(callback_input[..40_000]) and compress(callback_input).
const short_callback_stream = [u8(0xe2), 0x87, 0x13, 0x80, 0xa8, 0x70, 0x0c, 0x88, 0x97, 0x8f,
	0x38, 0x30, 0x14, 0xe0, 0x27, 0x01, 0x40, 0x39, 0x9d, 0xbd, 0x07]
const callback_stream = [u8(0xea), 0xd3, 0x30, 0x00, 0x88, 0x0a, 0xc7, 0x80, 0x78, 0xf9, 0x88,
	0x03, 0x43, 0x01, 0xca, 0x2f, 0x00, 0x94, 0xd3, 0xd9, 0x7b]

// compress([]u8{len: 131_072, init: `a`}) followed by an invalid trailing byte.
const trailing_stream = [u8(0xea), 0xff, 0x3f, 0x00, 0x48, 0x84, 0xc5, 0x63, 0x81, 0xe4, 0xde,
	0x07, 0x00, 0xff]

fn test_decompress_with_callback_matches_decompress() {
	for size in [0, 1, 12, 40_000, 100_000] {
		plain := callback_input[..size]
		compressed := match size {
			40_000 { short_callback_stream }
			callback_input.len { callback_stream }
			else { compress(plain)! }
		}
		expected := decompress(compressed)!
		assert expected == plain
		mut collected := []u8{cap: size}
		defer {
			// Each case owns both decoded buffers.
			unsafe {
				collected.free()
				expected.free()
			}
		}
		mut ref := &collected
		delivered := decompress_with_callback(compressed, fn (chunk []u8, ref &[]u8) int {
			unsafe {
				*ref << chunk
			}
			return chunk.len
		}, ref)!
		assert delivered == expected.len
		assert collected == expected
	}
}

fn test_decompress_with_callback_stops_early_without_error() {
	mut calls := 0
	mut ref := &calls
	delivered := decompress_with_callback(callback_stream, fn (chunk []u8, calls &int) int {
		unsafe {
			*calls += 1
		}
		return 0
	}, ref)!
	assert calls == 1
	assert delivered == 0
}

fn test_decompress_with_callback_propagates_decode_errors() {
	bad := [u8(0x00), 0x01, 0x02]
	decompress(bad) or { assert err.msg() != '' }
	decompress_with_callback(bad, fn (chunk []u8, _ voidptr) int {
		return chunk.len
	}, unsafe { nil }) or {
		assert err.msg() != ''
		return
	}
	assert false, 'invalid input must fail in both decompress and decompress_with_callback'
}

fn test_decompress_with_callback_early_stop_skips_trailing_validation() {
	mut calls := 0
	mut ref := &calls
	delivered := decompress_with_callback(trailing_stream, fn (chunk []u8, calls &int) int {
		unsafe {
			*calls += 1
		}
		return 0
	}, ref)!
	assert calls == 1
	assert delivered == 0
}

fn test_decompress_with_callback_trailing_errors_after_delivery() {
	mut calls := 0
	mut ref := &calls
	decompress_with_callback(trailing_stream, fn (chunk []u8, calls &int) int {
		unsafe {
			*calls += 1
		}
		return chunk.len
	}, ref) or {
		assert err.msg() != ''
		assert calls > 0
		return
	}
	assert false, 'trailing data must fail when the callback keeps going'
}
