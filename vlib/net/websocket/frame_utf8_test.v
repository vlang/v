module websocket

import encoding.utf8

fn test_frame_utf8_every_alignment_length_and_byte_matches_validator() {
	// One non-ASCII byte surrounded by ASCII cannot form a valid multibyte rune.
	// The validator's result for the byte alone applies at every position.
	mut expected := [256]bool{}
	for value in 0 .. expected.len {
		byte_value := u8(value)
		expected[value] = utf8.validate(&byte_value, 1)
	}
	alignment_count := 16
	max_length := 256
	trailing_bytes := 16
	pattern := []u8{len: alignment_count - 1 + max_length + trailing_bytes, init: u8(0x5a)}
	for alignment in 0 .. alignment_count {
		for length in 0 .. max_length + 1 {
			original := pattern[..alignment + length + trailing_bytes]
			mut storage := original.clone()
			mut payload := unsafe { storage[alignment..alignment + length] }
			assert frame_text_valid(payload)
			if length > 0 {
				// Exercise the beginning, an interior word and the scalar tail.
				positions := [0, length / 2, length - 1]!
				for position in positions {
					for value, valid in expected {
						payload[position] = u8(value)
						assert frame_text_valid(payload) == valid
					}
					payload[position] = 0x5a
				}
			}
			assert storage == original
		}
	}
}

fn test_frame_utf8_unicode_truncations_and_random_inputs_match_validator() {
	for prefix in 0 .. 32 {
		padding := 'a'.repeat(prefix)
		for text in ['مرحبا 👋 café', '中文', '\u0000', 'a😀z'] {
			bytes := (padding + text).bytes()
			for cut in 0 .. bytes.len + 1 {
				payload := bytes[..cut]
				assert frame_text_valid(payload) == utf8.validate(payload.data, payload.len)
			}
		}
	}
	mut random := u32(19378541)
	mut buffer := []u8{len: 512}
	for iteration in 0 .. 20000 {
		length := iteration % (buffer.len + 1)
		ascii := iteration % 2 != 0
		mask := if ascii { u8(0x7f) } else { u8(0xff) }
		for i in 0 .. length {
			random ^= random << 13
			random ^= random >> 17
			random ^= random << 5
			buffer[i] = u8(random) & mask
		}
		expected := ascii || utf8.validate(buffer.data, length)
		assert frame_text_valid(buffer[..length]) == expected
	}
}

fn test_frame_utf8_word_boundaries_with_no_trailing_allocation() {
	alignment_count := 16
	lengths := [0, 1, 7, 8, 9, 15, 16, 17, 31, 32, 33, 63, 64, 65, 127, 128, 129, 511, 512, 513,
		1023, 1024, 1025, 16383, 16384, 16385]
	zeros := []u8{len: alignment_count - 1 + lengths.last()}
	for alignment in 0 .. alignment_count {
		for length in lengths {
			// No readable suffix after the slice: ASan catches reads beyond its end.
			mut storage := []u8{len: alignment + length, cap: alignment + length}
			mut payload := unsafe { storage[alignment..] }
			assert frame_text_valid(payload)
			if length > 0 {
				payload[length - 1] = 0x7f
				assert frame_text_valid(payload)
				payload[length - 1] = 0x80
				assert !frame_text_valid(payload)
				payload[length - 1] = 0
			}
			assert storage == zeros[..storage.len]
		}
	}
}

fn test_frame_utf8_rejects_invalid_sequences_after_ascii_prefixes() {
	invalid := [
		[u8(0x80)],
		[u8(0xc0), 0xaf],
		[u8(0xc2)],
		[u8(0xe0), 0x80, 0xaf],
		[u8(0xed), 0xa0, 0x80],
		[u8(0xef), 0xbf],
		[u8(0xf0), 0x80, 0x80, 0xaf],
		[u8(0xf4), 0x90, 0x80, 0x80],
		[u8(0xf5), 0x80, 0x80, 0x80],
		[u8(0xf0), 0x9f, 0x98],
		[u8(0xff)],
	]
	for prefix in 0 .. 33 {
		for sequence in invalid {
			mut payload := []u8{len: prefix, cap: prefix + sequence.len + 1, init: u8(`a`)}
			payload << sequence
			assert !utf8.validate(payload.data, payload.len)
			assert !frame_text_valid(payload)
			payload << `z`
			assert !frame_text_valid(payload)
		}
	}
}
