module websocket

import encoding.utf8

fn decoder_wire(payload []u8, opcode u8) []u8 {
	// Reserve the payload and the largest masked frame header.
	mut wire := []u8{cap: payload.len + 14}
	wire << opcode
	if payload.len < 126 {
		wire << u8(0x80 | payload.len)
	} else if payload.len <= 65535 {
		wire << [u8(0xfe), u8(payload.len >> 8), u8(payload.len)]
	} else {
		wire << u8(0xff)
		for shift := 56; shift >= 0; shift -= 8 { wire << u8(u64(payload.len) >> shift) }
	}
	mask := [u8(3), 7, 11, 13]
	wire << mask
	for i, byte in payload { wire << byte ^ mask[i % 4] }
	return wire
}

fn test_decoder_tcp_splits_and_length_boundaries() {
	for size in [0, 1, 2, 124, 125, 126, 127, 255, 1024, 65535, 65536] {
		payload := []u8{len: size, init: u8(index % 256)}
		wire := decoder_wire(payload, 0x82)
		for split in [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 13, wire.len / 2, wire.len - 1] {
			if split >= wire.len { continue }
			mut decoder := ServerFrameDecoder{ max_message_bytes: 65536 }
			before := wire[..split]
			mut input := before.clone()
			assert decoder.decode(mut input).kind == .need_more
			assert input == before
			input << wire[split..]
			decoded := decoder.decode(mut input)
			assert decoded.kind == .message
			assert decoded.opcode == .binary_frame
			assert decoded.consumed == wire.len
			assert decoded.payload == payload
		}
	}
}

fn test_decoder_fragmented_utf8_and_interleaved_controls() {
	text := 'a 🌍 مرحبا café'.bytes()
	ping_payload := [u8(0xff), 0]
	next_payload := 'next'.bytes()
	ping_wire := decoder_wire(ping_payload, 0x89)
	next_wire := decoder_wire(next_payload, 0x81)
	for split in 0 .. text.len + 1 {
		mut decoder := ServerFrameDecoder{}
		mut first := decoder_wire(text[..split], 0x01)
		assert decoder.decode(mut first).kind == .fragment
		mut ping := ping_wire.clone()
		control := decoder.decode(mut ping)
		assert control.kind == .control && control.opcode == .ping
		assert control.payload == ping_payload
		mut last := decoder_wire(text[split..], 0x80)
		result := decoder.decode(mut last)
		assert result.kind == .message && result.payload == text
		mut following := next_wire.clone()
		assert decoder.decode(mut following).payload == next_payload
	}
	mut bad := ServerFrameDecoder{}
	mut wire := decoder_wire([u8(0xed), 0xa0], 0x01)
	assert bad.decode(mut wire).close_code == 1007
}

fn test_decoder_declared_limits_and_terminal_failures() {
	mut decoder := ServerFrameDecoder{ max_message_bytes: 128 }
	mut oversize := [u8(0x81), 0xfe, 0, 129]
	assert decoder.decode(mut oversize).close_code == 1009
	mut valid := decoder_wire('valid'.bytes(), 0x81)
	assert decoder.decode(mut valid).close_code == 1009
	mut fragmented := ServerFrameDecoder{ max_message_bytes: 5 }
	mut first := decoder_wire('abc'.bytes(), 0x01)
	assert fragmented.decode(mut first).kind == .fragment
	mut next := [u8(0x80), 0x83]
	assert fragmented.decode(mut next).close_code == 1009
}

fn test_decoder_invalid_headers_closes_and_utf8() {
	mut cases := [][]u8{}
	cases << [u8(0x81), 1, `x`]
	cases << decoder_wire('x'.bytes(), 0xc1)
	cases << decoder_wire('x'.bytes(), 0x83)
	cases << decoder_wire('x'.bytes(), 0x09)
	cases << decoder_wire([]u8{len: 126}, 0x89)
	cases << decoder_wire('x'.bytes(), 0x80)
	cases << decoder_wire([u8(1)], 0x88)
	cases << decoder_wire([u8(3), 237], 0x88)
	cases << [u8(0x81), 0xfe, 0, 1]
	cases << [u8(0x81), 0xff, 128, 0, 0, 0, 0, 0, 0, 0]
	for mut input in cases {
		mut decoder := ServerFrameDecoder{}
		assert decoder.decode(mut input).close_code == 1002
	}
	for payload in [[u8(0xff)], [u8(0xc0), 0xaf], [u8(0xf4), 0x90, 0x80, 0x80], [u8(0xe2), 0x82]] {
		mut decoder := ServerFrameDecoder{}
		mut wire := decoder_wire(payload, 0x81)
		assert decoder.decode(mut wire).close_code == 1007
	}
	for payload in [[]u8{}, [u8(3), 232], [u8(3), 232, `b`, `y`, `e`]] {
		mut decoder := ServerFrameDecoder{}
		mut wire := decoder_wire(payload, 0x88)
		assert decoder.decode(mut wire).payload == payload
	}
}

fn test_fragment_utf8_validator_matches_whole_string_validator() {
	mut seed := u64(91731)
	for size in 0 .. 25 {
		mut bytes := []u8{len: size}
		for _ in 0 .. 400 {
			for i in 0 .. size {
				seed = seed * u64(6364136223846793005) + 1
				bytes[i] = u8(seed >> 32)
			}
			mut state := FrameUtf8{}
			mut accepted := true
			for i in 0 .. bytes.len {
				if !state.accept(bytes[i..i + 1]) {
					accepted = false
					break
				}
			}
			assert (accepted && state.remaining == 0) == utf8.validate(bytes.data, bytes.len)
		}
	}
}

fn test_decoder_consumes_one_coalesced_frame_at_a_time() {
	frames := [decoder_wire([]u8{}, 0x81), decoder_wire('hello'.bytes(), 0x81),
		decoder_wire([]u8{}, 0x89), decoder_wire([u8(0xff), 0], 0x82), decoder_wire([]u8{}, 0x8a)]
	payloads := [[]u8{}, 'hello'.bytes(), []u8{}, [u8(0xff), 0], []u8{}]
	opcodes := [OPCode.text_frame, .text_frame, .ping, .binary_frame, .pong]
	mut wire := []u8{}
	for frame in frames {
		wire << frame
	}
	mut input := wire.clone()
	mut decoder := ServerFrameDecoder{}
	for i, frame in frames {
		offset := wire.len - input.len
		decoded := decoder.decode(mut input)
		expected_kind := if i in [2, 4] { FrameDecodeKind.control } else { FrameDecodeKind.message }
		assert decoded.kind == expected_kind
		assert decoded.consumed == frame.len
		assert decoded.opcode == opcodes[i]
		assert decoded.payload == payloads[i]
		assert input[decoded.consumed..] == wire[offset + decoded.consumed..]
		input = input[decoded.consumed..].clone()
	}
	assert input.len == 0
	assert decoder.decode(mut input).kind == .need_more
}

fn test_decoder_fragmented_binary_at_limit_with_empty_continuation() {
	mut decoder := ServerFrameDecoder{ max_message_bytes: 4 }
	mut first := decoder_wire([u8(0xff), 0], 0x02)
	assert decoder.decode(mut first).kind == .fragment
	mut empty := decoder_wire([]u8{}, 0x00)
	assert decoder.decode(mut empty).kind == .fragment
	wire := decoder_wire([u8(0xc0), 0xaf], 0x80)
	before := wire[..wire.len - 1]
	mut partial := before.clone()
	assert decoder.decode(mut partial).kind == .need_more
	assert partial == before
	partial << wire.last()
	decoded := decoder.decode(mut partial)
	assert decoded.kind == .message
	assert decoded.opcode == .binary_frame
	assert decoded.payload == [u8(0xff), 0, 0xc0, 0xaf]
	mut next := decoder_wire('four'.bytes(), 0x81)
	assert decoder.decode(mut next).payload == 'four'.bytes()
}

fn test_decoder_rejects_new_data_frames_during_fragmentation() {
	first_wire := decoder_wire('first'.bytes(), 0x01)
	next_payload := 'next'.bytes()
	for opcode in [u8(0x01), 0x02, 0x81, 0x82]! {
		mut decoder := ServerFrameDecoder{}
		mut first := first_wire.clone()
		assert decoder.decode(mut first).kind == .fragment
		mut next := decoder_wire(next_payload, opcode)
		assert decoder.decode(mut next).close_code == 1002
	}
}

fn test_decoder_rejects_truncated_fragmented_utf8_and_invalid_close_reason() {
	mut decoder := ServerFrameDecoder{}
	mut first := decoder_wire([u8(0xe2), 0x82], 0x01)
	assert decoder.decode(mut first).kind == .fragment
	mut last := decoder_wire([]u8{}, 0x80)
	assert decoder.decode(mut last).close_code == 1007
	mut following := decoder_wire('valid'.bytes(), 0x81)
	assert decoder.decode(mut following).close_code == 1007

	mut close_decoder := ServerFrameDecoder{}
	mut close := decoder_wire([u8(3), 232, 0xff], 0x88)
	assert close_decoder.decode(mut close).close_code == 1007
}

fn test_decoder_rejects_noncanonical_64_bit_length_and_nonpositive_limits() {
	mut decoder := ServerFrameDecoder{}
	mut wire := [u8(0x82), 0xff, 0, 0, 0, 0, 0, 0, 0xff, 0xff]
	assert decoder.decode(mut wire).close_code == 1002
	for limit in [-1, 0] {
		mut invalid := ServerFrameDecoder{ max_message_bytes: limit }
		mut empty := decoder_wire([]u8{}, 0x81)
		assert invalid.decode(mut empty).close_code == 1009
	}
}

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

fn test_frame_unmask_all_alignments_lengths_and_masks() {
	alignment_count := 16
	max_size := 256
	trailing_bytes := 16
	pattern := []u8{len: alignment_count - 1 + max_size + trailing_bytes, init: u8(index % 256)}
	mut seed := u64(47631)
	mut mask := []u8{len: 4}
	for alignment in 0 .. alignment_count {
		for size in 0 .. max_size + 1 {
			for i in 0 .. 4 {
				seed = seed * u64(6364136223846793005) + 1
				mask[i] = u8(seed >> 32)
			}
			original := pattern[..alignment + size + trailing_bytes]
			mut buffer := original.clone()
			expected := []u8{len: size, init: pattern[alignment + index] ^ mask[index % 4]}
			mut payload := unsafe { buffer[alignment..alignment + size] }
			frame_unmask(mut payload, mask)
			assert payload == expected
			assert buffer[..alignment] == original[..alignment]
			assert buffer[alignment + size..] == original[alignment + size..]
			frame_unmask(mut payload, mask)
			assert buffer == original
		}
	}
}

fn test_frame_unmask_large_boundaries_and_known_masks() {
	sizes := [511, 512, 513, 1023, 1024, 1025, 4095, 4096, 4097, 65535, 65536, 65537]
	alignment_count := 8
	trailing_bytes := 16
	pattern := []u8{len: sizes.last() + alignment_count - 1 + trailing_bytes, init: u8(index % 251)}
	for mask in [[u8(0), 0, 0, 0], [u8(255), 255, 255, 255], [u8(0), 255, 0, 255],
		[u8(0x37), 0xfa, 0x21, 0x3d]] {
		for alignment in 0 .. alignment_count {
			// The shorter cases use prefixes of the largest expected payload.
			expected_bytes := []u8{len: sizes.last(), init: pattern[alignment + index] ^ mask[index % 4]}
			for size in sizes {
				original := pattern[..alignment + size + trailing_bytes]
				mut buffer := original.clone()
				expected := expected_bytes[..size]
				mut payload := unsafe { buffer[alignment..alignment + size] }
				frame_unmask(mut payload, mask)
				assert payload == expected
				assert buffer[..alignment] == original[..alignment]
				assert buffer[alignment + size..] == original[alignment + size..]
				frame_unmask(mut payload, mask)
				assert buffer == original
			}
		}
	}
}
