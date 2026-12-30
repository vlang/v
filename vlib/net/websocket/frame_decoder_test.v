module websocket

import time
import net
import io
import encoding.utf8

const decoder_payload_sizes = [0, 1, 2, 124, 125, 126, 127, 255, 1024, 65535, 65536]!
const data_frame_opcodes = [u8(0x01), 0x02, 0x81, 0x82]!
const nonpositive_limits = [-1, 0]!
const decoder_test_mask = [u8(3), 7, 11, 13]

fn fixture_bytes(text string) []u8 {
	// Only the encoded frames are mutated. The payloads refer to string literals.
	return unsafe { text.str.vbytes(text.len) }
}

fn decoder_wire(payload []u8, opcode u8) []u8 {
	// Reserve the payload and the largest masked frame header.
	mut wire := []u8{cap: payload.len + 14}
	wire << opcode
	if payload.len < 126 {
		wire << u8(0x80 | payload.len)
	} else if payload.len <= 65535 {
		wire << u8(0xfe)
		wire << u8(payload.len >> 8)
		wire << u8(payload.len)
	} else {
		wire << u8(0xff)
		for shift := 56; shift >= 0; shift -= 8 { wire << u8(u64(payload.len) >> shift) }
	}
	wire << decoder_test_mask
	for i, byte in payload { wire << byte ^ decoder_test_mask[i % 4] }
	return wire
}

fn test_decoder_tcp_splits_and_length_boundaries() {
	for size in decoder_payload_sizes {
		payload := []u8{len: size, init: u8(index % 256)}
		wire := decoder_wire(payload, 0x82)
		for split in [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 13, wire.len / 2, wire.len - 1]! {
			if split >= wire.len { continue }
			mut decoder := ServerFrameDecoder{ max_message_bytes: 65536 }
			before := wire[..split]
			mut input := []u8{len: split, cap: wire.len}
			copy(mut input, before)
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
	text := fixture_bytes('a 🌍 مرحبا café')
	ping_payload := [u8(0xff), 0]
	next_payload := fixture_bytes('next')
	ping_wire := decoder_wire(ping_payload, 0x89)
	next_wire := decoder_wire(next_payload, 0x81)
	mut ping := []u8{len: ping_wire.len}
	mut following := []u8{len: next_wire.len}
	for split in 0 .. text.len + 1 {
		mut decoder := ServerFrameDecoder{}
		mut first := decoder_wire(text[..split], 0x01)
		assert decoder.decode(mut first).kind == .fragment
		copy(mut ping, ping_wire)
		control := decoder.decode(mut ping)
		assert control.kind == .control && control.opcode == .ping
		assert control.payload == ping_payload
		mut last := decoder_wire(text[split..], 0x80)
		result := decoder.decode(mut last)
		assert result.kind == .message && result.payload == text
		copy(mut following, next_wire)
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
	mut valid := decoder_wire(fixture_bytes('valid'), 0x81)
	assert decoder.decode(mut valid).close_code == 1009
	mut fragmented := ServerFrameDecoder{ max_message_bytes: 5 }
	mut first := decoder_wire(fixture_bytes('abc'), 0x01)
	assert fragmented.decode(mut first).kind == .fragment
	mut next := [u8(0x80), 0x83]
	assert fragmented.decode(mut next).close_code == 1009
}

fn test_decoder_invalid_headers_closes_and_utf8() {
	x := fixture_bytes('x')
	mut cases := [][]u8{cap: 10}
	cases << [u8(0x81), 1, `x`]
	cases << decoder_wire(x, 0xc1)
	cases << decoder_wire(x, 0x83)
	cases << decoder_wire(x, 0x09)
	cases << decoder_wire([]u8{len: 126}, 0x89)
	cases << decoder_wire(x, 0x80)
	cases << decoder_wire([u8(1)], 0x88)
	cases << decoder_wire([u8(3), 237], 0x88)
	cases << [u8(0x81), 0xfe, 0, 1]
	cases << [u8(0x81), 0xff, 128, 0, 0, 0, 0, 0, 0, 0]
	for mut input in cases {
		mut decoder := ServerFrameDecoder{}
		assert decoder.decode(mut input).close_code == 1002
	}
	for payload in [[u8(0xff)], [u8(0xc0), 0xaf], [u8(0xf4), 0x90, 0x80, 0x80], [u8(0xe2), 0x82]]! {
		mut decoder := ServerFrameDecoder{}
		mut wire := decoder_wire(payload, 0x81)
		assert decoder.decode(mut wire).close_code == 1007
	}
	for payload in [[]u8{}, [u8(3), 232], [u8(3), 232, `b`, `y`, `e`]]! {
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
	hello := fixture_bytes('hello')
	binary := [u8(0xff), 0]
	frames := [decoder_wire([]u8{}, 0x81), decoder_wire(hello, 0x81), decoder_wire([]u8{}, 0x89),
		decoder_wire(binary, 0x82), decoder_wire([]u8{}, 0x8a)]!
	payloads := [[]u8{}, hello, []u8{}, binary, []u8{}]!
	opcodes := [OPCode.text_frame, .text_frame, .ping, .binary_frame, .pong]!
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
	mut partial := []u8{len: before.len, cap: wire.len}
	copy(mut partial, before)
	assert decoder.decode(mut partial).kind == .need_more
	assert partial == before
	partial << wire.last()
	decoded := decoder.decode(mut partial)
	assert decoded.kind == .message
	assert decoded.opcode == .binary_frame
	assert decoded.payload == [u8(0xff), 0, 0xc0, 0xaf]
	four := fixture_bytes('four')
	mut next := decoder_wire(four, 0x81)
	assert decoder.decode(mut next).payload == four
}

fn test_decoder_rejects_new_data_frames_during_fragmentation() {
	first_wire := decoder_wire(fixture_bytes('first'), 0x01)
	next_payload := fixture_bytes('next')
	mut first := []u8{len: first_wire.len}
	for opcode in data_frame_opcodes {
		mut decoder := ServerFrameDecoder{}
		copy(mut first, first_wire)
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
	mut following := decoder_wire(fixture_bytes('valid'), 0x81)
	assert decoder.decode(mut following).close_code == 1007

	mut close_decoder := ServerFrameDecoder{}
	mut close := decoder_wire([u8(3), 232, 0xff], 0x88)
	assert close_decoder.decode(mut close).close_code == 1007
}

fn test_decoder_rejects_noncanonical_64_bit_length_and_nonpositive_limits() {
	mut decoder := ServerFrameDecoder{}
	mut wire := [u8(0x82), 0xff, 0, 0, 0, 0, 0, 0, 0xff, 0xff]
	assert decoder.decode(mut wire).close_code == 1002
	for limit in nonpositive_limits {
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
	mut storage := pattern.clone()
	for alignment in 0 .. alignment_count {
		for length in 0 .. max_length + 1 {
			original := pattern[..alignment + length + trailing_bytes]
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
			assert storage[..original.len] == original
		}
	}
}

fn check_utf8_truncations(bytes []u8) {
	for cut in 0 .. bytes.len + 1 {
		payload := bytes[..cut]
		assert frame_text_valid(payload) == utf8.validate(payload.data, payload.len)
	}
}

fn test_frame_utf8_unicode_truncations_and_random_inputs_match_validator() {
	texts := ['مرحبا 👋 café', '中文', '\u0000', 'a😀z']!
	mut bytes := []u8{cap: 64}
	for prefix in 0 .. 32 {
		for text in texts {
			bytes << fixture_bytes(text)
			check_utf8_truncations(bytes)
			bytes.trim(prefix)
		}
		bytes << u8(`a`)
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
		1023, 1024, 1025, 16383, 16384, 16385]!
	zeros := []u8{len: alignment_count - 1 + lengths[lengths.len - 1]}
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
	]!
	mut payload := []u8{cap: 32 + 4 + 1}
	for prefix in 0 .. 33 {
		for sequence in invalid {
			payload << sequence
			assert !utf8.validate(payload.data, payload.len)
			assert !frame_text_valid(payload)
			payload << `z`
			assert !frame_text_valid(payload)
			payload.trim(prefix)
		}
		payload << u8(`a`)
	}
}

fn test_frame_unmask_all_alignments_lengths_and_masks() {
	alignment_count := 16
	max_size := 256
	trailing_bytes := 16
	pattern := []u8{len: alignment_count - 1 + max_size + trailing_bytes, init: u8(index % 256)}
	mut buffer := pattern.clone()
	mut expected_bytes := []u8{len: max_size}
	mut seed := u64(47631)
	mut mask := []u8{len: 4}
	for alignment in 0 .. alignment_count {
		for size in 0 .. max_size + 1 {
			for i in 0 .. 4 {
				seed = seed * u64(6364136223846793005) + 1
				mask[i] = u8(seed >> 32)
			}
			original := pattern[..alignment + size + trailing_bytes]
			for i in 0 .. size {
				expected_bytes[i] = pattern[alignment + i] ^ mask[i % 4]
			}
			mut payload := unsafe { buffer[alignment..alignment + size] }
			frame_unmask(mut payload, mask)
			assert payload == expected_bytes[..size]
			assert buffer[..alignment] == original[..alignment]
			assert buffer[alignment + size..original.len] == original[alignment + size..]
			frame_unmask(mut payload, mask)
			assert buffer[..original.len] == original
		}
	}
}

fn test_frame_unmask_large_boundaries_and_known_masks() {
	sizes := [511, 512, 513, 1023, 1024, 1025, 4095, 4096, 4097, 65535, 65536, 65537]!
	max_size := sizes[sizes.len - 1]
	alignment_count := 8
	trailing_bytes := 16
	pattern := []u8{len: max_size + alignment_count - 1 + trailing_bytes, init: u8(index % 251)}
	mut buffer := pattern.clone()
	mut expected_bytes := []u8{len: max_size}
	for mask in [[u8(0), 0, 0, 0], [u8(255), 255, 255, 255], [u8(0), 255, 0, 255],
		[u8(0x37), 0xfa, 0x21, 0x3d]]! {
		for alignment in 0 .. alignment_count {
			// The shorter cases use prefixes of the largest expected payload.
			for i in 0 .. expected_bytes.len {
				expected_bytes[i] = pattern[alignment + i] ^ mask[i % 4]
			}
			for size in sizes {
				original := pattern[..alignment + size + trailing_bytes]
				mut payload := unsafe { buffer[alignment..alignment + size] }
				frame_unmask(mut payload, mask)
				assert payload == expected_bytes[..size]
				assert buffer[..alignment] == original[..alignment]
				assert buffer[alignment + size..original.len] == original[alignment + size..]
				frame_unmask(mut payload, mask)
				assert buffer[..original.len] == original
			}
		}
	}
}

// test_send_control_frame_rejects_oversize_payload checks that a control
// frame payload longer than the RFC 6455 section 5.5 limit of 125 bytes is
// rejected with an error. Without the check the length byte truncates to 7
// bits, so the peer reads a short payload and treats the remainder as the
// next frame, desynchronising its parser.
// See https://github.com/vlang/v/issues/30175
fn test_send_control_frame_rejects_oversize_payload() {
	mut ws := Client{
		is_server: true
	}
	ws.set_state(.open)
	big := []u8{len: 200}
	if _ := ws.send_control_frame(.ping, 'PING', big) {
		assert false, 'control frame payload over 125 bytes must be rejected'
	} else {
		assert err.msg() == 'control frame payload exceeds 125 bytes'
	}
}

fn control_length_send(mut ws Client, path int, opcode OPCode, payload []u8) ! {
	match path {
		0 { ws.send_control_frame(opcode, 'TEST', payload)! }
		1 { ws.write(payload, opcode)! }
		else { ws.write_ptr(payload.data, payload.len, opcode)! }
	}
}

const close_reason_lengths = [123, 124]!
const server_modes = [false, true]!
const control_opcodes = [OPCode.ping, .pong, .close]!
const masking_modes = [false, true]!

fn test_control_boundaries_preserve_wire_payload_and_masking() ! {
	payload := []u8{len: 125, init: u8(index % 127)}
	oversized_payloads := [[]u8{len: 126}, []u8{len: 200}]!
	for is_server in server_modes {
		for path in 0 .. 3 {
			for opcode in control_opcodes {
				mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
				mut socket := net.dial_tcp(listener.addr()!.str())!
				mut peer := listener.accept()!
				listener.close()!
				peer.set_read_timeout(2 * time.second)
				socket.set_write_timeout(2 * time.second)
				mut ws := Client{ is_server: is_server, conn: socket }
				ws.set_state(.open)
				for oversized in oversized_payloads {
					if _ := control_length_send(mut ws, path, opcode, oversized) {
						assert false, 'accepted control payload of ${oversized.len} bytes'
					} else {
						assert err.msg() == 'control frame payload exceeds 125 bytes'
					}
				}
				control_length_send(mut ws, path, opcode, payload)!
				ws.conn.close()!
				wire := io.read_all(reader: peer)!
				peer.close()!
				header := if is_server { 2 } else { 6 }
				// No rejected frame prefix precedes the valid frame.
				assert wire.len == header + payload.len
				assert wire[0] == u8(opcode) | 0x80
				assert wire[1] & 0x7f == 125
				assert wire[1] & 0x80 == if is_server { 0 } else { 0x80 }
				for i, byte in payload {
					decoded := if is_server {
						wire[header + i]
					} else {
						wire[header + i] ^ wire[2 + i % 4]
					}
					assert decoded == byte
				}
			}
		}
	}
}

fn test_write_control_rejects_before_dereferencing_socket() {
	mut ws := Client{}
	for opcode in control_opcodes {
		if _ := ws.write([]u8{len: 126}, opcode) {
			assert false
		} else {
			assert err.msg() == 'control frame payload exceeds 125 bytes'
		}
		if _ := ws.write_ptr(unsafe { nil }, 126, opcode) {
			assert false
		} else {
			assert err.msg() == 'control frame payload exceeds 125 bytes'
		}
	}
}

struct CloseLengthEvents {
mut:
	count  int
	code   int
	reason string
	state  State
}

fn close_length_callback(mut ws Client, code int, reason string, mut events CloseLengthEvents) ! {
	events.count++
	events.code = code
	events.reason = reason
	events.state = ws.get_state()
}

fn test_public_close_reason_boundary_preserves_wire_and_lifecycle() ! {
	for is_server in server_modes {
		for reason_length in close_reason_lengths {
			mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
			mut socket := net.dial_tcp(listener.addr()!.str())!
			mut peer := listener.accept()!
			listener.close()!
			peer.set_read_timeout(2 * time.second)
			socket.set_write_timeout(2 * time.second)
			mut ws := Client{ is_server: is_server, conn: socket }
			ws.set_state(.open)
			mut events := CloseLengthEvents{}
			ws.on_close_ref(close_length_callback, &events)
			reason := 'reason:'.repeat(18)[..reason_length]
			if reason_length == 123 {
				ws.close(1000, reason)!
			} else {
				if _ := ws.close(1000, reason) {
					assert false, 'a status code and 124-byte reason exceed the control limit'
				} else {
					assert err.msg() == 'control frame payload exceeds 125 bytes'
				}
			}
			wire := io.read_all(reader: peer)!
			peer.close()!
			assert ws.get_state() == .closed
			assert ws.flags.len == 0
			assert ws.fragments.len == 0
			assert events.count == 1
			assert events.code == 1000
			assert events.reason == reason
			assert events.state == .closed
			if reason_length == 124 {
				assert wire.len == 0, 'rejecting a close reason must send no frame bytes'
			} else {
				header := if is_server { 2 } else { 6 }
				assert wire.len == header + 125
				assert wire[0] == 0x88
				assert wire[1] & 0x7f == 125
				assert wire[1] & 0x80 == if is_server { 0 } else { 0x80 }
				mut payload := []u8{len: 125}
				for i in 0 .. payload.len {
					payload[i] = if is_server {
						wire[header + i]
					} else {
						wire[header + i] ^ wire[2 + i % 4]
					}
				}
				assert payload[0] == 3
				assert payload[1] == 232
				assert payload[2..].bytestr() == reason
			}
			if _ := ws.close(1000, reason) {
				assert false, 'a repeated close must report the closed socket'
			} else {
				assert err.msg() == 'Socket already closed: 1000'
			}
			assert events.count == 1
		}
	}
}

fn frame_header_pair() !(&Client, &net.TcpConn) {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	mut sender := net.dial_tcp(listener.addr()!.str())!
	mut receiver := listener.accept()!
	sender.set_write_timeout(2 * time.second)
	receiver.set_read_timeout(2 * time.second)
	client := &Client{
		is_server:    true
		conn:         receiver
		client_state: ClientState{
			state: .open
		}
	}
	return client, sender
}

fn test_parse_frame_header_rejects_top_bit_64bit_length() ! {
	mut client, mut sender := frame_header_pair()!
	defer { sender.close() or {} }
	defer { client.conn.close() or {} }
	// binary frame, unmasked, 64-bit length with the top bit set. RFC 6455
	// requires that bit to be 0; with it set, int(payload_len) goes negative
	// and read_payload allocated a negative sized array
	sender.write([u8(0x82), 0x7F, 0x80, 0, 0, 0, 0, 0, 0, 0])!
	if _ := client.parse_frame_header() {
		assert false, 'a 64-bit length with the top bit set must be rejected'
	} else {
		assert err.msg() == 'websocket: noncanonical 64-bit frame length'
	}
}

fn test_parse_frame_header_short_frame_still_parses() ! {
	mut client, mut sender := frame_header_pair()!
	defer { sender.close() or {} }
	defer { client.conn.close() or {} }
	// a normal short binary frame, 'hi', must keep parsing
	sender.write([u8(0x82), 0x02, `h`, `i`])!
	frame := client.parse_frame_header()!
	assert frame.opcode == .binary_frame
	assert frame.payload_len == 2
	assert frame.has_mask == false
}

const length_header_mask = [u8(1), 2, 3, 4]

fn frame_length_header(length u64, masked bool) []u8 {
	mut wire := []u8{cap: 14}
	wire << u8(0x82)
	wire << if masked { u8(0xff) } else { u8(0x7f) }
	for shift := 56; shift >= 0; shift -= 8 {
		wire << u8(length >> shift)
	}
	if masked { wire << length_header_mask }
	return wire
}

fn test_parse_frame_header_rejects_length_above_int_range() ! {
	// With 64-bit ints the top-bit validation already covers this boundary.
	if u64(max_int) == u64(0x7fff_ffff_ffff_ffff) { return }
	for masked in [false, true] {
		mut client, mut sender := frame_header_pair()!
		defer { sender.close() or {} }
		defer { client.conn.close() or {} }
		wire := frame_length_header(u64(max_int) + 1, masked)
		assert sender.write(wire)! == wire.len
		if _ := client.parse_frame_header() {
			assert false, 'a payload larger than max_int must be rejected before allocation'
		} else {
			assert err.msg() == 'websocket: 64-bit frame length exceeds int range'
		}
	}
}

const frame_length_boundaries = [u64(65536), u64(max_int)]!

fn test_parse_frame_header_valid_64bit_length_and_int_boundary() ! {
	for masked in masking_modes {
		for length in frame_length_boundaries {
			mut client, mut sender := frame_header_pair()!
			defer { sender.close() or {} }
			defer { client.conn.close() or {} }
			wire := frame_length_header(length, masked)
			assert sender.write(wire)! == wire.len
			frame := client.parse_frame_header()!
			assert frame.opcode == .binary_frame
			assert frame.payload_len == int(length)
			assert frame.has_mask == masked
			if masked {
				assert frame.masking_key == [u8(1), 2, 3, 4]!
			}
		}
	}
}

const header_split_modes = [false, true]!
const sender_close_modes = [false, true]!
const header_test_mask = [u8(0x37), 0xfa, 0x21, 0x80]

fn header_test_frame(payload []u8, masked bool, opcode u8) []u8 {
	// Allow for the largest masked header.
	mut wire := []u8{cap: payload.len + 14}
	wire << opcode
	mask_bit := if masked { u8(0x80) } else { u8(0) }
	if payload.len < 126 {
		wire << (u8(payload.len) | mask_bit)
	} else if payload.len <= 65535 {
		wire << (u8(126) | mask_bit)
		wire << u8(payload.len >> 8)
		wire << u8(payload.len)
	} else {
		wire << (u8(127) | mask_bit)
		for shift := 56; shift >= 0; shift -= 8 {
			wire << u8(u64(payload.len) >> shift)
		}
	}
	if !masked {
		wire << payload
		return wire
	}
	wire << header_test_mask
	for i, byte in payload {
		wire << byte ^ header_test_mask[i % 4]
	}
	return wire
}

fn header_test_declared_frame(payload_len int, masked bool, opcode u8) []u8 {
	mut wire := []u8{cap: 14}
	wire << opcode
	mask_bit := if masked { u8(0x80) } else { u8(0) }
	if payload_len < 126 {
		wire << (u8(payload_len) | mask_bit)
	} else if payload_len <= 65535 {
		wire << [u8(126) | mask_bit, u8(payload_len >> 8), u8(payload_len)]
	} else {
		wire << (u8(127) | mask_bit)
		for shift := 56; shift >= 0; shift -= 8 {
			wire << u8(u64(payload_len) >> shift)
		}
	}
	if masked {
		wire << header_test_mask
	}
	return wire
}

fn header_test_assert_close_code(mut sender net.TcpConn, is_server bool, expected_code int) ! {
	wire := io.read_all(reader: sender)!
	assert wire.len >= 4
	assert wire[0] == 0x88
	close_is_masked := wire[1] & 0x80 != 0
	assert close_is_masked == !is_server
	header_len := if close_is_masked { 6 } else { 2 }
	payload_len := int(wire[1] & 0x7f)
	assert payload_len >= 2
	assert wire.len == header_len + payload_len
	mut status := [u8(0), 0]
	for i in 0 .. 2 {
		status[i] = wire[header_len + i]
		if close_is_masked {
			status[i] ^= wire[2 + i % 4]
		}
	}
	assert (int(status[0]) << 8 | int(status[1])) == expected_code
}

fn header_test_pair(masked bool) !(&Client, &net.TcpConn) {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	mut sender := net.dial_tcp(listener.addr()!.str())!
	mut receiver := listener.accept()!
	receiver.set_read_timeout(2 * time.second)
	sender.set_write_timeout(2 * time.second)
	client := &Client{
		is_server:    masked
		conn:         receiver
		client_state: ClientState{
			state: .open
		}
	}
	return client, sender
}

fn header_test_write(mut sender net.TcpConn, frames [][]u8, split_headers bool) ! {
	defer { sender.close() or {} }
	if !split_headers {
		mut wire_len := 0
		for frame in frames {
			wire_len += frame.len
		}
		mut wire := []u8{cap: wire_len}
		defer { unsafe { wire.free() } }
		for frame in frames {
			wire << frame
		}
		mut offset := 0
		for offset < wire.len {
			written := sender.write(wire[offset..])!
			if written <= 0 {
				return error('WebSocket test writer made no progress')
			}
			offset += written
		}
		return
	}
	for frame in frames {
		length_bytes := match frame[1] & 0x7f {
			126 { 2 }
			127 { 8 }
			else { 0 }
		}
		header_size := 2 + length_bytes + if frame[1] & 0x80 != 0 { 4 } else { 0 }
		for i in 0 .. header_size {
			written := sender.write(frame[i..i + 1])!
			if written != 1 {
				return error('expected a single header byte, wrote ${written}')
			}
		}
		mut offset := header_size
		for offset < frame.len {
			end := if offset + 8192 < frame.len { offset + 8192 } else { frame.len }
			written := sender.write(frame[offset..end])!
			if written <= 0 {
				return error('WebSocket test writer made no progress')
			}
			offset += written
		}
	}
}

// TCP may coalesce the single-byte writes. Limit reads to one byte through
// the header and keep payload reads from consuming the next frame's header.
struct SplitHeaderTransport {
	payload_len int
mut:
	conn      &net.TcpConn
	remaining int
}

fn (mut t SplitHeaderTransport) read(mut buf []u8) !int {
	limit := if t.remaining > t.payload_len { 1 } else { t.remaining }
	size := if limit < buf.len { limit } else { buf.len }
	n := t.conn.read_ptr(buf.data, size)!
	t.remaining -= n
	return n
}

fn (mut t SplitHeaderTransport) write(buf []u8) !int {
	return t.conn.write(buf)
}

fn (mut t SplitHeaderTransport) close() ! {
	t.conn.close()!
}

fn test_server_rejects_unmasked_client_frames() ! {
	for opcode in [u8(0x81), 0x89] {
		mut client, mut sender := header_test_pair(true)!
		defer { sender.close() or {} }
		sender.write(header_test_frame('hi'.bytes(), false, opcode))!
		if _ := client.read_next_message() {
			assert false, 'unmasked client frame was delivered'
		}
		assert client.get_state() == .closed
		header_test_assert_close_code(mut sender, true, 1002)!
	}
}

fn test_server_rejects_unmasked_frame_before_reading_extended_length() ! {
	// A valid 64-bit length that exceeds the range of a 32-bit int.
	header := frame_length_header(u64(max_i32) + 1, false)
	for n in [2, header.len] {
		mut ws, mut peer := header_test_pair(true)!
		defer { peer.close() or {} }
		peer.set_read_timeout(2 * time.second)
		assert peer.write(header[..n])! == n
		ws.listen()!
		header_test_assert_close_code(mut peer, true, 1002)!
	}
}

fn test_header_reads_with_split_and_coalesced_frames() ! {
	lengths := [0, 1, 124, 125, 126, 127, 255, 256, 65535, 65536, 0, 1]!
	mut expected := [][]u8{cap: lengths.len}
	for length in lengths {
		expected << []u8{len: length, init: u8((index * 31 + 7) % 251)}
	}
	for masked in masking_modes {
		mut frames := [][]u8{cap: lengths.len}
		for payload in expected {
			frames << header_test_frame(payload, masked, 0x82)
		}
		for split_headers in header_split_modes {
			mut client, mut sender := header_test_pair(masked)!
			mut writer := spawn header_test_write(mut sender, frames, split_headers)
			for i, payload in expected {
				if split_headers {
					client.transport = &SplitHeaderTransport{
						conn:        client.conn
						remaining:   frames[i].len
						payload_len: payload.len
					}
				}
				message := client.read_next_message()!
				assert message.opcode == .binary_frame
				assert message.payload == payload
			}
			writer.wait()!
			client.conn.close()!
		}
	}
}

fn test_header_reads_with_fragmented_text_and_empty_control_frames() ! {
	payload := fixture_bytes('hello 世界 🌍')
	for masked in masking_modes {
		// Split inside a UTF-8 code point, with an empty ping and continuation in between.
		frames := [header_test_frame(payload[..7], masked, 0x01),
			header_test_frame([]u8{}, masked, 0x89), header_test_frame([]u8{}, masked, 0x00),
			header_test_frame(payload[7..], masked, 0x80), header_test_frame([u8(42)], masked, 0x82)]
		mut client, mut sender := header_test_pair(masked)!
		mut writer := spawn header_test_write(mut sender, frames, false)
		ping := client.read_next_message()!
		assert ping.opcode == .ping
		assert ping.payload.len == 0
		message := client.read_next_message()!
		assert message.opcode == .text_frame
		assert message.payload == payload
		next := client.read_next_message()!
		assert next.opcode == .binary_frame
		assert next.payload == [u8(42)]
		writer.wait()!
		client.conn.close()!
	}
}

fn test_header_reads_propagate_eof_and_timeouts_in_each_field() ! {
	// Partial base header, 16/64-bit length, and each form of masking key.
	for partial in [[u8(0x82)], [u8(0x82), 126, 0], [u8(0x82), 127, 0, 0, 0], [u8(0x82), 0x80,
		1, 2], [u8(0x82), 0xfe, 0, 126, 1, 2], [u8(0x82), 0xff, 0, 0, 0, 0, 0, 1, 0, 0, 1, 2]]! {
		for close_sender in sender_close_modes {
			mut client, mut sender := header_test_pair(partial.len > 1 && partial[1] & 0x80 != 0)!
			written := sender.write(partial)!
			assert written == partial.len
			if close_sender {
				sender.close()!
			} else {
				// Start the short timeout only once the partial header is readable.
				client.conn.wait_for_read()!
				client.conn.set_read_timeout(10 * time.millisecond)
			}
			mut failed := false
			mut error_code := 0
			client.parse_frame_header() or {
				if close_sender {
					assert err is io.Eof
				}
				error_code = err.code()
				failed = true
			}
			client.conn.close()!
			if !close_sender {
				sender.close()!
			}
			assert failed, 'Partial header must propagate EOF or timeout'
			if !close_sender {
				assert error_code == net.err_timed_out_code
			}
		}
	}
}

fn test_buffered_reader_retains_coalesced_frames_and_zero_length_reads() ! {
	mut client, mut sender := header_test_pair(true)!
	defer { client.conn.close() or {} }
	defer { sender.close() or {} }
	first := header_test_frame(fixture_bytes('one'), true, 0x81)
	second := header_test_frame(fixture_bytes('two'), true, 0x81)
	mut wire := []u8{cap: first.len + second.len}
	wire << first
	wire << second
	assert sender.write(wire)! == wire.len
	assert client.read_next_message()!.payload.bytestr() == 'one'
	// No syscall or buffer consumption for an empty request.
	before := client.read_start
	mut byte := u8(0)
	assert client.socket_read_ptr(&byte, 0)! == 0
	assert client.read_start == before
	assert client.read_next_message()!.payload.bytestr() == 'two'
}

fn test_client_and_server_options_set_message_limit() ! {
	mut client := new_client('ws://127.0.0.1/', ClientOpt{ max_message_bytes: 42 })!
	assert client.max_message_bytes == 42
	client.free()

	mut server := new_server(.ip, 0, '/', ServerOpt{ max_message_bytes: 24 })
	assert server.max_message_bytes == 24
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	server.ls = listener
	mut peer := net.dial_tcp(listener.addr()!.str())!
	mut accepted := server.accept_new_client()!
	assert accepted.max_message_bytes == 24
	accepted.conn.close()!
	peer.close()!
	listener.close()!
}

fn test_reader_rejects_declared_oversize_before_payload_and_sends_1009() ! {
	for is_server in server_modes {
		mut client, mut sender := header_test_pair(is_server)!
		header := header_test_declared_frame(default_max_message_bytes + 1, is_server, 0x82)
		assert sender.write(header)! == header.len
		if _ := client.read_next_message() {
			assert false, 'oversized message must be rejected from its header'
		} else {
			assert err.msg().contains('configured size limit')
		}
		header_test_assert_close_code(mut sender, is_server, 1009)!
		sender.close()!
	}
}

fn test_reader_releases_payload_buffer_when_peer_closes_mid_frame() ! {
	limit := 1024 * 1024
	mut wire := header_test_declared_frame(limit, true, 0x82)
	wire << u8(0)
	for _ in 0 .. 8 {
		mut client, mut sender := header_test_pair(true)!
		client.max_message_bytes = limit
		assert sender.write(wire)! == wire.len
		sender.close()!
		mut failed := false
		if _ := client.read_next_message() {
			assert false, 'incomplete payload must fail'
		} else {
			failed = true
		}
		assert failed, 'incomplete payload must fail after a partial read'
		client.conn.close()!
	}
}

fn test_reader_releases_fragment_buffers_after_invalid_text() ! {
	mut client, mut sender := header_test_pair(true)!
	client.max_message_bytes = 5
	first := header_test_frame([u8(0xc3)], true, 0x01)
	last := header_test_frame([u8(`(`)], true, 0x80)
	assert sender.write(first)! == first.len
	assert sender.write(last)! == last.len
	if _ := client.read_next_message() {
		assert false, 'invalid fragmented text must fail UTF-8 validation'
	} else {
		assert err.msg().contains('malformed utf8 payload')
	}
	header_test_assert_close_code(mut sender, true, 1007)!
	sender.close()!
}

fn test_reader_rejects_invalid_fragment_sequences() ! {
	for is_server in server_modes {
		for invalid_sequence in 0 .. 2 {
			mut client, mut sender := header_test_pair(is_server)!
			// At most two one-byte frames with six-byte masked headers.
			mut frames := []u8{cap: 2 * (6 + 1)}
			if invalid_sequence == 0 {
				// A final continuation without an open fragmented message.
				frames << header_test_frame([]u8{}, is_server, 0x80)
			} else {
				// A new data frame cannot interrupt an open fragmented message.
				frames << header_test_frame([u8(`a`)], is_server, 0x01)
				frames << header_test_frame([u8(`b`)], is_server, 0x81)
			}
			assert sender.write(frames)! == frames.len
			if _ := client.read_next_message() {
				assert false, 'invalid fragmented message sequence must fail'
			} else {
				assert err.msg().contains('continuation') || err.msg().contains('fragmented message')
			}
			header_test_assert_close_code(mut sender, is_server, 1002)!
			sender.close()!
		}
	}
}

fn test_reader_limits_fragmented_message_and_allows_interleaved_control() ! {
	mut client, mut sender := header_test_pair(true)!
	client.max_message_bytes = 5
	first := header_test_frame(fixture_bytes('abc'), true, 0x01)
	assert sender.write(first)! == first.len
	oversized_continuation := header_test_declared_frame(3, true, 0x80)
	assert sender.write(oversized_continuation)! == oversized_continuation.len
	if _ := client.read_next_message() {
		assert false, 'aggregate fragment size must be rejected before payload read'
	} else {
		assert err.msg().contains('configured size limit')
	}
	header_test_assert_close_code(mut sender, true, 1009)!
	sender.close()!

	mut valid_client, mut valid_sender := header_test_pair(true)!
	valid_client.max_message_bytes = 5
	frames := [header_test_frame(fixture_bytes('ab'), true, 0x01),
		header_test_frame(fixture_bytes('cd'), true, 0x00),
		header_test_frame([]u8{len: 125, init: 7}, true, 0x89),
		header_test_frame(fixture_bytes('e'), true, 0x80)]
	mut writer := spawn header_test_write(mut valid_sender, frames, false)
	ping := valid_client.read_next_message()!
	assert ping.opcode == .ping
	assert ping.payload == []u8{len: 125, init: 7}
	assert valid_client.fragments.len == 1
	assert valid_client.fragments[0].data.bytestr() == 'abcd'
	message := valid_client.read_next_message()!
	assert message.opcode == .text_frame
	assert message.payload.bytestr() == 'abcde'
	writer.wait()!
	valid_client.conn.close()!
}

fn test_reader_keeps_empty_fragment_metadata_bounded() ! {
	mut client, mut sender := header_test_pair(true)!
	client.max_message_bytes = 1
	ping_frame := header_test_frame([]u8{}, true, 0x89)
	continuation := header_test_frame([]u8{}, true, 0x00)
	mut frames := [][]u8{cap: 3 + 2 * 256}
	frames << header_test_frame([]u8{}, true, 0x01)
	frames << ping_frame
	for _ in 0 .. 256 {
		frames << continuation
		frames << ping_frame
	}
	frames << header_test_frame([]u8{}, true, 0x80)
	mut writer := spawn header_test_write(mut sender, frames, false)
	for _ in 0 .. 257 {
		ping := client.read_next_message()!
		assert ping.opcode == .ping
		assert client.fragments.len == 1
		assert client.fragments[0].data.len == 0
	}
	message := client.read_next_message()!
	assert message.opcode == .text_frame
	assert message.payload.len == 0
	assert client.fragments.len == 0
	writer.wait()!
	client.conn.close()!
}

fn test_fragment_append_grows_and_clears_noslices_flag() {
	mut fragment := Fragment{
		data:   []u8{len: 4, init: 65}
		opcode: .binary_frame
	}
	fragment.append_payload([u8(66)])
	assert fragment.data.len == 5
	for i in 0 .. 4 {
		assert fragment.data[i] == 65
	}
	assert fragment.data[4] == 66
	assert fragment.data.cap > 4
	assert !fragment.data.flags.has(.noslices)
	unsafe { fragment.data.free() }
}

fn test_reader_preserves_many_grown_fragment_messages() ! {
	mut client, mut sender := header_test_pair(true) or { return error('pair failed: ${err}') }
	defer { client.conn.close() or {} }
	mut frames := [][]u8{cap: 256 * 3}
	for i in 0 .. 256 {
		first := []u8{len: 2, init: u8(i)}
		single := first[..1]
		frames << header_test_frame(first, true, 0x02)
		frames << header_test_frame(single, true, 0x00)
		frames << header_test_frame(single, true, 0x80)
		unsafe { first.free() }
	}
	mut writer := spawn header_test_write(mut sender, frames, false)
	mut fragment_capacity := 0
	for i in 0 .. 256 {
		message := client.read_next_message()!
		assert message.opcode == .binary_frame
		assert message.payload.len == 4
		if i == 0 {
			fragment_capacity = client.fragments.cap
			assert fragment_capacity > 0
		} else {
			assert client.fragments.cap == fragment_capacity
		}
		for j in 0 .. 4 {
			assert message.payload[j] == u8(i)
		}
		assert client.fragments.len == 0
		unsafe { message.payload.free() }
	}
	writer.wait()!
	for frame in frames {
		unsafe { frame.free() }
	}
	unsafe { frames.free() }
}

fn ownership_write(mut client Client, values [][]u8) {
	for value in values {
		client.write(value, .binary_frame) or { panic(err) }
	}
}

fn test_received_payloads_remain_owned_after_later_reads() ! {
	for server in server_modes {
		mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
		mut tcp := net.dial_tcp(listener.addr()!.str())!
		mut accepted := listener.accept()!
		listener.close()!
		tcp.set_write_timeout(2 * time.second)
		accepted.set_read_timeout(2 * time.second)
		mut sender := &Client{ conn: tcp, is_server: server, client_state: ClientState{ state: .open } }
		mut receiver := &Client{ conn: accepted, is_server: !server, client_state: ClientState{ state: .open } }
		lengths := [0, 125, 126, 65535, 65536, 3]!
		mut values := [][]u8{cap: lengths.len}
		for length in lengths {
			values << []u8{len: length, init: u8(index % 253)}
		}
		mut writer := spawn ownership_write(mut sender, values)
		mut received := []Message{cap: values.len}
		for _ in values { received << receiver.read_next_message()! }
		writer.wait()
		for i, message in received {
			assert message.payload == values[i]
			unsafe { message.free() }
		}
		sender.conn.close()!
		receiver.conn.close()!
	}
}

fn batch_pair(server bool) !(&Client, &Client) {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	mut sender := net.dial_tcp(listener.addr()!.str())!
	mut receiver := listener.accept()!
	sender.set_write_timeout(2 * time.second)
	receiver.set_read_timeout(2 * time.second)
	return &Client{ is_server: server, conn: sender, client_state: ClientState{ state: .open } }, &Client{ is_server: !server, conn: receiver, client_state: ClientState{ state: .open } }
}

fn send_batch(mut client Client, messages []Message) !int {
	return client.write_messages(messages)
}

const batch_payload_lengths = [0, 125, 126, 65535, 65536]!
const batch_server_modes = [true, false]!

fn test_batch_preserves_messages_and_length_boundaries() ! {
	mut messages := []Message{cap: 6}
	for length in batch_payload_lengths {
		messages << Message{ opcode: .binary_frame, payload: []u8{len: length, init: u8(index % 251)} }
	}
	messages << Message{ opcode: .ping, payload: fixture_bytes('probe') }
	for server in batch_server_modes {
		mut sender, mut receiver := batch_pair(server)!
		mut writer := spawn send_batch(mut sender, messages)
		for expected in messages {
			actual := receiver.read_next_message()!
			assert actual.opcode == expected.opcode
			assert actual.payload == expected.payload
		}
		assert writer.wait()! > 131000
		assert sender.write_messages([])! == 0
		sender.conn.close()!
		receiver.conn.close()!
	}
}

fn test_concurrent_batches_never_interleave_frames() ! {
	mut sender, mut receiver := batch_pair(true)!
	mut writers := []thread{cap: 4}
	for i in 0 .. 4 {
		block := []u8{len: 4096, init: u8(i)}
		messages := [Message{ opcode: .binary_frame, payload: block.repeat(32) }]
		writers << spawn assert_send_batch(mut sender, messages)
	}
	mut seen := []u8{cap: 4}
	for _ in 0 .. 4 {
		message := receiver.read_next_message()!
		assert message.payload.len == 131072
		value := message.payload[0]
		assert message.payload.all(it == value)
		assert value !in seen
		seen << value
	}
	writers.wait()
	sender.conn.close()!
	receiver.conn.close()!
}

fn assert_send_batch(mut client Client, messages []Message) {
	assert client.write_messages(messages) or { panic(err) } == 131082
}

fn test_batch_rejects_close_frames_before_sending_any_message() ! {
	close_message := Message{
		opcode: .close
	}
	data_message := Message{
		opcode:  .text_frame
		payload: fixture_bytes('batch data')
	}
	for server in batch_server_modes {
		for messages in [[close_message], [close_message, data_message], [data_message, close_message],
			[data_message, close_message, data_message]]! {
			mut sender, mut receiver := batch_pair(server)!
			defer {
				sender.conn.close() or {}
				receiver.conn.close() or {}
			}
			if _ := sender.write_messages(messages) {
				assert false, 'a batch containing a close frame must be rejected'
			} else {
				assert err.msg() == 'close frames cannot be batched; use close() instead'
			}
			assert sender.get_state() == .open
			// This must be the first received frame: even data preceding the rejected
			// close frame must not escape from the batch validation pass.
			assert sender.write_string('still open')! > 0
			actual := receiver.read_next_message()!
			assert actual.opcode == .text_frame
			assert actual.payload.bytestr() == 'still open'
		}
	}
}

// Frames can be written from several threads, so the helpers that generate masking
// keys, handshake nonces and client ids (`new_client`) must not share the global `rand` generator.
// Run with `v -race test` to check for data races.

const race_iterations = 2000

fn make_random_values(results chan int) {
	mut n := 0
	for _ in 0 .. race_iterations {
		if (create_masking_key() or { []u8{} }).len == 4 {
			n++
		}
		if (get_nonce(16) or { '' }).len == 16 {
			n++
		}
		c := new_client('ws://127.0.0.1:1') or { continue }
		if c.id.len == 36 {
			n++
		}
	}
	results <- n
}

fn test_random_helpers_are_thread_safe() {
	results := chan int{cap: 4}
	mut threads := []thread{cap: 4}
	for _ in 0 .. 4 {
		threads << spawn make_random_values(results)
	}
	threads.wait()
	for _ in 0 .. 4 {
		n := <-results
		assert n == race_iterations * 3
	}
}

fn test_new_uuid_v4_format() ! {
	id := new_uuid_v4()!
	assert id.len == 36
	assert id[8] == `-` && id[13] == `-` && id[18] == `-` && id[23] == `-`
	assert id[14] == `4`
	assert id[19] in [`8`, `9`, `a`, `b`]
	assert new_uuid_v4()! != id
}

fn test_get_nonce_length_and_charset() ! {
	n := get_nonce(16)!
	assert n.len == 16
	for c in n {
		assert c.is_alnum()
	}
}

// test_parse_client_handshake_rejects_colon_less_header checks that a header
// line without a colon is rejected with an error instead of panicking on
// keys[1]. Such bytes arrive straight off the socket, so indexing without a
// length check is a remote denial of service.
// See https://github.com/vlang/v/issues/30168
fn test_parse_client_handshake_rejects_colon_less_header() {
	mut s := new_server(.ip, 0, '')
	mut c := Client{}
	bad := 'GET / HTTP/1.1\r\nHost: x\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key\r\n\r\n'
	if _, _ := s.parse_client_handshake(bad, mut c) {
		assert false, 'server must reject a colon-less header line'
	}
	// a well-formed handshake still parses
	good := 'GET / HTTP/1.1\r\nHost: x\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: 13\r\n\r\n'
	_, _ := s.parse_client_handshake(good, mut c) or {
		assert false, 'server must accept a well-formed handshake: ${err}'
		return
	}
}

fn test_handshake_empty_and_malformed_unknown_headers_return_errors() {
	mut s := new_server(.ip, 0, '')
	mut c := Client{}
	if _, _ := s.parse_client_handshake('', mut c) {
		assert false
	}
	mut ws := Client{}
	if _ := ws.check_handshake_response('', 'key') {
		assert false
	}
	for header in ['X-Unknown', ': unnamed'] {
		request := 'GET / HTTP/1.1\r\n${header}\r\n\r\n'
		if _, _ := s.parse_client_handshake(request, mut c) {
			assert false
		} else {
			assert err.code() == 9
		}
		response := 'HTTP/1.1 101 Switching Protocols\r\n${header}\r\n\r\n'
		if _ := ws.check_handshake_response(response, 'key') {
			assert false
		} else {
			assert err.code() == 9
		}
	}
}

fn test_handshake_preserves_colons_in_values() ! {
	mut s := new_server(.ip, 0, '')
	mut c := Client{}
	key := 'dGhlIHNhbXBsZSBub25jZQ=='
	challenge := create_key_challenge_response(key)!
	request := 'GET / HTTP/1.1\r\nHost: localhost:8080\r\nX-URL: https://example.com:443/path\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: ${key}\r\nSec-WebSocket-Version: 13\r\n\r\n'
	_, client := s.parse_client_handshake(request, mut c)!
	assert client.client_key == key
	mut ws := Client{}
	response := 'HTTP/1.1 101 Switching Protocols\r\nX-URL: https://example.com:443/path\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept: ${challenge}\r\n\r\n'
	ws.check_handshake_response(response, key)!
}

// test_check_handshake_response_rejects_colon_less_header is the client-side
// mirror: a response line without a colon must error, not panic on keys[1].
fn test_check_handshake_response_rejects_colon_less_header() {
	seckey := 'dGhlIHNhbXBsZSBub25jZQ=='
	challenge := create_key_challenge_response(seckey)!
	mut ws := Client{}
	bad := 'HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept\r\n\r\n'
	if _ := ws.check_handshake_response(bad, seckey) {
		assert false, 'client must reject a colon-less header line'
	}
	// a well-formed response still validates
	mut ws2 := Client{}
	good := 'HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept: ${challenge}\r\n\r\n'
	ws2.check_handshake_response(good, seckey) or {
		assert false, 'client must accept a well-formed response: ${err}'
		return
	}
}

fn handshake_test_pair() !(&Client, &net.TcpConn) {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	mut sender := net.dial_tcp(listener.addr()!.str())!
	mut receiver := listener.accept()!
	receiver.set_read_timeout(2 * time.second)
	sender.set_write_timeout(2 * time.second)
	client := &Client{
		is_server:    true
		conn:         receiver
		client_state: ClientState{
			state: .open
		}
	}
	return client, sender
}

fn handshake_test_write(mut sender net.TcpConn, wire []u8) ! {
	mut offset := 0
	for offset < wire.len {
		offset += sender.write(wire[offset..])!
	}
}

// Browsers behind proxies such as Cloudflare and nginx send upgrade requests
// over 1 KiB. Reading must not stop early and leave header bytes to the frame
// parser, which would reject them as a frame with reserved bits set.
fn test_read_handshake_str_reads_requests_longer_than_1_kib() ! {
	line_value := 'a'.repeat(60)
	mut lines := []string{cap: 30}
	for i in 0 .. 30 {
		lines << 'X-Padding-${i}: ${line_value}\r\n'
	}
	padding := lines.join('')
	request := 'GET /?token=abc HTTP/1.1\r\nHost: localhost\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: 13\r\n${padding}\r\n'
	assert request.len > 2048
	payload := fixture_bytes('hello')
	mut wire := request.bytes()
	wire << [u8(0x81), u8(0x80 | payload.len)]
	wire << header_test_mask
	for i, b in payload {
		wire << b ^ header_test_mask[i % 4]
	}
	mut client, mut sender := handshake_test_pair()!
	defer {
		sender.close() or {}
		client.conn.close() or {}
	}
	handshake_test_write(mut sender, wire)!
	handshake := client.read_handshake_str()!
	assert handshake == request
	mut s := new_server(.ip, 0, '')
	_, server_client := s.parse_client_handshake(handshake, mut client)!
	assert server_client.resource_name == '/?token=abc'
	message := client.read_next_message()!
	assert message.opcode == .text_frame
	assert message.payload == payload
}

fn test_read_handshake_str_rejects_unterminated_oversized_handshake() ! {
	mut client, mut sender := handshake_test_pair()!
	defer {
		sender.close() or {}
		client.conn.close() or {}
	}
	spawn handshake_test_write(mut sender, ('GET / HTTP/1.1\r\n' +
		'X-Padding: a\r\n'.repeat(max_handshake_len / 14 + 1)).bytes())
	if _ := client.read_handshake_str() {
		assert false, 'an unterminated handshake over the limit must be rejected'
	} else {
		assert err.code() == 10
	}
}

// See https://github.com/vlang/v/issues/32371

// start_listening starts `s` on its own thread and returns the port that it listens on.
fn start_listening(mut s Server) !int {
	spawn fn [mut s] () {
		s.listen() or { panic('websocket server could not listen, err: ${err}') }
	}()
	timer := time.new_stopwatch()
	mut delay := time.millisecond
	for s.get_state() != .open {
		if timer.elapsed() >= 3 * time.second {
			return error('websocket server did not start on ${s.listen_address()}')
		}
		time.sleep(delay)
		delay = 10 * time.millisecond
	}
	addr := s.ls.addr()!
	return int(addr.port()!)
}

fn answers(address string) bool {
	mut conn := net.dial_tcp(address) or { return false }
	conn.close() or {}
	return true
}

// has_address reports whether `ip` is an address of this machine, by binding it:
// the bind fails at once where it is not.
fn has_address(ip string) bool {
	mut l := net.listen_tcp(.ip, '${ip}:0') or { return false }
	l.close() or {}
	return true
}

fn test_listen_address() {
	assert new_server(.ip, 30000, '').listen_address() == ':30000'
	assert new_server(.ip, 30000, '', host: '127.0.0.1').listen_address() == '127.0.0.1:30000'
	assert new_server(.ip, 30000, '', host: 'localhost').listen_address() == 'localhost:30000'
	assert new_server(.ip6, 30000, '', host: '::1').listen_address() == '[::1]:30000'
	assert new_server(.ip6, 30000, '', host: '[::1]').listen_address() == '[::1]:30000'
}

// test_host_limits_the_server_to_that_address starts one server without `host` and one with
// `host: '127.0.0.1'`. Both must answer on 127.0.0.1. Where 127.0.0.2 is also an address of
// this machine (the whole 127.0.0.0/8 block is the loopback on Linux and Windows), the server
// without `host` must answer there too, and the one limited to 127.0.0.1 must not.
// Where 127.0.0.2 is not an address of this machine (macOS and the BSDs configure 127.0.0.1
// alone), there is no second address to ask on, and that half is not judged.
fn test_host_limits_the_server_to_that_address() ! {
	mut everywhere := new_server(.ip, 0, '')
	everywhere_port := start_listening(mut everywhere)!
	mut local_only := new_server(.ip, 0, '', host: '127.0.0.1')
	local_port := start_listening(mut local_only)!
	assert answers('127.0.0.1:${everywhere_port}')
	assert answers('127.0.0.1:${local_port}')
	if !has_address('127.0.0.2') {
		eprintln('> 127.0.0.2 is not an address of this machine: the other-address half is not judged')
		return
	}
	assert answers('127.0.0.2:${everywhere_port}'), 'a server without host did not answer on 127.0.0.2'
	assert !answers('127.0.0.2:${local_port}'), 'a server with host: 127.0.0.1 answered on 127.0.0.2'
}

struct LifecycleClose {
	code   int
	reason string
	state  State
}

fn lifecycle_pair() !(&Client, &net.TcpConn) {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	mut peer := net.dial_tcp(listener.addr()!.str())!
	mut socket := listener.accept()!
	peer.set_read_timeout(2 * time.second)
	peer.set_write_timeout(2 * time.second)
	socket.set_read_timeout(net.infinite_timeout)
	socket.set_write_timeout(2 * time.second)
	return &Client{
		conn:         socket
		client_state: ClientState{ state: .open }
	}, peer
}

fn lifecycle_events(mut ws Client) chan LifecycleClose {
	events := chan LifecycleClose{cap: 4}
	ws.on_close(fn [events] (mut client Client, code int, reason string) ! {
		events <- LifecycleClose{ code: code, reason: reason.clone(), state: client.get_state() }
	})
	return events
}

fn lifecycle_event(events chan LifecycleClose) !LifecycleClose {
	select {
		event := <-events {
			return event
		}
		3 * time.second {
			return error('timed out waiting for close event')
		}
	}
	return error('missing close event')
}

fn lifecycle_wait(events chan bool) ! {
	select {
		_ := <-events {
		}
		3 * time.second {
			return error('timed out waiting for listener')
		}
	}
}

fn lifecycle_listen(mut ws Client) chan bool {
	done := chan bool{cap: 1}
	spawn fn [mut ws, done] () {
		ws.listen() or {}
		done <- true
	}()
	return done
}

fn lifecycle_assert_no_more_events(events chan LifecycleClose) {
	select {
		event := <-events {
			assert false, 'duplicate close: ${event.code}'
		}
		else {
		}
	}
}

fn test_peer_close_preserves_code_and_reason_once() ! {
	mut ws, mut peer := lifecycle_pair()!
	defer { peer.close() or {} }
	events := lifecycle_events(mut ws)
	peer.write([u8(0x88), 5, 0x0f, 0xa0, `b`, `y`, `e`])!
	ws.listen()!
	event := lifecycle_event(events)!
	assert event.code == 4000
	assert event.reason == 'bye'
	assert event.state == .closed
	lifecycle_assert_no_more_events(events)
}

fn test_peer_disconnect_without_close_frame_is_abnormal() ! {
	mut ws, mut peer := lifecycle_pair()!
	events := lifecycle_events(mut ws)
	peer.close()!
	ws.listen() or {}
	event := lifecycle_event(events)!
	assert event.code == 1006
	assert event.state == .closed
	lifecycle_assert_no_more_events(events)
}

fn test_close_wakes_listener_while_peer_stays_open() ! {
	mut ws, mut peer := lifecycle_pair()!
	defer { peer.close() or {} }
	events := lifecycle_events(mut ws)
	ready := chan bool{cap: 1}
	ws.on_message(fn [ready] (mut client Client, message &Message) ! {
		ready <- true
	})
	done := lifecycle_listen(mut ws)
	peer.write([u8(0x81), 1, `x`])!
	lifecycle_wait(ready)!
	ws.close(4001, 'local close')!
	lifecycle_wait(done)!
	event := lifecycle_event(events)!
	assert event.code == 4001
	assert event.reason == 'local close'
	assert event.state == .closed
	lifecycle_assert_no_more_events(events)
}

fn test_close_preserves_reader_fragments_until_callback_returns() ! {
	mut ws, mut peer := lifecycle_pair()!
	defer { peer.close() or {} }
	events := lifecycle_events(mut ws)
	ready := chan bool{cap: 1}
	release := chan bool{cap: 1}
	ws.on_message(fn [ready, release] (mut client Client, message &Message) ! {
		assert message.opcode == .pong
		assert client.fragments.len == 1
		ready <- true
		lifecycle_wait(release)!
		assert client.fragments.len == 1
		assert client.fragments[0].data.bytestr() == 'part'
	})
	done := lifecycle_listen(mut ws)
	// A control frame interrupts reassembly without consuming its fragments.
	peer.write([u8(0x01), 4, `p`, `a`, `r`, `t`, 0x8a, 1, `x`])!
	lifecycle_wait(ready)!
	ws.close(1000, 'stop reader')!
	still_owned := rlock ws.client_state {
		!ws.client_state.transport_closed
	}
	assert still_owned
	assert ws.get_state() == .closing
	// The descriptor is shut down but remains open until the reader leaves.
	ws.conn.addr()!
	release <- true
	lifecycle_wait(done)!
	assert ws.fragments.len == 0
	assert !ws.has_socket()
	assert lifecycle_event(events)!.code == 1000
	lifecycle_assert_no_more_events(events)
}

fn test_concurrent_close_requests_emit_one_event() ! {
	mut ws, mut peer := lifecycle_pair()!
	defer { peer.close() or {} }
	events := lifecycle_events(mut ws)
	ready := chan bool{cap: 1}
	ws.on_message(fn [ready] (mut client Client, message &Message) ! { ready <- true })
	done := lifecycle_listen(mut ws)
	peer.write([u8(0x81), 1, `x`])!
	lifecycle_wait(ready)!
	mut closers := []thread{cap: 2}
	for code in [4001, 4002] {
		closers << spawn fn [mut ws, code] () { ws.close(code, 'racing close') or {} }()
	}
	closers.wait()
	lifecycle_wait(done)!
	event := lifecycle_event(events)!
	assert event.code in [4001, 4002]
	assert event.state == .closed
	lifecycle_assert_no_more_events(events)
}

fn test_plain_client_reset_keeps_tls_uninitialized() ! {
	mut client := new_client('ws://127.0.0.1:1')!
	defer { client.dispose() }
	assert !client.is_ssl
	assert isnil(client.ssl_conn)
	client.reset_state()!
	assert isnil(client.ssl_conn)
}

fn test_accepted_plain_client_close_keeps_tls_uninitialized() ! {
	mut server := new_server(.ip, 0, '')
	server.ls = net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { server.ls.close() or {} }
	mut peer := net.dial_tcp(server.ls.addr()!.str())!
	defer { peer.close() or {} }
	mut client := server.accept_new_client()!
	defer { client.dispose() }
	assert client.is_server
	assert !client.is_ssl
	assert isnil(client.ssl_conn)
	client.close(1000, 'done')!
	assert client.get_state() == .closed
	assert isnil(client.ssl_conn)
}

fn test_tls_client_reset_initializes_reconnect_context() ! {
	mut client := new_client('wss://127.0.0.1:1')!
	defer { client.dispose() }
	assert client.is_ssl
	assert !isnil(client.ssl_conn)
	previous := client.ssl_conn
	client.ssl_conn.shutdown() or {}
	client.reset_state()!
	assert !isnil(client.ssl_conn)
	assert client.ssl_conn != previous
}

fn check_listener_close_code(code int, expected int) ! {
	for is_server in [false, true] {
		mut ws, mut peer := header_test_pair(is_server)!
		defer { peer.close() or {} }
		peer.set_read_timeout(2 * time.second)
		events := lifecycle_events(mut ws)
		payload := [u8(code >> 8), u8(code), `b`, `y`, `e`]
		peer.write(header_test_frame(payload, is_server, 0x88))!
		ws.listen() or {
			assert expected == 1002
			assert err.msg() == 'invalid close code: ${code}'
		}
		event := lifecycle_event(events)!
		assert event.code == expected, 'code ${code}, server ${is_server}'
		if expected == code {
			assert event.reason == 'bye'
		}
		header_test_assert_close_code(mut peer, is_server, expected)!
	}
}

fn test_listener_preserves_registered_and_application_close_codes() ! {
	for code in [1014, 3000, 4999] {
		check_listener_close_code(code, code)!
	}
}

fn test_listener_rejects_reserved_and_unassigned_close_codes() ! {
	for code in [500, 2500, 1004, 1005, 1006, 1015, 1016, 2999, 5000] {
		check_listener_close_code(code, 1002)!
	}
}

fn test_listener_route_matches_path_and_preserves_query() ! {
	for route in ['', '/chat', '/other'] {
		mut s := new_server(.ip, 0, route)
		mut c, mut sender := handshake_test_pair()!
		defer {
			c.shutdown_socket() or {}
			sender.close() or {}
		}
		sender.set_read_timeout(2 * time.second)
		request := 'GET /chat?room=1 HTTP/1.1\r\nHost: x\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: 13\r\n\r\n'
		handshake_test_write(mut sender, request.bytes())!
		if response, client := s.handle_server_handshake(mut c) {
			assert route != '/other'
			assert response.starts_with('HTTP/1.1 101 ')
			assert client.resource_name == '/chat?room=1'
		} else {
			assert route == '/other'
			assert err.code() == 404
			assert sender.read_line().trim_space() == 'HTTP/1.1 404 Not Found'
		}
	}
}

fn test_accept_backoff_is_bounded() {
	mut delay := time.Duration(0)
	for ms in [5, 10, 20, 40, 80, 160, 200, 200] {
		delay = accept_backoff(delay)
		assert delay == ms * time.millisecond
	}
}

fn test_handshake_requires_each_header() ! {
	mut s := new_server(.ip, 0, '')
	mut c, mut sender := handshake_test_pair()!
	defer {
		c.shutdown_socket() or {}
		sender.close() or {}
	}
	sender.set_read_timeout(2 * time.second)
	headers := 'Upgrade: websocket\r\nConnection: Upgrade\r\nUpgrade: websocket\r\n'
	request := 'GET / HTTP/1.1\r\nHost: x\r\nSec-WebSocket-Version: 13\r\n${headers}\r\n'
	handshake_test_write(mut sender, request.bytes())!
	if _, _ := s.handle_server_handshake(mut c) {
		assert false, 'missing Sec-WebSocket-Key'
	} else {
		assert err.code() == 4
	}
	mut buf := []u8{len: 1}
	if _ := sender.read(mut buf) {
		assert false, 'expected the rejected connection to close'
	} else {
		assert err is io.Eof
	}
	mut ws := Client{}
	response := 'HTTP/1.1 101 Switching Protocols\r\n${headers}\r\n'
	if _ := ws.check_handshake_response(response, 'key') {
		assert false, 'missing Sec-WebSocket-Accept'
	} else {
		assert err.code() == 8
	}
}

fn test_listener_requires_websocket_version_13() ! {
	for version in ['', 'Sec-WebSocket-Version: 8\r\n'] {
		mut s := new_server(.ip, 0, '')
		mut c, mut sender := handshake_test_pair()!
		defer {
			c.shutdown_socket() or {}
			sender.close() or {}
		}
		sender.set_read_timeout(2 * time.second)
		request := 'GET / HTTP/1.1\r\nHost: x\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n${version}\r\n'
		handshake_test_write(mut sender, request.bytes())!
		if _, _ := s.handle_server_handshake(mut c) {
			assert false, 'expected version negotiation to fail'
		} else {
			if version == '' {
				assert err.code() == 400
				assert sender.read_line().trim_space() == 'HTTP/1.1 400 Bad Request'
			} else {
				assert err.code() == 426
				assert sender.read_line().trim_space() == 'HTTP/1.1 426 Upgrade Required'
				assert sender.read_line().trim_space() == 'Sec-WebSocket-Version: 13'
			}
		}
	}
}
