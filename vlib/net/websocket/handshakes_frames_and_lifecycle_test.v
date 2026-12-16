module websocket

import net
import io
import time

fn header_test_frame(payload []u8, masked bool, opcode u8) []u8 {
	// Allow for the largest masked header.
	mut wire := []u8{cap: payload.len + 14}
	wire << opcode
	mask_bit := if masked { u8(0x80) } else { u8(0) }
	if payload.len < 126 {
		wire << (u8(payload.len) | mask_bit)
	} else if payload.len <= 65535 {
		wire << [u8(126) | mask_bit, u8(payload.len >> 8), u8(payload.len)]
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
	key := [u8(0x37), 0xfa, 0x21, 0x80]
	wire << key
	for i, byte in payload {
		wire << byte ^ key[i % 4]
	}
	return wire
}

fn header_test_declared_frame(payload_len int, masked bool, opcode u8) []u8 {
	mut wire := [opcode]
	unsafe { wire.flags.set(.noslices) }
	defer { unsafe { wire.flags.clear(.noslices) } }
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
		wire << [u8(0x37), 0xfa, 0x21, 0x80]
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

fn test_header_reads_with_split_and_coalesced_frames() ! {
	lengths := [0, 1, 124, 125, 126, 127, 255, 256, 65535, 65536, 0, 1]
	mut expected := [][]u8{cap: lengths.len}
	for length in lengths {
		expected << []u8{len: length, init: u8((index * 31 + 7) % 251)}
	}
	for masked in [false, true] {
		mut frames := [][]u8{cap: lengths.len}
		for payload in expected {
			frames << header_test_frame(payload, masked, 0x82)
		}
		for split_headers in [false, true] {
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
	payload := 'hello 世界 🌍'.bytes()
	for masked in [false, true] {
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
		1, 2], [u8(0x82), 0xfe, 0, 126, 1, 2], [u8(0x82), 0xff, 0, 0, 0, 0, 0, 1, 0, 0, 1, 2]] {
		for close_sender in [false, true] {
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
	first := header_test_frame('one'.bytes(), true, 0x81)
	second := header_test_frame('two'.bytes(), true, 0x81)
	mut wire := first.clone()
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
	for is_server in [false, true] {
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
	for is_server in [false, true] {
		for invalid_sequence in [0, 1] {
			mut client, mut sender := header_test_pair(is_server)!
			mut frames := []u8{}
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
	first := header_test_frame('abc'.bytes(), true, 0x01)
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
	frames := [header_test_frame('ab'.bytes(), true, 0x01),
		header_test_frame('cd'.bytes(), true, 0x00),
		header_test_frame([]u8{len: 125, init: 7}, true, 0x89),
		header_test_frame('e'.bytes(), true, 0x80)]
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
	for server in [false, true] {
		mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
		mut tcp := net.dial_tcp(listener.addr()!.str())!
		mut accepted := listener.accept()!
		listener.close()!
		tcp.set_write_timeout(2 * time.second)
		accepted.set_read_timeout(2 * time.second)
		mut sender := &Client{ conn: tcp, is_server: server, client_state: ClientState{ state: .open } }
		mut receiver := &Client{ conn: accepted, is_server: !server, client_state: ClientState{ state: .open } }
		mut values := [][]u8{}
		for length in [0, 125, 126, 65535, 65536, 3] {
			values << []u8{len: length, init: u8(index % 253)}
		}
		mut writer := spawn ownership_write(mut sender, values)
		mut received := []Message{}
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

fn test_batch_preserves_messages_and_length_boundaries() ! {
	mut messages := []Message{cap: 6}
	for length in [0, 125, 126, 65535, 65536] {
		messages << Message{ opcode: .binary_frame, payload: []u8{len: length, init: u8(index % 251)} }
	}
	messages << Message{ opcode: .ping, payload: 'probe'.bytes() }
	for server in [true, false] {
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
		payload: 'batch data'.bytes()
	}
	for server in [true, false] {
		for messages in [[close_message], [close_message, data_message], [data_message, close_message],
			[data_message, close_message, data_message]] {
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
	mut threads := []thread{}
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
	good := 'GET / HTTP/1.1\r\nHost: x\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\r\n'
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
	request := 'GET / HTTP/1.1\r\nHost: localhost:8080\r\nX-URL: https://example.com:443/path\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: ${key}\r\n\r\n'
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
	request := 'GET /?token=abc HTTP/1.1\r\nHost: localhost\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n${padding}\r\n'
	assert request.len > 2048
	payload := 'hello'.bytes()
	key := [u8(0x37), 0xfa, 0x21, 0x80]
	mut wire := request.bytes()
	wire << [u8(0x81), u8(0x80 | payload.len)]
	wire << key
	for i, b in payload {
		wire << b ^ key[i % 4]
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
	mut closers := []thread{}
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
