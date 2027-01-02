module sctp

import encoding.hex
import sync
import time
import webrtc.logging

// -- CRC-32c ---------------------------------------------------------------

fn test_crc32c_check_values() {
	// The check value from the CRC catalogue for CRC-32/ISCSI, plus the empty
	// string. Getting the polynomial wrong - using the IEEE one from the
	// standard library - produces a checksum every SCTP peer rejects, and this
	// is the only way to notice without a peer to talk to.
	assert crc32c([]u8{}) == 0x00000000
	assert crc32c('123456789'.bytes()) == 0xE3069283
	assert crc32c('a'.bytes()) == 0xC1D04330
	assert crc32c('The quick brown fox jumps over the lazy dog'.bytes()) == 0x22620404
}

fn test_crc32c_is_not_crc32() {
	// A guard against someone "simplifying" this to hash.crc32.
	assert crc32c('123456789'.bytes()) != 0xCBF43926
}

// -- Packets and chunks ----------------------------------------------------

fn test_packet_round_trip() {
	packet := Packet{
		verification_tag: 0xDEADBEEF
		chunks:           [
			RawChunk{
				typ:   u8(ChunkType.cookie_ack)
				value: []u8{}
			},
			RawChunk{
				typ:   u8(ChunkType.heartbeat)
				value: [u8(1), 2, 3]
			},
		]
	}
	raw := packet.marshal()!
	decoded := Packet.decode(raw, default_max_chunks)!

	assert decoded.verification_tag == 0xDEADBEEF
	assert decoded.source_port == webrtc_port
	assert decoded.chunks.len == 2
	assert decoded.chunks[0].chunk_type()? == .cookie_ack
	assert decoded.chunks[1].value == [u8(1), 2, 3]
}

fn test_packet_checksum_is_verified() {
	packet := Packet{
		verification_tag: 1
		chunks:           [
			RawChunk{
				typ:   u8(ChunkType.cookie_ack)
				value: []u8{}
			},
		]
	}
	raw := packet.marshal()!

	// Flipping any byte must be caught, including one inside the checksum
	// field itself.
	for i in 0 .. raw.len {
		mut tampered := raw.clone()
		tampered[i] ^= 0x01
		Packet.decode(tampered, default_max_chunks) or { continue }
		assert false, 'flipping byte ${i} was not detected'
	}
}

fn test_packet_rejects_malformed_input() {
	Packet.decode([]u8{len: 4}, default_max_chunks) or {
		assert err is DecodeError
		if err is DecodeError {
			assert err.reason == .too_short
		}
		return
	}
	assert false, 'a short packet must be rejected'
}

fn test_chunk_length_below_the_header_is_rejected() {
	// A length under four would make the chunk walker loop forever, which is
	// exactly what a hostile peer would send.
	unmarshal_chunks([u8(0x0B), 0x00, 0x00, 0x02], default_max_chunks) or {
		assert err is DecodeError
		if err is DecodeError {
			assert err.reason == .bad_length
		}
		return
	}
	assert false, 'a chunk length below the header size must be rejected'
}

fn test_chunk_count_is_bounded() {
	mut chunks := []RawChunk{}
	for _ in 0 .. 20 {
		chunks << RawChunk{
			typ: u8(ChunkType.cookie_ack)
		}
	}
	raw := Packet{
		verification_tag: 1
		chunks:           chunks
	}.marshal()!

	Packet.decode(raw, 5) or {
		assert err is DecodeError
		// The same bytes decode fine under a larger limit.
		Packet.decode(raw, default_max_chunks)!
		return
	}
	assert false, 'the chunk count limit must be enforced'
}

fn test_chunk_padding_round_trips() {
	// A three-byte value pads to a four-byte boundary, and the length field
	// counts the value but not the padding.
	packet := Packet{
		verification_tag: 1
		chunks:           [
			RawChunk{
				typ:   u8(ChunkType.heartbeat)
				value: [u8(1), 2, 3]
			},
			RawChunk{
				typ:   u8(ChunkType.cookie_ack)
				value: []u8{}
			},
		]
	}
	raw := packet.marshal()!
	assert raw.len % 4 == 0

	decoded := Packet.decode(raw, default_max_chunks)!
	assert decoded.chunks[0].value == [u8(1), 2, 3]
	assert decoded.chunks[1].value.len == 0
}

fn test_unrecognised_chunk_action_from_type() {
	// The top two bits of the type say what a receiver must do with a chunk it
	// does not know, which is what makes the protocol extensible.
	assert unrecognised_chunk_action(0x00) == .stop_processing
	assert unrecognised_chunk_action(0x40) == .stop_and_report
	assert unrecognised_chunk_action(0x80) == .skip
	assert unrecognised_chunk_action(0xC0) == .skip_and_report
	assert unrecognised_chunk_action(u8(ChunkType.forward_tsn)) == .skip_and_report
}

// -- Typed chunks ----------------------------------------------------------

fn test_init_round_trip() {
	init := Init{
		initiate_tag:               0x11223344
		advertised_receiver_window: 65536
		outbound_streams:           1024
		inbound_streams:            1024
		initial_tsn:                0xAABBCCDD
		parameters:                 [
			Parameter{
				typ:   param_forward_tsn_supported
				value: []u8{}
			},
			Parameter{
				typ:   param_state_cookie
				value: [u8(9), 9, 9]
			},
		]
	}
	decoded := unmarshal_init(init.marshal()!)!

	assert decoded.initiate_tag == 0x11223344
	assert decoded.advertised_receiver_window == 65536
	assert decoded.outbound_streams == 1024
	assert decoded.initial_tsn == 0xAABBCCDD
	assert decoded.supports_forward_tsn()
	assert decoded.state_cookie()? == [u8(9), 9, 9]
}

fn test_init_rejects_invalid_values() {
	// A zero initiate tag is reserved and would let a packet with no tag be
	// accepted into the association.
	zero_tag := Init{
		outbound_streams: 1
		inbound_streams:  1
	}
	zero_tag.marshal() or {
		no_streams := Init{
			initiate_tag: 1
		}
		no_streams.marshal() or { return }
		assert false, 'zero streams must be rejected'
	}
	assert false, 'a zero initiate tag must be rejected'
}

fn test_init_decode_rejects_peer_zero_tag() {
	// Twenty bytes of zeros: a syntactically valid INIT with a zero tag.
	unmarshal_init([]u8{len: 20}) or {
		assert err is DecodeError
		return
	}
	assert false, 'a peer sending a zero initiate tag must be rejected'
}

fn test_data_round_trip_and_flags() {
	data := Data{
		tsn:                         100
		stream_identifier:           3
		stream_sequence_number:      7
		payload_protocol_identifier: ppid_string
		user_data:                   'hello'.bytes()
		beginning:                   true
		end:                         true
		unordered:                   true
	}
	flags := data.flags()
	assert flags & data_flag_beginning != 0
	assert flags & data_flag_end != 0
	assert flags & data_flag_unordered != 0

	decoded := unmarshal_data(flags, data.marshal()!)!
	assert decoded.tsn == 100
	assert decoded.stream_identifier == 3
	assert decoded.stream_sequence_number == 7
	assert decoded.payload_protocol_identifier == ppid_string
	assert decoded.user_data == 'hello'.bytes()
	assert decoded.beginning && decoded.end && decoded.unordered
}

fn test_empty_data_chunk_is_rejected() {
	// RFC 4960 section 3.3.1 forbids it, and a peer that receives one aborts.
	empty := Data{
		tsn: 1
	}
	empty.marshal() or {
		unmarshal_data(0x03, [u8(0), 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 51]) or { return }
		assert false, 'a received empty DATA chunk must be rejected'
	}
	assert false, 'an empty DATA chunk must not be encodable'
}

fn test_sack_round_trip() {
	sack := Sack{
		cumulative_tsn_ack:         500
		advertised_receiver_window: 32768
		gap_ack_blocks:             [
			GapAckBlock{
				start: 2
				end:   4
			},
			GapAckBlock{
				start: 7
				end:   7
			},
		]
		duplicate_tsns:             [u32(498), 499]
	}
	decoded := unmarshal_sack(sack.marshal()!)!

	assert decoded.cumulative_tsn_ack == 500
	assert decoded.advertised_receiver_window == 32768
	assert decoded.gap_ack_blocks.len == 2
	assert decoded.gap_ack_blocks[0].start == 2
	assert decoded.gap_ack_blocks[1].end == 7
	assert decoded.duplicate_tsns == [u32(498), 499]
}

fn test_sack_rejects_inverted_gap_block() {
	raw := hex.decode('000001f400008000000100000004000200000000'.substr(0, 32))!
	unmarshal_sack(raw) or { return }
	// If it parsed, the block must at least be well formed.
	decoded := unmarshal_sack(raw) or { return }
	for block in decoded.gap_ack_blocks {
		assert block.end >= block.start
	}
}

fn test_sack_truncated_counts_are_rejected() {
	// Declares two gap blocks but carries none.
	raw := [u8(0), 0, 0, 1, 0, 0, 0x80, 0, 0, 2, 0, 0]
	unmarshal_sack(raw) or {
		assert err is DecodeError
		return
	}
	assert false, 'a SACK declaring more gap blocks than it carries must be rejected'
}

fn test_forward_tsn_round_trip() {
	forward := ForwardTsn{
		new_cumulative_tsn: 900
		streams:            [
			ForwardTsnStream{
				identifier:      1
				sequence_number: 5
			},
			ForwardTsnStream{
				identifier:      2
				sequence_number: 9
			},
		]
	}
	decoded := unmarshal_forward_tsn(forward.marshal()!)!
	assert decoded.new_cumulative_tsn == 900
	assert decoded.streams.len == 2
	assert decoded.streams[1].sequence_number == 9
}

fn test_parameters_pad_to_a_word() {
	body := marshal_parameters([
		Parameter{
			typ:   param_state_cookie
			value: [u8(1), 2, 3]
		},
		Parameter{
			typ:   param_forward_tsn_supported
			value: []u8{}
		},
	])!
	assert body.len % 4 == 0

	decoded := unmarshal_parameters(body)!
	assert decoded.len == 2
	assert decoded[0].value == [u8(1), 2, 3]
	assert find_parameter(decoded, param_forward_tsn_supported) != none
	assert find_parameter(decoded, param_random) == none
}

fn test_parameter_length_below_header_is_rejected() {
	unmarshal_parameters([u8(0), 7, 0, 2]) or {
		assert err is DecodeError
		return
	}
	assert false, 'a parameter length below its header must be rejected'
}

// -- Sequence arithmetic ---------------------------------------------------

fn test_tsn_comparisons_wrap() {
	assert tsn_after(2, 1)
	assert !tsn_after(1, 2)
	assert !tsn_after(1, 1)
	// Across the wrap: 0 comes after 0xFFFFFFFF.
	assert tsn_after(0, 0xFFFFFFFF)
	assert !tsn_after(0xFFFFFFFF, 0)
	assert tsn_before(0xFFFFFFFF, 0)
	assert tsn_distance(5, 1) == 4
	assert tsn_distance(1, 5) == -4
	assert tsn_distance(1, 0xFFFFFFFF) == 2
}

fn test_stream_sequence_comparison_wraps() {
	assert sequence_after(1, 0)
	assert sequence_after(0, 65535)
	assert !sequence_after(65535, 0)
	assert !sequence_after(5, 5)
}

// -- Stream reassembly -----------------------------------------------------

fn make_data(tsn u32, sequence u16, payload string, beginning bool, end bool, unordered bool) Data {
	return Data{
		tsn:                         tsn
		stream_identifier:           1
		stream_sequence_number:      sequence
		payload_protocol_identifier: ppid_string
		user_data:                   payload.bytes()
		beginning:                   beginning
		end:                         end
		unordered:                   unordered
	}
}

fn test_whole_message_is_delivered_immediately() {
	mut stream := InboundStream{
		identifier: 1
	}
	messages :=
		stream.accept(make_data(1, 0, 'hello', true, true, false), default_max_message_size)!
	assert messages.len == 1
	assert messages[0].data == 'hello'.bytes()
	assert !messages[0].unordered
}

fn test_fragments_reassemble() {
	mut stream := InboundStream{
		identifier: 1
	}
	assert stream.accept(make_data(1, 0, 'he', true, false, false), default_max_message_size)!.len == 0
	assert stream.accept(make_data(2, 0, 'll', false, false, false), default_max_message_size)!.len == 0
	messages := stream.accept(make_data(3, 0, 'o', false, true, false), default_max_message_size)!
	assert messages.len == 1
	assert messages[0].data == 'hello'.bytes()
}

fn test_ordered_delivery_waits_for_the_gap() {
	mut stream := InboundStream{
		identifier: 1
	}
	// Sequence 1 arrives first and must be held until 0 has been delivered,
	// which is what "ordered" means at the stream level.
	assert stream.accept(make_data(2, 1, 'second', true, true, false), default_max_message_size)!.len == 0

	messages :=
		stream.accept(make_data(1, 0, 'first', true, true, false), default_max_message_size)!
	assert messages.len == 2
	assert messages[0].data == 'first'.bytes()
	assert messages[1].data == 'second'.bytes()
}

fn test_unordered_delivery_does_not_wait() {
	mut stream := InboundStream{
		identifier: 1
	}
	messages := stream.accept(make_data(2, 5, 'now', true, true, true), default_max_message_size)!
	assert messages.len == 1
	assert messages[0].unordered
}

fn test_reassembly_enforces_the_message_limit() {
	mut stream := InboundStream{
		identifier: 1
	}
	stream.accept(make_data(1, 0, 'aaaa', true, false, false), 6)!
	stream.accept(make_data(2, 0, 'bbbb', false, true, false), 6) or {
		assert err is DecodeError
		return
	}
	assert false, 'a message over the limit must be rejected rather than buffered'
}

fn test_forward_tsn_skips_an_ordered_stream() {
	mut stream := InboundStream{
		identifier: 1
	}
	// Sequence 2 arrives while 0 and 1 are still missing.
	assert stream.accept(make_data(3, 2, 'third', true, true, false), default_max_message_size)!.len == 0
	// The sender abandons 0 and 1; skipping to 1 releases what was waiting.
	messages, abandoned := stream.skip_to(1)
	assert messages.len == 1
	assert messages[0].data == 'third'.bytes()
	// Nothing was buffered for 0 or 1, so nothing was abandoned with them.
	assert abandoned == 0
}

// -- Association over a pipe -----------------------------------------------

// PipeTransport is an in-memory datagram channel with the properties SCTP has
// to cope with: message boundaries, loss, and a bounded write size.
struct PipeTransport {
mut:
	inbound   chan []u8      = chan []u8{cap: 256}
	peer      &PipeTransport = unsafe { nil }
	mu        &sync.Mutex    = sync.new_mutex()
	drop_next int
	// drop_every discards one datagram in n, which is how the retransmission
	// and gap handling get exercised.
	drop_every int
	sent       int
	closed     bool
}

fn new_pipe_pair() (&PipeTransport, &PipeTransport) {
	mut a := &PipeTransport{}
	mut b := &PipeTransport{}
	a.peer = b
	b.peer = a
	return a, b
}

fn (mut p PipeTransport) write(data []u8) !int {
	p.mu.lock()
	if p.closed {
		p.mu.unlock()
		return error('pipe closed')
	}
	p.sent++
	mut drop := false
	if p.drop_next > 0 {
		p.drop_next--
		drop = true
	} else if p.drop_every > 0 && p.sent % p.drop_every == 0 {
		drop = true
	}
	p.mu.unlock()

	if data.len > p.max_write() {
		// A real transport refuses an oversized write. Enforcing it here is what
		// stops a packing bug from passing the tests and failing over DTLS.
		return error('datagram of ${data.len} bytes exceeds the ${p.max_write()}-byte limit')
	}
	if drop {
		return data.len
	}
	mut peer := p.peer
	// The payload is copied into a variable first: V 0.5.2 sends a zero value
	// when the expression in a select-send is a call.
	copy := data.clone()
	select {
		peer.inbound <- copy {
		}
		else {
			return error('peer queue full')
		}
	}
	return data.len
}

fn (mut p PipeTransport) read(timeout time.Duration) ![]u8 {
	select {
		data := <-p.inbound {
			return data
		}
		timeout {
			return error('timeout')
		}
	}
	return error('closed')
}

fn (mut p PipeTransport) max_write() int {
	// Deliberately not a multiple of four. A limit that happens to be aligned
	// hides a chunk-padding miscalculation, because the oversized packet lands
	// exactly on the boundary instead of one byte past it. This is the figure a
	// DTLS transport actually reports.
	return 1163
}

fn (mut p PipeTransport) close() {
	p.mu.lock()
	p.closed = true
	p.mu.unlock()
}

struct AssociationPair {
mut:
	client &Association
	server &Association
}

fn connect_pair(config Config) !AssociationPair {
	mut client_pipe, mut server_pipe := new_pipe_pair()
	return connect_over(mut client_pipe, mut server_pipe, config)!
}

// connect_over establishes an association over pipes the caller keeps a handle
// on, which is what a test that wants to drop specific datagrams needs.
fn connect_over(mut client_pipe PipeTransport, mut server_pipe PipeTransport, config Config) !AssociationPair {
	return connect_over_with(mut client_pipe, mut server_pipe, config, config)!
}

// connect_over_with gives the two ends different configurations, which is how a
// peer lacking an optional feature is exercised.
fn connect_over_with(mut client_pipe PipeTransport, mut server_pipe PipeTransport, client_config Config, server_config Config) !AssociationPair {
	mut client := Association.new(client_pipe, Config{
		...client_config
		role:   .client
		logger: logging.from_env('client')
	})!
	mut server := Association.new(server_pipe, Config{
		...server_config
		role:   .server
		logger: logging.from_env('server')
	})!

	server_thread := spawn fn (mut a Association) ! {
		a.connect(10 * time.second)!
	}(mut server)
	client.connect(10 * time.second)!
	server_thread.wait()!

	return AssociationPair{
		client: client
		server: server
	}
}

fn test_association_establishes() {
	mut pair := connect_pair(Config{})!
	defer {
		pair.client.close()
		pair.server.close()
	}
	assert pair.client.state() == .established
	assert pair.server.state() == .established
	assert pair.client.role() == .client
	assert pair.server.role() == .server
}

fn test_ordered_message_round_trip() {
	mut pair := connect_pair(Config{})!
	defer {
		pair.client.close()
		pair.server.close()
	}

	pair.client.send(0, ppid_string, 'hello over SCTP'.bytes(), true)!
	message := pair.server.recv(5 * time.second)!
	assert message.data == 'hello over SCTP'.bytes()
	assert message.stream_identifier == 0
	assert message.payload_protocol_identifier == ppid_string
	assert !message.unordered

	pair.server.send(0, ppid_binary, [u8(1), 2, 3], true)!
	reply := pair.client.recv(5 * time.second)!
	assert reply.data == [u8(1), 2, 3]
	assert reply.payload_protocol_identifier == ppid_binary
}

fn test_ordering_is_preserved_within_a_stream() {
	mut pair := connect_pair(Config{})!
	defer {
		pair.client.close()
		pair.server.close()
	}

	for i in 0 .. 20 {
		pair.client.send(0, ppid_string, 'message ${i}'.bytes(), true)!
	}
	for i in 0 .. 20 {
		message := pair.server.recv(5 * time.second)!
		assert message.data.bytestr() == 'message ${i}', 'out of order at ${i}'
	}
}

fn test_streams_are_independent() {
	mut pair := connect_pair(Config{})!
	defer {
		pair.client.close()
		pair.server.close()
	}

	pair.client.send(1, ppid_string, 'on one'.bytes(), true)!
	pair.client.send(2, ppid_string, 'on two'.bytes(), true)!

	mut seen := map[u16]string{}
	for _ in 0 .. 2 {
		message := pair.server.recv(5 * time.second)!
		seen[message.stream_identifier] = message.data.bytestr()
	}
	assert seen[u16(1)] == 'on one'
	assert seen[u16(2)] == 'on two'
}

fn test_large_message_is_fragmented_and_reassembled() {
	mut pair := connect_pair(Config{})!
	defer {
		pair.client.close()
		pair.server.close()
	}

	// Well over the 1200-byte transport limit, so it must be split across many
	// chunks and put back together.
	payload := []u8{len: 40000, init: u8(index % 251)}
	pair.client.send(0, ppid_binary, payload, true)!

	message := pair.server.recv(20 * time.second)!
	assert message.data.len == payload.len
	assert message.data == payload
}

fn test_unordered_messages_are_delivered() {
	mut pair := connect_pair(Config{})!
	defer {
		pair.client.close()
		pair.server.close()
	}

	for i in 0 .. 10 {
		pair.client.send(0, ppid_string, 'unordered ${i}'.bytes(), false)!
	}
	mut received := 0
	for _ in 0 .. 10 {
		message := pair.server.recv(5 * time.second)!
		assert message.unordered
		received++
	}
	assert received == 10
}

fn test_empty_message_round_trips() {
	mut pair := connect_pair(Config{})!
	defer {
		pair.client.close()
		pair.server.close()
	}

	// An empty DATA chunk is forbidden, so RFC 8831 sends one padding byte
	// under a distinct protocol identifier. The receiver must see the empty
	// message, not the padding.
	pair.client.send(0, ppid_string, []u8{}, true)!
	message := pair.server.recv(5 * time.second)!
	assert message.payload_protocol_identifier == ppid_string_empty
}

fn test_delivery_survives_packet_loss() {
	mut client_pipe, mut server_pipe := new_pipe_pair()
	// Drop one datagram in four, in both directions.
	client_pipe.drop_every = 4
	server_pipe.drop_every = 4

	mut client := Association.new(client_pipe, role: .client, rto_initial: 100 * time.millisecond)!
	mut server := Association.new(server_pipe, role: .server, rto_initial: 100 * time.millisecond)!
	defer {
		client.close()
		server.close()
	}

	server_thread := spawn fn (mut a Association) ! {
		a.connect(20 * time.second)!
	}(mut server)
	client.connect(20 * time.second)!
	server_thread.wait()!

	for i in 0 .. 30 {
		client.send(0, ppid_string, 'lossy ${i}'.bytes(), true)!
	}
	for i in 0 .. 30 {
		message := server.recv(20 * time.second)!
		assert message.data.bytestr() == 'lossy ${i}', 'out of order or corrupt at ${i}'
	}
}

fn test_send_before_established_is_refused() {
	mut pipe, mut unused_peer := new_pipe_pair()
	mut association := Association.new(pipe, role: .client)!
	defer {
		association.close()
	}
	association.send(0, ppid_string, 'x'.bytes(), true) or {
		assert err is AssociationError
		if err is AssociationError {
			assert err.reason == .wrong_state
		}
		return
	}
	assert false, 'sending before the association is established must fail'
}

fn test_send_rejects_an_unknown_stream() {
	mut pair := connect_pair(streams: 4)!
	defer {
		pair.client.close()
		pair.server.close()
	}
	pair.client.send(0, ppid_string, 'fine'.bytes(), true)!
	pair.client.send(9, ppid_string, 'nope'.bytes(), true) or {
		assert err is AssociationError
		if err is AssociationError {
			assert err.reason == .no_stream
		}
		return
	}
	assert false, 'a stream outside the negotiated count must be refused'
}

fn test_send_rejects_an_oversized_message() {
	mut pair := connect_pair(max_message_size: 1000)!
	defer {
		pair.client.close()
		pair.server.close()
	}
	pair.client.send(0, ppid_binary, []u8{len: 1001}, true) or {
		assert err is AssociationError
		if err is AssociationError {
			assert err.reason == .too_large
		}
		return
	}
	assert false, 'a message over the negotiated maximum must be refused'
}

fn test_operations_after_close_are_refused() {
	mut pair := connect_pair(Config{})!
	pair.server.close()
	pair.client.close()

	pair.client.send(0, ppid_string, 'x'.bytes(), true) or {
		pair.client.recv(50 * time.millisecond) or { return }
		assert false, 'receiving after close must fail'
	}
	assert false, 'sending after close must fail'
}

fn test_graceful_shutdown() {
	mut pair := connect_pair(Config{})!
	defer {
		pair.client.close()
		pair.server.close()
	}

	pair.client.send(0, ppid_string, 'last message'.bytes(), true)!
	assert pair.server.recv(5 * time.second)!.data == 'last message'.bytes()

	pair.client.shutdown(5 * time.second)!
	assert pair.client.state() in [State.closed, .shutdown_sent, .aborted]
}

fn test_acknowledgement_point_starts_in_the_right_place() {
	// The initial TSN is random and spans the whole 32-bit space. If the
	// acknowledgement point started at zero, every SACK for a connection whose
	// TSNs landed in the upper half would compare as older than it under
	// wrapping arithmetic and be discarded - so the window would never open and
	// any transfer larger than it would stall permanently.
	mut pipe, mut unused_peer := new_pipe_pair()
	for _ in 0 .. 200 {
		mut association := Association.new(pipe, role: .client)!
		assert !tsn_before(association.my_next_tsn, association.peer_cumulative_ack), 'the first TSN must not compare as older than the acknowledgement point'

		assert tsn_after(association.my_next_tsn, association.peer_cumulative_ack)
	}
}

fn test_repeated_large_transfers() {
	// Each association draws a fresh random initial TSN, so running this a few
	// times covers both halves of the TSN space.
	for attempt in 0 .. 4 {
		mut pair := connect_pair(Config{})!
		payload := []u8{len: 30000, init: u8(index % 251)}
		pair.client.send(0, ppid_binary, payload, true)!
		message := pair.server.recv(20 * time.second) or {
			pair.client.close()
			pair.server.close()
			assert false, 'attempt ${attempt} stalled: ${err}'
			return
		}
		assert message.data == payload
		pair.client.close()
		pair.server.close()
	}
}

// quick_rto shortens the retransmission timer, so a test that has to wait for
// one takes milliseconds rather than seconds.
const quick_rto = Config{
	rto_initial: 100 * time.millisecond
	rto_min:     50 * time.millisecond
}

fn test_a_message_is_abandoned_after_its_retransmission_limit() {
	// A stream told to give up after zero retransmissions must not stall the
	// association when its first attempt is lost: the message is dropped, the
	// peer is told to skip it, and the reliable stream behind it still arrives.
	mut client_pipe, mut server_pipe := new_pipe_pair()
	mut pair := connect_over(mut client_pipe, mut server_pipe, quick_rto)!
	defer {
		pair.client.close()
		pair.server.close()
	}

	pair.client.set_stream_reliability(0, max_retransmits: 0)
	client_pipe.drop_next = 1
	pair.client.send(0, ppid_string, 'lost'.bytes(), true)!
	pair.client.send(2, ppid_string, 'kept'.bytes(), true)!

	message := pair.server.recv(10 * time.second)!
	assert message.data == 'kept'.bytes(), 'the abandoned message should not arrive'
	assert message.stream_identifier == 2
	assert pair.client.state() == .established
	assert pair.server.state() == .established
}

fn test_an_unordered_message_is_abandoned_without_blocking_the_stream() {
	mut client_pipe, mut server_pipe := new_pipe_pair()
	mut pair := connect_over(mut client_pipe, mut server_pipe, quick_rto)!
	defer {
		pair.client.close()
		pair.server.close()
	}

	pair.client.set_stream_reliability(1, max_retransmits: 0)
	client_pipe.drop_next = 1
	pair.client.send(1, ppid_binary, 'gone'.bytes(), false)!
	pair.client.send(3, ppid_binary, 'here'.bytes(), false)!

	message := pair.server.recv(10 * time.second)!
	assert message.data == 'here'.bytes()
	assert message.unordered
}

fn test_a_message_is_abandoned_after_its_lifetime() {
	mut client_pipe, mut server_pipe := new_pipe_pair()
	mut pair := connect_over(mut client_pipe, mut server_pipe, quick_rto)!
	defer {
		pair.client.close()
		pair.server.close()
	}

	pair.client.set_stream_reliability(0, max_packet_lifetime: 20 * time.millisecond)
	client_pipe.drop_next = 1
	pair.client.send(0, ppid_string, 'stale'.bytes(), true)!
	pair.client.send(2, ppid_string, 'fresh'.bytes(), true)!

	message := pair.server.recv(10 * time.second)!
	assert message.data == 'fresh'.bytes()
	assert message.stream_identifier == 2
}

fn test_a_reliable_stream_still_retransmits() {
	// The policy is per stream, so an untouched stream must keep the delivery
	// guarantee even while a partially reliable one is dropping messages.
	mut client_pipe, mut server_pipe := new_pipe_pair()
	mut pair := connect_over(mut client_pipe, mut server_pipe, quick_rto)!
	defer {
		pair.client.close()
		pair.server.close()
	}

	client_pipe.drop_next = 1
	pair.client.send(0, ppid_string, 'must arrive'.bytes(), true)!
	message := pair.server.recv(10 * time.second)!
	assert message.data == 'must arrive'.bytes()
}

fn test_nothing_is_abandoned_against_a_peer_without_forward_tsn() {
	// RFC 3758 section 3.1: partial reliability needs both ends. Against a peer
	// that did not advertise it, a message must be delivered reliably rather
	// than dropped into a gap the peer can never close.
	mut client_pipe, mut server_pipe := new_pipe_pair()
	mut pair := connect_over_with(mut client_pipe, mut server_pipe, quick_rto, Config{
		...quick_rto
		partial_reliability: false
	})!
	defer {
		pair.client.close()
		pair.server.close()
	}

	pair.client.set_stream_reliability(0, max_retransmits: 0)
	client_pipe.drop_next = 1
	pair.client.send(0, ppid_string, 'delivered anyway'.bytes(), true)!

	message := pair.server.recv(10 * time.second)!
	assert message.data == 'delivered anyway'.bytes()
}

fn test_a_fragmented_message_is_abandoned_whole() {
	// Half a message reassembles into corrupt data, so abandoning has to take
	// every fragment.
	mut client_pipe, mut server_pipe := new_pipe_pair()
	mut pair := connect_over(mut client_pipe, mut server_pipe, quick_rto)!
	defer {
		pair.client.close()
		pair.server.close()
	}

	pair.client.set_stream_reliability(0, max_retransmits: 0)
	client_pipe.drop_next = 1
	large := []u8{len: 8000, init: u8(index & 0xff)}
	pair.client.send(0, ppid_binary, large, true)!
	pair.client.send(2, ppid_string, 'after'.bytes(), true)!

	message := pair.server.recv(10 * time.second)!
	assert message.data == 'after'.bytes(), 'a partial reassembly leaked through'
	assert pair.server.state() == .established
	pair.client.send(0, ppid_string, 'next'.bytes(), true)!
	assert pair.server.recv(5 * time.second)!.data == 'next'.bytes()
}

fn test_the_stream_policy_can_be_read_back() {
	mut pair := connect_pair(Config{})!
	defer {
		pair.client.close()
		pair.server.close()
	}
	assert pair.client.stream_reliability(3).is_reliable()

	pair.client.set_stream_reliability(3, max_retransmits: 2)
	policy := pair.client.stream_reliability(3)
	assert !policy.is_reliable()
	assert policy.max_retransmits? == 2

	pair.client.set_stream_reliability(3, Reliability{})
	assert pair.client.stream_reliability(3).is_reliable()
}

fn test_a_receive_on_a_closed_association_fails_rather_than_delivering_nothing() {
	// V 0.5.2 completes a receive on a closed channel with the zero value, so a
	// receiver that does not guard for it hands the application a message of no
	// bytes - which no peer can have sent, since an empty DATA chunk is not
	// allowed on the wire.
	mut pair := connect_pair(Config{})!
	pair.server.close()
	// The close lands while the receive is waiting, which is the case that
	// matters: the receive is already parked on the channel being closed.
	closer := spawn fn (mut a Association) {
		time.sleep(100 * time.millisecond)
		a.close()
	}(mut pair.client)
	if message := pair.client.recv(5 * time.second) {
		assert false, 'a closed association returned a ${message.data.len}-byte message'
	}
	closer.wait()
	if message := pair.client.try_recv() {
		assert false, 'a closed association returned a ${message.data.len}-byte message'
	}
}

// Receive window

// IdleLink accepts writes and never delivers anything which is all a receive
// side needs from its transport.
struct IdleLink {
mut:
	writes int
	mtu    int = 1200
}

fn (mut l IdleLink) write(data []u8) !int {
	l.writes++
	return data.len
}

fn (mut l IdleLink) read(_ time.Duration) ![]u8 {
	return error('idle')
}

fn (l &IdleLink) max_write() int {
	return l.mtu
}

fn established_receiver(window u32) &Association {
	mut a := Association.new(&IdleLink{}, role: .server, receive_window: window, streams: 1024) or {
		panic(err)
	}
	a.state = .established
	return a
}

fn whole_message(tsn u32, stream u16, sequence u16, size int) Data {
	return Data{
		tsn:                    tsn
		stream_identifier:      stream
		stream_sequence_number: sequence
		user_data:              []u8{len: size}
		beginning:              true
		end:                    true
	}
}

fn test_a_peer_never_closes_gap_is_held_to_window() {
	window := u32(64 * 1024)
	mut a := established_receiver(window)
	a.last_received_tsn = 100

	// 101 would close the gap and is never sent.
	for i in 0 .. 5000 {
		a.handle_data(whole_message(u32(102 + i), 0, u16(i), 1024)) or { break }
	}

	mut held := 0
	for _, data in a.out_of_order {
		held += data.user_data.len
	}
	assert u32(held) <= window, 'buffered ${held} bytes against a ${window} byte window'
	assert a.available_receive_window() == 0, 'a full buffer should advertise no room'
}

fn test_a_peer_never_finishes_a_message_held_to_window() {
	window := u32(64 * 1024)
	mut a := established_receiver(window)
	a.last_received_tsn = 0

	// Every chunk is contiguous, each leaves the gap list at once and lands
	// in reassembly. None of them ends its message.
	for i in 0 .. 5000 {
		a.handle_data(Data{
			tsn:                    u32(1 + i)
			stream_identifier:      0
			stream_sequence_number: u16(i % 65535)
			user_data:              []u8{len: 1024}
			beginning:              true
			end:                    false
			unordered:              true
		}) or { break }
	}

	mut retained := 0
	for _, stream in a.inbound {
		for _, partial in stream.partial {
			retained += partial.total_bytes
		}
	}
	assert u32(retained) <= window, 'reassembly retained ${retained} bytes against a ${window} byte window'
}

fn test_the_gap_list_is_bounded_by_entry_count() {
	mut a := established_receiver(64 * 1024 * 1024)
	a.last_received_tsn = 100

	for i in 0 .. max_out_of_order * 2 {
		a.handle_data(whole_message(u32(102 + i), 0, u16(i % 65535), 1)) or { break }
	}
	assert a.out_of_order.len <= max_out_of_order
}

fn test_a_full_buffer_still_accepts_the_chunk_that_drains_it() {
	mut a := established_receiver(4096)
	a.last_received_tsn = 100

	// Fill the window with chunks that cannot be delivered yet.
	for i in 0 .. 32 {
		a.handle_data(whole_message(u32(102 + i), 0, u16(1 + i), 512)) or { break }
	}
	assert a.available_receive_window() == 0, 'the window should be full'

	// 101 closes the gap. Everything contiguous behind it becomes deliverable.
	a.handle_data(whole_message(101, 0, 0, 512))!
	assert a.last_received_tsn > 101, 'the closing chunk did not drain the backlog'
	assert a.available_receive_window() > 0, 'draining did not return the window'
}

// test_the_window_returns_as_messages_are_delivered : Delivered bytes are
// no longer retained, so the room they occupied comes back.
fn test_the_window_returns_as_messages_are_delivered() {
	window := u32(64 * 1024)
	mut a := established_receiver(window)
	a.last_received_tsn = 0

	for i in 0 .. 8 {
		a.handle_data(whole_message(u32(1 + i), 0, u16(i), 1024))!
	}
	assert a.available_receive_window() == window, 'delivered messages should not stay charged'
	assert a.receive_buffered == 0
}

fn test_messages_past_the_delivery_queue_are_still_delivered() {
	mut pipe, _ := new_pipe_pair()
	mut a := Association.new(pipe, role: .server)!
	a.state = .established

	count := 400
	for i in 0 .. count {
		a.forward(Message{
			stream_identifier: 0
			data:              'message ${i}'.bytes()
		})
	}
	assert a.held_len() > 0, 'the delivery queue should have overflowed'

	mut seen := []string{}
	for _ in 0 .. count {
		message := a.try_recv() or { break }
		seen << message.data.bytestr()
	}
	assert seen.len == count, 'collected ${seen.len} of ${count} messages'
}

fn test_a_backlog_is_delivered_in_the_order_it_was_queued() {
	mut pipe, _ := new_pipe_pair()
	mut a := Association.new(pipe, role: .server)!
	a.state = .established

	count := 400
	for i in 0 .. count {
		a.forward(Message{
			stream_identifier: 0
			data:              'message ${i:04}'.bytes()
		})
	}

	mut seen := []string{}
	for _ in 0 .. count {
		message := a.try_recv() or { break }
		seen << message.data.bytestr()
	}
	for i in 0 .. seen.len {
		assert seen[i] == 'message ${i:04}', 'position ${i} holds ${seen[i]}'
	}
}

fn test_a_collected_msg_stops_counting_against_the_window() {
	window := u32(4 * 1024 * 1024)
	mut a := established_receiver(window)
	a.last_received_tsn = 0

	count := 400
	for i in 0 .. count {
		a.handle_data(whole_message(u32(1 + i), 0, u16(i), 1024))!
	}
	assert a.held_len() > 0, 'the delivery queue should have overflowed'
	assert a.receive_buffered > 0, 'waiting messages should still be charged'
	assert a.available_receive_window() < window

	for _ in 0 .. 32 {
		a.try_recv() or { break }
	}
	for i in 0 .. a.held_head {
		assert a.held[i].data.len == 0, 'slot ${i} was delivered but still holds its payload'
	}

	for _ in 0 .. count {
		a.try_recv() or { break }
	}
	assert a.receive_buffered == 0, 'collected messages must give their room back'
	assert a.available_receive_window() == window
	assert a.held_len() == 0
	assert a.held.len == 0, 'the backing array should be released once the backlog is empty'
	assert a.held_head == 0
}

fn test_sender_that_never_leaves_a_gap_is_still_held_to_window() {
	window := u32(64 * 1024)
	mut a := established_receiver(window)
	a.last_received_tsn = 0

	for i in 0 .. 5000 {
		a.handle_data(whole_message(u32(1 + i), 0, u16(i % 65535), 1024)) or { break }
	}
	assert a.receive_buffered <= window, 'retained ${a.receive_buffered} bytes against a ${window} byte window'
}

fn test_buffered_amount_counts_what_is_still_queued() {
	mut pair := connect_pair(Config{})!
	defer {
		pair.client.close()
		pair.server.close()
	}
	assert pair.client.buffered_amount(0) == 0

	payload := []u8{len: 64 * 1024, init: u8(index)}
	pair.client.send(0, ppid_binary, payload, true)!
	queued := pair.client.buffered_amount(0)
	assert queued > 0, 'a message larger than the congestion window left nothing queued'
	assert queued <= u64(payload.len)
	assert pair.client.buffered_amount(1) == 0, 'another stream was charged for it'

	message := pair.server.recv(10 * time.second)!
	assert message.data == payload
	for _ in 0 .. 200 {
		if pair.client.buffered_amount(0) == 0 {
			break
		}
		time.sleep(10 * time.millisecond)
	}
	assert pair.client.buffered_amount(0) == 0, 'bytes that were delivered are still counted'
}

fn test_a_peers_smaller_limit_does_not_shrink_what_we_accept() {
	for interleaving in [false, true] {
		mut client_pipe, mut server_pipe := new_pipe_pair()
		mut pair := connect_over_with(mut client_pipe, mut server_pipe, Config{
			max_message_size:      65536
			peer_max_message_size: 1024
		}, Config{
			message_interleaving:  interleaving
			max_message_size:      1024
			peer_max_message_size: 65536
		})!
		defer {
			pair.client.close()
			pair.server.close()
		}
		assert pair.client.interleaving == interleaving
		assert pair.server.interleaving == interleaving
		assert pair.client.max_message_size() == 65536
		pair.server.set_stream_reliability(0, max_retransmits: 2)
		body := []u8{len: 65536, init: u8(index & 0xff)}
		pair.server.send(0, ppid_binary, body, true)!
		assert pair.client.recv(5 * time.second)!.data == body
		pair.client.send(0, ppid_binary, body[..1024], true)!
		assert pair.server.recv(5 * time.second)!.data == body[..1024]
		pair.server.send(0, ppid_binary, []u8{len: 65537}, true) or {
			assert err is AssociationError && err.reason == .too_large
			continue
		}
		assert false, 'sent above the peer limit'
	}
}

// A message the peer cannot reassemble is refused here rather than sent and
// abandoned there and the error names the limit that refused it.
fn test_sending_is_bounded_by_what_the_peer_accepts() {
	mut pair := connect_pair(Config{
		max_message_size:      64 * 1024
		peer_max_message_size: 1024
	})!
	defer {
		pair.client.close()
		pair.server.close()
	}
	pair.client.send(0, ppid_binary, []u8{len: 2048}, true) or {
		assert err is AssociationError
		if err is AssociationError {
			assert err.reason == .too_large
		}
		assert err.msg().contains('1024-byte send limit')
		return
	}
	assert false, 'a message the peer cannot reassemble must be refused here'
}

fn test_reassembly_is_bounded_by_our_own_limit() {
	mut stream := InboundStream{
		identifier: 1
	}
	// 4 KiB in two fragments, against a 64 KiB limit of our own.
	assert stream.accept(make_data(1, 0, 'a'.repeat(2048), true, false, false), 64 * 1024)!.len == 0
	messages := stream.accept(make_data(2, 0, 'b'.repeat(2048), false, true, false), 64 * 1024)!
	assert messages.len == 1
	assert messages[0].data.len == 4096
}

// RFC 8841 section 6: a peer advertising zero will reassemble a message of any
// size. Refusing to send on that basis would be reading it as a limit of
// nothing which is the opposite of what it says.
fn test_a_peer_that_accepts_any_size_is_not_a_peer_that_accepts_nothing() {
	mut pair := connect_pair(Config{
		max_message_size:      64 * 1024
		peer_max_message_size: 0
	})!
	defer {
		pair.client.close()
		pair.server.close()
	}
	body := []u8{len: 32 * 1024, init: u8(index & 0xff)}
	pair.client.send(0, ppid_binary, body, true)!
	message := pair.server.recv(5 * time.second)!
	assert message.data == body
}

fn test_receive_limit_rejects_oversized_fragments_in_both_formats() {
	for interleaved in [false, true] {
		mut a := Association.new(&IdleLink{}, max_message_size: 6, peer_max_message_size: 0)!
		a.state = .established
		a.interleaving = interleaved
		a.deliver(Data{
			interleaved: interleaved
			beginning:   true
			user_data:   'abcd'.bytes()
		})!
		a.deliver(Data{
			interleaved:              interleaved
			fragment_sequence_number: 1
			end:                      true
			user_data:                'efg'.bytes()
		}) or {
			assert a.state() == .aborted
			assert err.msg().contains('6-byte limit')
			continue
		}
		assert false, 'accepted seven bytes'
	}
}

fn test_send_queue_is_bounded_across_streams_before_fragmentation() {
	for interleaved in [false, true] {
		mut a := Association.new(&IdleLink{}, peer_max_message_size: 0)!
		a.state = .established
		a.interleaving = interleaved
		a.congestion_window = 0
		body := []u8{len: max_pending_bytes / 2}
		a.send(0, ppid_binary, body, true)!
		a.send(0, ppid_binary, body, true)!
		assert a.buffered_amount(0) == max_pending_bytes
		a.send(1, ppid_binary, []u8{}, true) or {
			assert err is AssociationError && err.reason == .queue_full
			assert a.buffered_amount(1) == 0
			assert u16(1) !in a.outbound
			continue
		}
		assert false, 'queued another message beyond the budget'
	}
}

fn test_large_peer_limit_doesnt_disable_the_local_send_limit() {
	mut a := Association.new(&IdleLink{}, peer_max_message_size: max_u32)!
	a.state = .established
	assert a.peer_max_message_size() == max_u32
	assert a.max_send_size() == a.payload_limit() * max_reassembly_fragments
	a.send(0, ppid_binary, []u8{len: a.max_send_size() + 1}, true) or {
		assert err is AssociationError && err.reason == .too_large
		assert a.buffered_amount(0) == 0
		return
	}
	assert false, 'oversized send accepted'
}

fn test_close_sends_one_user_initiated_abort() {
	mut sender, mut receiver := new_pipe_pair()
	mut a := Association.new(sender, role: .client)!
	a.state = .established
	a.peer_verification_tag = 1234
	a.close()
	a.close()
	assert sender.sent == 1
	packet := Packet.decode(receiver.read(time.second)!, default_max_chunks)!
	assert packet.verification_tag == 1234
	assert packet.chunks.len == 1
	chunk := packet.chunks[0]
	assert chunk.chunk_type()? == .abort
	assert chunk.flags == 0
	causes := unmarshal_error_causes(chunk.value)!
	assert causes.len == 1
	assert causes[0].code == cause_user_initiated_abort
}

fn test_close_without_established_association_sends_nothing() {
	mut sender, _ := new_pipe_pair()
	mut a := Association.new(sender, role: .client)!
	a.close()
	assert sender.sent == 0
}

fn test_close_after_transport_loss_still_finishes() {
	mut sender, _ := new_pipe_pair()
	mut a := Association.new(sender, role: .client)!
	a.state = .established
	sender.close()
	a.close()
	assert a.state() == .closed
}

fn test_deferred_reset_preserves_order() {
	for interleaved in [false, true] {
		mut a := established_receiver(4096)
		a.resets.enabled = true
		a.resets.expected = 42
		request := hex.decode('000d00120000002a00000000000000020001')!
		a.handle_reconfig(request)!
		a.handle_reconfig(request)!
		assert a.control_queue.last() == reconfig_chunk([reset_response(42, reset_in_progress)])
		a.handle_data(Data{ ...whole_message(3, 1, 0, 3), interleaved: interleaved })!
		a.handle_data(Data{ ...whole_message(2, 1, 1, 2), interleaved: interleaved, message_identifier: 1 })!
		assert a.try_recv() == none
		a.handle_data(Data{ ...whole_message(1, 1, 0, 1), interleaved: interleaved })!
		assert a.recv(time.second)!.data.len == 1
		assert a.recv(time.second)!.data.len == 2
		assert a.try_recv()?.event == .incoming_reset
		assert a.recv(time.second)!.data.len == 3
		a.handle_reconfig(request)!
		assert a.control_queue.last() == reconfig_chunk([reset_response(42, reset_performed)])
		assert a.try_recv() == none
		a.handle_data(Data{ ...whole_message(4, 1, 1, 4), interleaved: interleaved, message_identifier: 1 })!
		assert a.recv(time.second)!.data.len == 4
		assert a.receive_buffered == 0
	}
}

fn test_forward_tsn_completes_reset() {
	for interleaved in [false, true] {
		mut a := established_receiver(4096)
		a.handle_data(Data{ ...whole_message(1, 1, 0, 5), interleaved: interleaved, end: false })!
		a.handle_reconfig(hex.decode('000d00120000000000000000000000020001')!)!
		a.handle_data(Data{ ...whole_message(3, 1, 0, 7), interleaved: interleaved })!
		a.handle_forward_tsn(ForwardTsn{ new_cumulative_tsn: 4, interleaved: interleaved })
		assert a.recv(time.second)!.event == .incoming_reset
		assert a.recv(time.second)!.data.len == 7
		assert a.receive_buffered == 0
	}
}

fn test_reset_all_follows_held_data() {
	mut a := established_receiver(4096)
	for tsn in 1 .. 260 {
		a.handle_data(whole_message(u32(tsn), u16(tsn % 2), u16((tsn - 1) / 2), 1))!
	}
	assert a.held_len() > 0
	a.handle_reconfig(hex.decode('000d0010000000050000000000000103')!)!
	assert a.control_queue.last() == reconfig_chunk([reset_response(5, reset_bad_sequence)])
	a.handle_reconfig(hex.decode('000d0010000000000000000000000103')!)!
	for _ in 1 .. 260 {
		assert a.recv(time.second)!.event == .data
	}
	assert a.recv(time.second)!.event == .all_incoming_reset
	for id in 0 .. 2 {
		assert a.inbound[u16(id)].next_sequence == 0
	}
	assert a.receive_buffered == 0
}

fn test_reset_retries_and_batching() {
	mut a := established_receiver(4096)
	a.negotiate_extensions(Init{ initial_tsn: 8, parameters: a.negotiated_parameters() })
	a.my_next_tsn = 10
	a.resets.next = 55
	assert a.reset_stream(2)
	a.send(2, ppid_binary, [u8(1)], true)!
	assert a.buffered_amount(2) == 1
	assert 2 !in a.outbound
	a.tick_reconfig()
	first := a.control_queue.last()
	assert first.value == hex.decode('000d00120000003700000007000000090002')!
	assert a.reset_stream(3)
	assert a.reset_stream(4)
	a.handle_reset_response(54, reset_performed)
	a.tick_reconfig()
	assert a.control_queue.len == 1
	a.handle_reset_response(55, reset_in_progress)
	a.resets.deadline = time.now()
	a.tick_reconfig()
	assert a.resets.retries == 0
	assert a.control_queue.last() == first
	a.resets.deadline = time.now()
	a.tick_reconfig()
	assert a.resets.retries == 1
	a.handle_reconfig(hex.decode('0010000c0000003700000001')!)!
	assert a.recv(time.second)!.event == .outgoing_reset
	assert a.stream_queues[2][0].data.message_identifier == 0
	assert a.resets.queued_bytes == 0 && a.resets.queued_chunks == 0
	a.tick_reconfig()
	assert a.resets.inflight == [u16(3), 4]
	a.resets.retries = a.config.max_retransmits
	a.resets.deadline = time.now()
	a.tick_reconfig()
	assert a.state() == .aborted
}

fn test_reset_restarts_numbering() {
	for interleaved in [false, true] {
		mut pair := connect_pair(Config{ message_interleaving: interleaved, partial_reliability: false })!
		defer {
			pair.client.close()
			pair.server.close()
		}
		payload := []u8{len: 65536, init: 42}
		pair.client.send(3, ppid_binary, payload, true)!
		pair.client.send(3, ppid_binary, [u8(1)], false)!
		assert pair.client.reset_stream(3)
		assert pair.server.recv(2 * time.second)!.data == payload
		assert pair.server.recv(2 * time.second)!.unordered
		assert pair.server.recv(2 * time.second)!.event == .incoming_reset
		assert pair.client.recv(2 * time.second)!.event == .outgoing_reset
		pair.client.send(3, ppid_binary, [u8(2)], true)!
		assert pair.server.recv(2 * time.second)!.data == [u8(2)]
		pair.client.mu.lock()
		stream := pair.client.outbound[3]
		pair.client.mu.unlock()
		assert stream.next_unordered_mid == 0
		if interleaved {
			assert stream.next_ordered_mid == 1
		} else {
			assert stream.next_sequence == 1
		}
	}
}

fn test_invalid_reset_requests() {
	mut a := established_receiver(4096)
	a.negotiate_extensions(Init{})
	assert !a.reset_stream(1)
	for raw in ['', '000d0004', '000d000800000000', '000d001100000000000000000000000000',
		'0010000800000000', '000e00090000000000'] {
		a.handle_reconfig(hex.decode(raw)!) or { continue }
		assert false, 'accepted malformed RE-CONFIG ${raw}'
	}
	assert a.control_queue.len == 0
	a.handle_reconfig(hex.decode('000e000800000000')!)!
	assert a.control_queue.last() == reconfig_chunk([reset_response(0, reset_denied)])
}

fn test_paired_reset_at_sequence_wrap() {
	mut a := established_receiver(4096)
	a.resets.expected = 0xffffffff
	request := hex.decode('000d0012ffffffff000000000000000000020000000e000800000000')!
	a.handle_reconfig(request)!
	assert a.resets.expected == 1
	assert a.recv(time.second)!.event == .incoming_reset
	reply := reconfig_chunk([reset_response(0xffffffff, reset_performed),
		reset_response(0, reset_denied)])
	assert a.control_queue.last() == reply
	a.handle_reconfig(request)!
	assert a.control_queue.last() == reply
	assert a.try_recv() == none
}

fn test_second_reset_waits() {
	mut a := established_receiver(4096)
	a.handle_reconfig(hex.decode('000d00120000000000000000000000010001')!)!
	a.handle_reconfig(hex.decode('000d00120000000100000000000000020002')!)!
	assert a.resets.expected == 1
	a.handle_data(whole_message(1, 1, 0, 1))!
	assert a.recv(time.second)!.event == .data
	event := a.recv(time.second)!
	assert event.event == .incoming_reset && event.stream_identifier == 1
	assert a.try_recv() == none
}

fn test_denied_reset_keeps_sequence() {
	mut a := established_receiver(4096)
	a.resets.enabled = true
	a.send(2, ppid_binary, [u8(1)], true)!
	assert a.reset_stream(2)
	a.tick_reconfig()
	a.send(2, ppid_binary, [u8(2)], true)!
	a.handle_reset_response(0, reset_denied)
	assert a.recv(time.second)!.event == .reset_denied
	assert a.pending[0].stream_sequence_number == 1
}

fn test_both_success_results_restart_numbering() {
	for result in [reset_performed, reset_nothing] {
		for interleaved in [false, true] {
			mut a := established_receiver(4096)
			a.resets.enabled = true
			a.interleaving = interleaved
			a.outbound[2] = OutboundStream{
				identifier:         2
				next_sequence:      7
				next_ordered_mid:   8
				next_unordered_mid: 9
			}
			assert a.reset_stream(2)
			a.tick_reconfig()
			a.send(2, ppid_binary, [u8(1)], true)!
			a.send(2, ppid_binary, [u8(2)], false)!
			a.handle_reset_response(0, result)
			assert a.recv(time.second)!.event == .outgoing_reset
			if interleaved {
				assert a.stream_queues[2][0].data.message_identifier == 0
				assert a.stream_queues[2][1].data.message_identifier == 0
			} else {
				assert a.pending[0].stream_sequence_number == 0
			}
		}
	}
}

fn test_reset_queue_tracks_mtu_changes() {
	mut link := &IdleLink{}
	mut a := Association.new(link, role: .server)!
	a.state = .established
	a.resets.enabled = true
	assert a.reset_stream(2)
	a.tick_reconfig()
	a.send(2, ppid_binary, []u8{len: 1000}, true)!
	assert a.resets.queued_chunks == 1

	link.mtu = 600
	a.handle_reset_response(0, reset_performed)
	assert a.pending.len == 2
	assert a.resets.queued_chunks == 0
}

fn fill_window(mut client_pipe PipeTransport, mut server_pipe PipeTransport, count int, rto_max time.Duration) !AssociationPair {
	mut pair := connect_over_with(mut client_pipe, mut server_pipe, Config{
		rto_initial:     50 * time.millisecond
		rto_min:         50 * time.millisecond
		rto_max:         rto_max
		max_retransmits: 3
	}, Config{
		receive_window: 20000
		manual_release: true
		sack_delay:     10 * time.millisecond
	})!
	for i in 0 .. count {
		mut data := []u8{len: 1000}
		data[0] = u8(i)
		pair.client.send(1, ppid_binary, data, true)!
	}
	deadline := time.now().add(5 * time.second)
	for time.now() < deadline {
		pair.client.mu.lock()
		probing := pair.client.rto_before_probing > 0
		pair.client.mu.unlock()
		if probing {
			return pair
		}
		time.sleep(5 * time.millisecond)
	}
	return error('the client never found the window full')
}

fn test_a_full_window_outlasts_the_retransmission_limit() {
	mut client_pipe, mut server_pipe := new_pipe_pair()
	mut pair := fill_window(mut client_pipe, mut server_pipe, 60, 60 * time.second)!
	defer {
		pair.client.close()
		pair.server.close()
	}
	time.sleep(1600 * time.millisecond)
	assert pair.client.state() == .established, pair.client.abort_reason
	pair.client.mu.lock()
	congestion_window := pair.client.congestion_window
	refused := pair.client.inflight.values()
	pair.client.mu.unlock()
	assert refused.len > 0
	for chunk in refused {
		assert chunk.retransmits > 3
		assert chunk.uncounted == chunk.retransmits
	}

	timer := time.new_stopwatch()
	for i in 0 .. 60 {
		message := pair.server.recv(time.second)!
		assert message.data[0] == u8(i)
		pair.server.release(message.data.len, 1)
	}
	assert timer.elapsed() < 700 * time.millisecond, 'the sender waited for its timer'
	pair.server.mu.lock()
	charged := pair.server.receive_buffered
	pair.server.mu.unlock()
	assert charged == 0
	pair.client.mu.lock()
	resumed_window := pair.client.congestion_window
	pair.client.mu.unlock()
	assert resumed_window >= congestion_window
}

fn test_a_reopened_window_drops_the_probing_backoff() {
	mut a := established_receiver(100000)
	now := time.now()
	a.rto = 8 * time.second
	a.rto_before_probing = 100 * time.millisecond
	a.peer_cumulative_ack = 0
	a.forward_point = 0
	a.peer_receive_window = 0
	a.inflight[1] = InflightChunk{
		data:        whole_message(1, 0, 0, 1000)
		sent_at:     now
		retransmits: 5
		uncounted:   5
		refused:     true
	}
	a.handle_sack(Sack{ advertised_receiver_window: 500 })
	assert a.rto == 8 * time.second, 'the chunk still does not fit'
	assert a.control_queue.len == 0
	a.handle_sack(Sack{ advertised_receiver_window: 5000 })
	assert a.rto == 100 * time.millisecond
	assert a.control_queue.len == 1
}

// The clock of Windows advances in steps of up to 16 ms: a probe and its SACK can have one time.
fn test_a_probe_answered_within_a_clock_step_is_not_a_loss() {
	mut a := established_receiver(100000)
	a.rto = 50 * time.millisecond
	a.peer_receive_window = 0
	sent_at := time.now().add(-time.second)
	a.last_sack_at = sent_at
	a.inflight[1] = InflightChunk{
		data:        whole_message(1, 0, 0, 1000)
		sent_at:     sent_at
		retransmits: a.config.max_retransmits
	}
	a.expire_retransmissions()
	assert a.state != .aborted
	assert a.inflight[1].uncounted == 1
	assert a.rto_before_probing == 50 * time.millisecond
}

fn test_a_silent_peer_with_a_full_window_still_times_out() {
	mut client_pipe, mut server_pipe := new_pipe_pair()
	mut pair := fill_window(mut client_pipe, mut server_pipe, 60, 100 * time.millisecond)!
	defer {
		pair.client.close()
		pair.server.close()
	}
	server_pipe.mu.lock()
	server_pipe.drop_next = 1000000
	server_pipe.mu.unlock()
	deadline := time.now().add(3 * time.second)
	for pair.client.state() != .aborted && time.now() < deadline {
		time.sleep(10 * time.millisecond)
	}
	assert pair.client.state() == .aborted
}

fn test_small_messages_fill_the_window_with_their_overhead() {
	window := u32(12900)
	mut a := Association.new(&IdleLink{},
		role:           .server
		receive_window: window
		manual_release: true
	)!
	a.state = .established
	a.last_received_tsn = 0
	for i in 0 .. 1000 {
		a.handle_data(whole_message(u32(1 + i), 0, u16(i), 1))!
	}
	mut count := 0
	for {
		a.try_recv() or { break }
		count++
	}
	assert count == int(window / (1 + message_overhead))
	assert a.available_receive_window() == 0, 'reading alone must not release anything'
	a.release(count, count)
	assert a.receive_buffered == 0
}

fn test_enable_manual_release_charges_queued_deliveries_once() {
	mut a := established_receiver(4096)
	a.handle_data(whole_message(1, 0, 0, 7))!
	assert a.receive_buffered == 0
	a.enable_manual_release()
	a.handle_data(whole_message(2, 0, 1, 11))!
	a.enable_manual_release()
	assert a.receive_buffered == 11 + message_overhead
	first := a.recv(time.second)!
	assert first.data.len == 7
	second := a.try_recv() or { panic('missing second message') }
	assert second.data.len == 11
	assert a.receive_buffered == 18 + 2 * message_overhead
	a.release(18, 2)
	assert a.receive_buffered == 0
}

fn test_receive_window_must_fit_one_data_byte_and_overhead() {
	for window in [u32(0), message_overhead] {
		Association.new(&IdleLink{}, receive_window: window) or {
			assert err.msg().contains('receive_window')
			continue
		}
		assert false, 'accepted a window too small to hold a message'
	}
	mut a := established_receiver(message_overhead + 1)
	a.handle_data(whole_message(1, 0, 0, 1))!
	message := a.try_recv() or { panic('missing one-byte message') }
	assert message.data.len == 1
}

fn test_a_window_sized_message_can_complete() {
	for fragmented in [false, true] {
		mut a := established_receiver(4096)
		a.enable_manual_release()
		if fragmented {
			a.handle_data(Data{ ...whole_message(1, 0, 0, 4000), end: false })!
			a.handle_data(Data{ ...whole_message(2, 0, 0, 96), beginning: false })!
		} else {
			a.handle_data(whole_message(1, 0, 0, 4096))!
		}
		message := a.try_recv() or { panic('a window-sized message did not fit') }
		assert message.data.len == 4096
		assert a.available_receive_window() == 0
		a.release(message.data.len, 1)
		assert a.receive_buffered == 0
	}
}
