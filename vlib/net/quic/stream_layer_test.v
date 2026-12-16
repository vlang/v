module quic

// test_multi_stream_interleaved_reassembly_and_flow_control is Phase 6's
// capstone integration test (explicitly named in the plan): simulates
// STREAM frames for THREE different streams -- a client-opened bidi
// stream, a server-opened uni stream (exercising "even client-first phase
// must correctly receive server-initiated unidirectional streams from day
// one"), and a second client-opened bidi stream -- arriving genuinely
// interleaved (not grouped by stream), routed through one QuicStreamSet,
// each independently reassembled, while a single connection-level
// ReceiveWindow tracks the running total across all three at once.
fn test_multi_stream_interleaved_reassembly_and_flow_control() {
	mut set := new_quic_stream_set(.client)
	mut conn_window := new_receive_window(1000)
	mut conn_total := u64(0)
	max_streams := u64(10)

	// stream_id 0: client-initiated bidi ("Hello" + " World")
	// stream_id 3: server-initiated uni ("Foo" + "Bar") -- recv-only for us
	// stream_id 4: client-initiated bidi ("X")
	//
	// Streams 0 and 4 are CLIENT-initiated: this client must have already
	// opened them itself (get_or_create deliberately refuses to fabricate
	// a locally-initiated stream just because a frame references it --
	// see its own doc comment and test_quic_stream_set_get_or_create_
	// rejects_locally_initiated_unknown_id). Stream 3 is server-initiated,
	// so get_or_create's peer-driven auto-creation is exactly the
	// intended path for it.
	mut s0 := set.open_local_stream(.bidirectional) // becomes id 0
	mut s4 := set.open_local_stream(.bidirectional) // becomes id 4

	stream0_data := fixture_bytes('Hello World')
	stream3_data := fixture_bytes('FooBar')
	stream4_data := fixture_bytes('X')

	// Delivered in a genuinely interleaved order -- not grouped by stream,
	// and stream 3's FIN-bearing second chunk is processed before stream
	// 0's own second chunk.

	// 1: stream 3, "Foo" (no fin)
	mut s3 := set.get_or_create(3, max_streams)!
	assert s3.has_recv()
	s3.recv.note_data(0, stream3_data[..3])!
	conn_total += 3
	conn_window.note_received(conn_total)!

	// 2: stream 0, "Hello" (no fin)
	s0.recv.note_data(0, stream0_data[..5])!
	conn_total += 5
	conn_window.note_received(conn_total)!

	// 3: stream 4, "X" (with fin -- single complete message)
	s4.recv.note_data(0, stream4_data)!
	s4.recv.note_size_known(1)!
	conn_total += 1
	conn_window.note_received(conn_total)!

	// 4: stream 3, "Bar" (with fin)
	s3.recv.note_data(3, stream3_data[3..])!
	s3.recv.note_size_known(6)!
	conn_total += 3
	conn_window.note_received(conn_total)!

	// 5: stream 0, " World" (with fin)
	s0.recv.note_data(5, stream0_data[5..])!
	s0.recv.note_size_known(11)!
	conn_total += 6
	conn_window.note_received(conn_total)!

	// Each stream reassembled its own data correctly, independent of the
	// others and independent of arrival order.
	assert s0.recv.reassembler.data() == stream0_data
	assert s0.recv.state == .data_recvd

	assert s3.recv.reassembler.data() == stream3_data
	assert s3.recv.state == .data_recvd
	assert !s3.has_send() // confirmed recv-only, as a peer-initiated uni stream must be

	assert s4.recv.reassembler.data() == stream4_data
	assert s4.recv.state == .data_recvd

	// The connection-level window correctly tracked the SUM across all
	// three streams ('Hello'=5 + 'Foo'=3 + 'X'=1 + 'Bar'=3 + ' World'=6 =
	// 18 bytes), not just whichever stream was touched last.
	assert conn_total == 18
	assert conn_window.advertised_limit() == 1000
}

fn test_flow_control_window_available_and_consume() {
	mut w := new_flow_control_window(100)
	assert w.available() == 100
	w.consume(60)!
	assert w.available() == 40
	w.consume(40)!
	assert w.available() == 0
}

fn test_flow_control_window_rejects_exceeding_limit() {
	mut w := new_flow_control_window(100)
	w.consume(90)!
	w.consume(20) or {
		assert err.msg().contains('flow control window exceeded')
		return
	}
	assert false, 'expected exceeding the window limit to be rejected'
}

fn test_flow_control_window_raise_limit_never_regresses() {
	mut w := new_flow_control_window(100)
	w.raise_limit(200)
	assert w.available() == 200
	w.raise_limit(150) // smaller/reordered update -- must be ignored, not an error
	assert w.available() == 200
}

fn test_receive_window_note_received_rejects_exceeding_advertised() {
	mut w := new_receive_window(100)
	w.note_received(100)!
	w.note_received(150) or {
		assert err.msg().contains('FLOW_CONTROL_ERROR')
		assert err.code() == 0x03
		assert w.received == 100
		return
	}
	assert false, 'expected exceeding the advertised limit to be rejected'
}

fn test_receive_window_note_received_is_non_regressing() {
	mut w := new_receive_window(100)
	w.note_received(80)!
	w.note_received(50)! // reordered/duplicate frame reporting a smaller cumulative total
	assert w.advertised_limit() == 100
	// A subsequent note_received with the higher value again must still work.
	w.note_received(90)!
}

fn test_zero_receive_window_cannot_grow() {
	mut w := new_receive_window(0)
	assert !w.should_advertise_more()
	w.mark_advertised(2)
	w.note_received(2)!
	w.note_read(2)
	assert !w.should_advertise_more()
}

fn test_odd_receive_window_requires_at_least_half_read() {
	for limit in [u64(1), 3, 5, max_varint - 2] {
		mut w := new_receive_window(limit)
		w.note_received(limit)!
		w.note_read(limit / 2)
		assert !w.should_advertise_more()
		w.note_read(limit / 2 + 1)
		assert w.should_advertise_more()
	}
}

fn test_receive_window_growth_stops_at_max_varint() {
	mut w := new_receive_window(max_varint - 2)
	w.note_received(max_varint - 2)!
	w.note_read(max_varint - 2)
	assert w.should_advertise_more()
	assert w.next_advertised_limit() == max_varint
	w.mark_advertised(max_varint)
	assert !w.should_advertise_more()
	assert w.next_advertised_limit() == max_varint
}

fn test_receive_window_requires_read_progress_after_each_increase() {
	mut w := new_receive_window(8)
	w.note_received(8)!
	w.note_read(8)
	assert w.should_advertise_more()
	w.mark_advertised(16)
	// The same eight bytes meet half the new limit too. Count them only once.
	assert !w.should_advertise_more()
	w.note_read(9) // capped at eight until more data arrives
	w.note_received(9)!
	w.note_read(8)
	assert !w.should_advertise_more()
	w.note_read(9)
	w.mark_advertised(16)
	w.mark_advertised(8)
	assert w.should_advertise_more()
	w.mark_advertised(24)
	assert !w.should_advertise_more()
}

fn test_receive_window_auto_growth_heuristic() {
	mut w := new_receive_window(100)
	w.note_received(100)! // data must actually arrive before the application can read it
	assert w.should_advertise_more() == false
	w.note_read(40)
	assert w.should_advertise_more() == false // less than half

	w.note_read(50)
	assert w.should_advertise_more() == true // >= half (50/100)

	next := w.next_advertised_limit()
	assert next == 200
	w.mark_advertised(next)
	assert w.advertised_limit() == 200
}

// test_receive_window_note_read_is_capped_to_received is a Phase-R
// regression for a "Local AI Review" finding on vlang/v#27882 (2026-08-11):
// note_read trusted new_total_read unconditionally, so a caller claiming to
// have read more than was ever actually received (received tracks real
// network arrival) could push w.read past w.received, letting
// should_advertise_more() grant flow-control credit for bytes that never
// arrived.
fn test_receive_window_note_read_is_capped_to_received() {
	mut w := new_receive_window(100)
	w.note_received(30)!
	w.note_read(80) // must never be trusted beyond what has actually arrived
	assert w.should_advertise_more() == false // true only if the uncapped 80 were trusted (80 >= 50)
}

fn test_receive_window_mark_advertised_never_regresses() {
	mut w := new_receive_window(100)
	w.mark_advertised(200)
	assert w.advertised_limit() == 200
	w.mark_advertised(150)
	assert w.advertised_limit() == 200
}

// test_initial_stream_limits_hand_derived_client_perspective is a
// deliberately hand-derived check (not just structural) of
// initial_send_limit_for_stream/initial_receive_limit_for_stream's
// peer-relative naming inversion, from the CLIENT's own point of view --
// the shape of bug this needs to catch is the send/receive limits or the
// local/remote fields getting swapped, which a purely structural test
// (e.g. "returns SOME value") would never catch.
fn test_initial_stream_limits_hand_derived_client_perspective() {
	peer_params := QuicTransportParameters{
		initial_max_stream_data_bidi_local:  1000 // server's own: how much CLIENT may send on SERVER-opened bidi streams
		initial_max_stream_data_bidi_remote: 2000 // server's own: how much CLIENT may send on CLIENT-opened bidi streams
		initial_max_stream_data_uni:         3000 // server's own: how much CLIENT may send on CLIENT-opened uni streams
	}
	own_params := QuicTransportParameters{
		initial_max_stream_data_bidi_local:  4000 // client's own: how much SERVER may send on CLIENT-opened bidi streams
		initial_max_stream_data_bidi_remote: 5000 // client's own: how much SERVER may send on SERVER-opened bidi streams
		initial_max_stream_data_uni:         6000 // client's own: how much SERVER may send on SERVER-opened uni streams
	}

	client_bidi := StreamId{
		value: 0
	} // client-initiated bidi
	server_bidi := StreamId{
		value: 1
	} // server-initiated bidi
	client_uni := StreamId{
		value: 2
	} // client-initiated uni (send-only for the client)
	server_uni := StreamId{
		value: 3
	} // server-initiated uni (recv-only for the client)

	// SEND limits (how much the CLIENT may send), governed by the SERVER's
	// (peer's) parameters:
	assert initial_send_limit_for_stream(client_bidi, .client, peer_params) == 2000 // peer's _bidi_remote

	assert initial_send_limit_for_stream(server_bidi, .client, peer_params) == 1000 // peer's _bidi_local

	assert initial_send_limit_for_stream(client_uni, .client, peer_params) == 3000 // peer's _uni

	// RECEIVE limits (how much the CLIENT has told the server it may
	// send), governed by the CLIENT's OWN parameters:
	assert initial_receive_limit_for_stream(client_bidi, .client, own_params) == 4000 // own _bidi_local

	assert initial_receive_limit_for_stream(server_bidi, .client, own_params) == 5000 // own _bidi_remote

	assert initial_receive_limit_for_stream(server_uni, .client, own_params) == 6000 // own _uni
}

fn test_initial_stream_limits_default_to_zero_when_absent() {
	empty := QuicTransportParameters{}
	client_bidi := StreamId{
		value: 0
	}
	assert initial_send_limit_for_stream(client_bidi, .client, empty) == 0
	assert initial_receive_limit_for_stream(client_bidi, .client, empty) == 0
}

// test_connection_vs_stream_window_interplay is the plan's own explicitly
// named test: a frame within its own stream's window can still be
// blocked by the connection-level aggregate window, and vice versa --
// both must be checked independently, and satisfying one is never enough
// on its own.
fn test_connection_vs_stream_window_interplay() {
	mut stream_window := new_flow_control_window(1000) // plenty of room at the stream level
	mut conn_window := new_flow_control_window(100) // tight at the connection level

	// A send of 100 bytes fits comfortably within the stream's own window,
	// but must still be checked against (and correctly exhausts) the
	// tighter connection-level window.
	assert stream_window.available() >= 100
	assert conn_window.available() >= 100
	stream_window.consume(100)!
	conn_window.consume(100)!
	assert conn_window.available() == 0
	assert stream_window.available() == 900 // stream itself still has room

	// A further send that the STREAM window alone would happily allow
	// must still be rejected because the CONNECTION window is exhausted --
	// checking only the stream window would incorrectly permit it.
	conn_window.consume(1) or {
		assert err.msg().contains('flow control window exceeded')
		return
	}
	assert false, 'expected the connection-level window to block a send the stream window alone would allow'
}

fn test_connection_vs_stream_window_interplay_reverse() {
	// Mirror scenario: connection-level window has plenty of room, but
	// THIS stream's own window is tight -- the stream-level check must
	// independently block it even though the connection level wouldn't.
	mut stream_window := new_flow_control_window(50)
	mut conn_window := new_flow_control_window(10000)

	stream_window.consume(50)!
	conn_window.consume(50)!
	assert stream_window.available() == 0
	assert conn_window.available() == 9950

	stream_window.consume(1) or {
		assert err.msg().contains('flow control window exceeded')
		return
	}
	assert false, 'expected the stream-level window to block a send the connection window alone would allow'
}

fn test_stream_id_category_derivation_all_four_combinations() {
	client_bidi := StreamId{
		value: 0
	}
	assert client_bidi.initiator() == .client
	assert client_bidi.direction() == .bidirectional

	server_bidi := StreamId{
		value: 1
	}
	assert server_bidi.initiator() == .server
	assert server_bidi.direction() == .bidirectional

	client_uni := StreamId{
		value: 2
	}
	assert client_uni.initiator() == .client
	assert client_uni.direction() == .unidirectional

	server_uni := StreamId{
		value: 3
	}
	assert server_uni.initiator() == .server
	assert server_uni.direction() == .unidirectional

	// Successive streams in a category are always +4.
	next_client_bidi := StreamId{
		value: 4
	}
	assert next_client_bidi.initiator() == .client
	assert next_client_bidi.direction() == .bidirectional
}

fn assert_first_stream_id_round_trips(initiator StreamInitiator, direction StreamDirection) {
	id := StreamId{
		value: first_stream_id_of(initiator, direction)
	}
	assert id.initiator() == initiator
	assert id.direction() == direction
}

fn test_first_stream_id_of_matches_category_derivation() {
	assert_first_stream_id_round_trips(.client, .bidirectional)
	assert_first_stream_id_round_trips(.server, .bidirectional)
	assert_first_stream_id_round_trips(.client, .unidirectional)
	assert_first_stream_id_round_trips(.server, .unidirectional)
}

fn test_is_locally_initiated_for_both_roles() {
	client_bidi := StreamId{
		value: 0
	}
	assert client_bidi.is_locally_initiated(.client) == true
	assert client_bidi.is_locally_initiated(.server) == false

	server_uni := StreamId{
		value: 3
	}
	assert server_uni.is_locally_initiated(.client) == false
	assert server_uni.is_locally_initiated(.server) == true
}

fn test_new_quic_stream_bidi_gets_both_halves_regardless_of_initiator() {
	client_bidi_id := StreamId{
		value: 0
	}
	s1 := new_quic_stream(client_bidi_id, .client)
	assert s1.has_send()
	assert s1.has_recv()

	server_bidi_id := StreamId{
		value: 1
	}
	s2 := new_quic_stream(server_bidi_id, .client)
	assert s2.has_send()
	assert s2.has_recv()
}

fn test_new_quic_stream_locally_initiated_uni_is_send_only() {
	client_uni_id := StreamId{
		value: 2
	}
	s := new_quic_stream(client_uni_id, .client)
	assert s.has_send()
	assert !s.has_recv()
}

// test_new_quic_stream_peer_initiated_uni_is_recv_only is the plan's own
// explicitly named test: "even client-first phase must correctly receive
// server-initiated unidirectional streams from day one" -- confirms a
// server-initiated uni stream, from the client's own perspective, has
// exactly a receive half and no send half (this client can never send on
// a stream the SERVER opened unidirectionally).
fn test_new_quic_stream_peer_initiated_uni_is_recv_only() {
	server_uni_id := StreamId{
		value: 3
	}
	s := new_quic_stream(server_uni_id, .client)
	assert !s.has_send()
	assert s.has_recv()
}

fn test_quic_stream_set_get_or_create_auto_creates_lower_numbered_streams() {
	mut set := new_quic_stream_set(.client)
	// Stream 9 is server-initiated bidi (9 & 0x03 == 1), the 3rd stream in
	// that category (ids 1, 5, 9). Referencing it directly must also
	// create 1 and 5.
	stream := set.get_or_create(9, 100)!
	assert stream.id.value == 9
	assert set.len() == 3
	assert set.get(1) != none
	assert set.get(5) != none
	assert set.get(9) != none
}

fn test_quic_stream_set_get_or_create_rejects_locally_initiated_unknown_id() {
	mut set := new_quic_stream_set(.client)
	// Stream 0 is client-initiated bidi -- this client's own to open, not
	// something a peer frame referencing it can conjure into existence.
	set.get_or_create(0, 100) or {
		assert err.msg().contains('STREAM_STATE_ERROR')
		return
	}
	assert false, 'expected referencing an unopened locally-initiated stream to be rejected'
}

fn test_quic_stream_set_get_or_create_enforces_max_streams_limit() {
	mut set := new_quic_stream_set(.client)
	// Server-initiated bidi streams: 1, 5, 9, 13, ... -- id 13 is the 4th
	// (index 3), requiring max_streams >= 4.
	set.get_or_create(13, 4)! // exactly at the limit: allowed
	assert set.len() == 4

	mut set2 := new_quic_stream_set(.client)
	set2.get_or_create(13, 3) or {
		assert err.msg().contains('STREAM_LIMIT_ERROR')
		return
	}
	assert false, 'expected exceeding max_streams to be rejected'
}

fn test_open_local_stream_allocates_sequential_ids() {
	mut set := new_quic_stream_set(.client)
	first := set.open_local_stream(.bidirectional)
	assert first.id.value == 0
	second := set.open_local_stream(.bidirectional)
	assert second.id.value == 4
	third := set.open_local_stream(.bidirectional)
	assert third.id.value == 8

	// A separate counter for uni streams, starting at the uni base (2 for
	// client), independent of the bidi counter above.
	uni_first := set.open_local_stream(.unidirectional)
	assert uni_first.id.value == 2
	uni_second := set.open_local_stream(.unidirectional)
	assert uni_second.id.value == 6

	assert set.len() == 5
	assert set.get(0) != none
}

fn test_open_local_stream_registers_in_the_set() {
	mut set := new_quic_stream_set(.client)
	opened := set.open_local_stream(.bidirectional)
	found := set.get(opened.id.value) or {
		assert false, 'expected open_local_stream to register the stream'
		return
	}
	assert found.id.value == opened.id.value
}

fn test_quic_stream_set_get_returns_none_for_unknown_stream() {
	set := new_quic_stream_set(.client)
	assert set.get(0) == none
}

fn test_send_half_state_transitions() {
	mut h := StreamSendHalf{}
	assert h.state == .ready
	h.mark_data_queued()
	assert h.state == .send
	h.mark_fin_sent(100)
	assert h.state == .data_sent
	assert h.final_size or { 0 } == 100
}

fn test_send_half_reset_from_ready() {
	mut h := StreamSendHalf{}
	h.mark_reset_sent(7)
	assert h.state == .reset_sent
	assert h.error_code or { 0 } == 7
}

const recv_half_data = [u8(1), 2, 3, 4, 5]

fn test_recv_half_state_transitions_data_then_fin() {
	mut h := StreamRecvHalf{
		reassembler: new_stream_reassembler()
	}
	assert h.state == .recv
	h.note_data(0, recv_half_data[..3])!
	assert h.state == .recv // final size still unknown

	h.note_size_known(3)!
	assert h.state == .data_recvd // all 3 bytes already present
}

fn test_recv_half_state_transitions_fin_before_all_data() {
	mut h := StreamRecvHalf{
		reassembler: new_stream_reassembler()
	}
	h.note_size_known(5)!
	assert h.state == .size_known // final size known, but no data yet

	h.note_data(0, recv_half_data)!
	assert h.state == .data_recvd
}

// test_send_half_reset_sent_does_not_regress_from_data_recvd and its
// reset_recvd sibling below are Phase-R regressions for a "Local AI Review"
// finding on vlang/v#27882 (2026-08-11): RFC 9000 §3.1's Sending Stream
// State Machine draws "Send RESET_STREAM" only from Ready/Send/Data Sent,
// and its prose states a sender MUST NOT send RESET_STREAM from a terminal
// state (Data Recvd or Reset Recvd) -- mark_reset_sent had no such guard.
fn test_send_half_reset_sent_does_not_regress_from_data_recvd() {
	mut h := StreamSendHalf{}
	h.mark_fin_sent(100)
	h.state = .data_recvd // simulate all data ACKed
	h.mark_reset_sent(7)
	assert h.state == .data_recvd
}

fn test_send_half_reset_sent_does_not_regress_from_reset_recvd() {
	mut h := StreamSendHalf{}
	h.mark_reset_sent(7)
	h.state = .reset_recvd // simulate the RESET_STREAM's own ACK arriving
	h.mark_reset_sent(9)
	assert h.state == .reset_recvd
	assert h.error_code or { 0 } == 7 // unchanged from the original reset
}

fn test_recv_half_reset_recvd() {
	mut h := StreamRecvHalf{
		reassembler: new_stream_reassembler()
	}
	h.mark_reset_recvd(4, 10)!
	assert h.state == .reset_recvd
	assert h.error_code or { 0 } == 4
	assert h.final_size or { 0 } == 10
}

// test_recv_half_reset_recvd_rejects_final_size_smaller_than_already_received
// and its established-final-size sibling below are Phase-R regressions for a
// "Local AI Review" finding on vlang/v#27882 (2026-08-11): mark_reset_recvd
// never reconciled RESET_STREAM's own Final Size field against the
// reassembler (RFC 9000 §4.5), unlike note_size_known's identical
// obligation for a FIN-carrying STREAM frame's final size.
fn test_recv_half_reset_recvd_rejects_final_size_smaller_than_already_received() {
	mut h := StreamRecvHalf{
		reassembler: new_stream_reassembler()
	}
	h.note_data(0, recv_half_data)!
	h.mark_reset_recvd(4, 3) or {
		assert err.msg().contains('FINAL_SIZE_ERROR')
		return
	}
	assert false, 'expected a reset final size smaller than already-received data to be rejected'
}

fn test_recv_half_reset_recvd_rejects_final_size_conflicting_with_known_final_size() {
	mut h := StreamRecvHalf{
		reassembler: new_stream_reassembler()
	}
	h.note_size_known(10)!
	h.mark_reset_recvd(4, 20) or {
		assert err.msg().contains('FINAL_SIZE_ERROR')
		return
	}
	assert false, 'expected a reset final size disagreeing with an established final size to be rejected'
}

// test_recv_half_reset_recvd_is_not_clobbered_by_a_reordered_data_frame and
// its note_size_known sibling below are Phase-R regressions for a Copilot
// finding on vlang/v#27882 (pullrequestreview-4888843234): RFC 9000 §3.2's
// Receive Stream State Machine makes Reset Recvd terminal -- a STREAM frame
// that raced ahead of the RESET_STREAM on the wire and arrives afterward
// must not be allowed to promote the half back to data_recvd.
fn test_recv_half_reset_recvd_is_not_clobbered_by_a_reordered_data_frame() {
	mut h := StreamRecvHalf{
		reassembler: new_stream_reassembler()
	}
	h.mark_reset_recvd(4, 10)!
	h.note_data(0, recv_half_data)!
	assert h.state == .reset_recvd
}

fn test_recv_half_reset_recvd_is_not_clobbered_by_a_reordered_size_known_frame() {
	mut h := StreamRecvHalf{
		reassembler: new_stream_reassembler()
	}
	h.mark_reset_recvd(4, 10)!
	h.note_size_known(5)!
	assert h.state == .reset_recvd
}

const stream_hello = fixture_bytes('hello')
const stream_world = fixture_bytes('world')
const stream_hello_world = fixture_bytes('helloworld')
const stream_hello_space_world = fixture_bytes('hello world')
const final_size_fragment = [u8(1), 2, 3, 4]

fn test_stream_reassembler_in_order() {
	mut r := new_stream_reassembler()
	r.add(0, stream_hello)!
	r.add(5, stream_world)!
	assert r.data() == stream_hello_world
	assert r.consumed_len() == 10
}

fn test_stream_reassembler_out_of_order() {
	mut r := new_stream_reassembler()
	r.add(5, stream_world)!
	assert r.consumed_len() == 0
	r.add(0, stream_hello)!
	assert r.data() == stream_hello_world
}

fn test_stream_reassembler_tolerates_identical_overlap() {
	mut r := new_stream_reassembler()
	r.add(0, stream_hello)!
	r.add(0, stream_hello)!
	assert r.data() == stream_hello
	r.add(3, stream_hello_space_world[3..])!
	assert r.data() == stream_hello_space_world
}

fn test_stream_reassembler_reuses_pending_bytes_for_retransmissions() {
	mut r := new_stream_reassembler()
	r.add(5, stream_world)!
	r.add(5, stream_world)!
	r.add(6, stream_world[1..4])!
	assert r.pending.len == 1
	r.add(0, stream_hello)!
	assert r.data() == stream_hello_world
	assert r.pending.len == 0
}

fn fixture_bytes(text string) []u8 {
	// The reassembler copies incoming data and assertions only read these literal views.
	return unsafe { text.str.vbytes(text.len) }
}

fn test_stream_reassembler_bridges_matching_pending_fragments() {
	mut r := new_stream_reassembler()
	r.add(8, fixture_bytes('hij'))!
	r.add(1, fixture_bytes('abcd'))!
	r.add(3, fixture_bytes('cdefgh'))!
	assert r.pending.len == 1
	r.add(0, fixture_bytes('0'))!
	assert r.data() == fixture_bytes('0abcdefghij')
}

fn test_stream_reassembler_partial_overlap_counts_shared_bytes_once() {
	mut r := new_stream_reassembler()
	data := []u8{len: int(max_stream_buffered_bytes), init: u8(index)}
	r.add(1, data[..100])!
	r.add(51, data[50..])!
	assert r.pending.len == 1
	assert r.pending[0].data == data
}

fn test_stream_reassembler_rejected_partial_merge_keeps_original() {
	mut r := new_stream_reassembler()
	r.add(1, fixture_bytes('ab'))!
	data := []u8{len: int(max_stream_buffered_bytes), init: u8(98)}
	r.add(2, data) or {
		assert err.msg().contains('buffering limit')
		r.add(0, fixture_bytes('0'))!
		assert r.data() == fixture_bytes('0ab')
		return
	}
	assert false, 'expected oversized merge to be rejected'
}

fn test_stream_reassembler_partial_overlap_at_fragment_limit() {
	mut r := new_stream_reassembler()
	r.add(2, fixture_bytes('bc'))!
	filler := fixture_bytes('x')
	for i in 1 .. max_stream_pending_fragments {
		r.add(u64(10 + 2 * i), filler)!
	}
	r.add(1, fixture_bytes('ab'))!
	assert r.pending.len == max_stream_pending_fragments
	r.add(0, fixture_bytes('0'))!
	assert r.data() == fixture_bytes('0abc')
}

fn test_stream_reassembler_larger_retransmission_replaces_full_queue() {
	mut r := new_stream_reassembler()
	tail := []u8{len: max_stream_pending_fragments * 2, init: u8(index)}
	for i in 0 .. max_stream_pending_fragments {
		r.add(u64(1 + 2 * i), tail[2 * i..2 * i + 1])!
	}
	assert r.pending.len == max_stream_pending_fragments
	r.add(1, tail)!
	assert r.pending.len == 1
	r.add(0, [u8(42)])!
	assert r.data()[1..] == tail
	assert r.pending.len == 0
}

fn test_stream_reassembler_replacement_checks_net_buffered_bytes() {
	mut r := new_stream_reassembler()
	data := []u8{len: int(max_stream_buffered_bytes), init: 42}
	r.add(2, data[..10])!
	r.add(1, data)!
	assert r.pending.len == 1
	assert r.pending[0].data == data
}

fn test_stream_reassembler_rejected_replacement_preserves_pending_data() {
	mut r := new_stream_reassembler()
	r.add(2, stream_world)!
	mut oversized := []u8{len: int(max_stream_buffered_bytes) + 1}
	copy(mut oversized[1..], stream_world)
	r.add(1, oversized) or {
		assert err.msg().contains('buffering limit')
		r.add(0, fixture_bytes('ab'))!
		assert r.data() == fixture_bytes('abworld')
		return
	}
	assert false, 'expected oversized replacement to be rejected'
}

fn test_stream_reassembler_larger_retransmission_preserves_conflicts() {
	mut r := new_stream_reassembler()
	r.add(5, stream_world[..2])!
	r.add(7, fixture_bytes('XX'))!
	r.add(9, stream_world[4..])!
	r.add(5, stream_world)!
	assert r.pending.len == 2
	r.add(0, stream_hello) or {
		assert err.msg().contains('retransmission mismatch')
		return
	}
	assert false, 'expected conflicting pending bytes to be rejected'
}

fn test_stream_reassembler_checks_bytes_of_contained_retransmission() {
	mut r := new_stream_reassembler()
	r.add(5, stream_world)!
	r.add(6, fixture_bytes('XXX'))!
	r.add(0, stream_hello) or {
		assert err.msg().contains('retransmission mismatch')
		return
	}
	assert false, 'expected conflicting pending bytes to be rejected'
}

fn test_stream_reassembler_rejects_mismatched_overlap() {
	mut r := new_stream_reassembler()
	r.add(0, stream_hello)!
	r.add(3, fixture_bytes('XX world')) or {
		assert err.msg().contains('retransmission mismatch')
		return
	}
	assert false, 'expected a mismatched overlap to be rejected'
}

fn test_stream_reassembler_rejects_mismatch_between_two_pending_fragments() {
	mut r := new_stream_reassembler()
	first := []u8{len: 4, init: 0x41}
	second := []u8{len: 4, init: 0x42}
	r.add(10, first)!
	r.add(12, second)!
	r.add(0, fixture_bytes('0123456789')) or {
		assert err.msg().contains('retransmission mismatch')
		return
	}
	assert false, 'expected the pending-fragment mismatch to be rejected once promoted'
}

fn test_stream_reassembler_discard_frees_held_window_and_preserves_consumed_len() {
	mut r := new_stream_reassembler()
	r.add(0, stream_hello_world)!
	r.discard(5)!
	assert r.data() == stream_world
	assert r.consumed_len() == 10 // unchanged -- discard doesn't un-receive data
}

fn test_stream_reassembler_discard_is_idempotent_for_a_stale_base() {
	mut r := new_stream_reassembler()
	r.add(0, stream_hello_world)!
	r.discard(5)!
	r.discard(5)! // same value again
	r.discard(2)! // an OLDER value -- also a no-op, not a regression
	assert r.data() == stream_world
}

fn test_stream_reassembler_discard_rejects_base_beyond_consumed_len() {
	mut r := new_stream_reassembler()
	r.add(0, stream_hello)!
	r.discard(10) or {
		assert err.msg().contains('exceeds consumed_len')
		return
	}
	assert false, 'expected discard() past consumed_len to be rejected'
}

fn test_stream_reassembler_tolerates_retransmission_of_already_discarded_data() {
	mut r := new_stream_reassembler()
	r.add(0, stream_hello_world)!
	r.discard(5)!
	// A retransmission of "hello" (now entirely below base_offset) must be
	// tolerated silently -- there's nothing left to validate it against,
	// and a compliant peer retransmitting already-consumed bytes is normal.
	r.add(0, stream_hello)!
	assert r.data() == stream_world
}

fn test_stream_reassembler_validates_retransmission_straddling_the_discard_boundary() {
	mut r := new_stream_reassembler()
	r.add(0, stream_hello_world)!
	r.discard(5)!
	// "hello" + "wor" -- the "hello" prefix is below base_offset (skipped),
	// "wor" straddles into the still-held window and must still be
	// validated against it.
	r.add(0, fixture_bytes('helloXXX')) or {
		assert err.msg().contains('retransmission mismatch')
		return
	}
	assert false, 'expected a mismatch straddling the discard boundary to be rejected'
}

// test_stream_reassembler_rejects_data_beyond_buffering_limit is a
// Phase-R regression for a Copilot finding on vlang/v#27882
// (pullrequestreview-4888843234): the cap must bound BUFFERED-BUT-NOT-YET-
// CONSUMED bytes, not the wire offset a fragment happens to land at -- a
// single small out-of-order fragment landing near a large offset (the
// scenario this test originally covered) is now correctly ACCEPTED (it's
// a legitimate, cheap-to-buffer fragment regardless of where in the stream
// it lands); only the actual pending-byte SUM exceeding the cap is
// rejected.
fn test_stream_reassembler_rejects_data_beyond_buffering_limit() {
	mut r := new_stream_reassembler()
	offset := max_stream_buffered_bytes - 2
	oversized := []u8{len: int(max_stream_buffered_bytes) + 1}
	r.add(offset, oversized[..100])! // accepted: a small fragment, regardless of its offset

	mut r2 := new_stream_reassembler()
	r2.add(u64(1) << 30, oversized) or {
		assert err.msg().contains('buffering limit')
		return
	}
	assert false, 'expected pending data exceeding the buffering limit to be rejected'
}

fn test_stream_reassembler_pending_shares_limit_with_readable_data() {
	mut r := new_stream_reassembler()
	r.add(0, stream_hello)!
	tail := []u8{len: int(max_stream_buffered_bytes) - stream_hello.len + 1}
	r.add(6, tail) or {
		assert err.msg().contains('buffering limit')
		assert r.pending.len == 0
		r.discard(1)!
		r.add(6, tail)!
		assert r.pending.len == 1
		return
	}
	assert false, 'expected pending and readable data to share the byte limit'
}

fn test_stream_reassembler_gap_fill_checks_limit_before_appending() {
	mut r := new_stream_reassembler()
	head := []u8{len: int(max_stream_buffered_bytes) - 1}
	r.add(max_stream_buffered_bytes - 1, fixture_bytes('xy'))!
	r.add(0, head) or {
		assert err.msg().contains('buffering limit')
		assert r.consumed_len() == 0
		assert r.pending.len == 1
		r.add(0, head[..head.len - 1])!
		r.discard(1)!
		r.add(max_stream_buffered_bytes - 2, fixture_bytes('a'))!
		assert r.data().len == int(max_stream_buffered_bytes)
		assert r.data()[r.data().len - 3..] == fixture_bytes('axy')
		return
	}
	assert false, 'expected filling the gap to exceed the byte limit'
}

fn test_stream_reassembler_readable_growth_reserves_distant_pending_data() {
	mut r := new_stream_reassembler()
	r.add(u64(1) << 30, fixture_bytes('x'))!
	head := []u8{len: int(max_stream_buffered_bytes)}
	r.add(0, head) or {
		assert err.msg().contains('buffering limit')
		assert r.consumed_len() == 0
		r.add(0, head[..head.len - 1])!
		return
	}
	assert false, 'expected pending data to count against readable growth'
}

fn test_stream_reassembler_gap_fill_counts_pending_overlap_once() {
	mut r := new_stream_reassembler()
	data := []u8{len: int(max_stream_buffered_bytes), init: u8(index)}
	r.add(5, data[5..])!
	r.add(0, data[..10])!
	assert r.pending.len == 0
	assert r.data() == data
}

// test_stream_reassembler_supports_streams_larger_than_the_buffering_limit
// is the Phase-R reproduction proper: with discard() freeing consumed
// bytes as the caller goes, a stream's TOTAL size can exceed
// max_stream_buffered_bytes -- the exact scenario the pre-fix cap (which
// bounded absolute stream position, not buffered memory) made impossible
// even for entirely in-order data.
fn test_stream_reassembler_supports_streams_larger_than_the_buffering_limit() {
	mut r := new_stream_reassembler()
	chunk := []u8{len: 32 * 1024, init: 0x41}
	mut offset := u64(0)
	for offset < max_stream_buffered_bytes {
		r.add(offset, chunk)!
		offset += u64(chunk.len)
		r.discard(offset)! // simulate the application immediately consuming each chunk
	}
	assert r.consumed_len() == max_stream_buffered_bytes
	assert r.data().len == 0

	// Cross the old absolute limit with a shorter final chunk.
	tail := chunk[..10 * 1024]
	r.add(offset, tail)!
	assert r.data() == tail
	r.discard(offset + u64(tail.len))!
	assert r.data().len == 0
	assert r.consumed_len() == max_stream_buffered_bytes + u64(tail.len)
}

fn test_stream_reassembler_rejects_too_many_pending_fragments() {
	mut r := new_stream_reassembler()
	fragment := [u8(0x42)]
	limit := max_stream_pending_fragments
	for i in 0 .. limit {
		r.add(u64(2 + i * 2), fragment)!
	}
	assert r.pending.len == limit
	// A retransmission needs no new slot even when the queue is full.
	r.add(2, fragment)!
	assert r.pending.len == limit
	r.add(u64(2 + limit * 2), [u8(0x43)]) or {
		assert err.msg().contains('too many out-of-order fragments')
		assert r.pending.len == limit
		assert r.pending.all(it.data == fragment)
		return
	}
	assert false, 'expected the first fragment beyond the limit to be rejected'
}

fn test_stream_reassembler_note_final_size_basic_and_is_finished() {
	mut r := new_stream_reassembler()
	assert r.is_finished() == false
	r.add(0, stream_hello)!
	assert r.is_finished() == false
	r.note_final_size(5)!
	assert r.is_finished() == true
}

fn test_stream_reassembler_note_final_size_before_all_data_arrives() {
	mut r := new_stream_reassembler()
	r.note_final_size(5)!
	assert r.is_finished() == false
	r.add(0, stream_hello)!
	assert r.is_finished() == true
}

fn test_stream_reassembler_note_final_size_is_idempotent_for_same_value() {
	mut r := new_stream_reassembler()
	r.note_final_size(10)!
	r.note_final_size(10)! // e.g. a retransmitted FIN -- must not error
	assert r.is_finished() == false
}

fn test_stream_reassembler_rejects_final_size_smaller_than_received() {
	mut r := new_stream_reassembler()
	r.add(0, stream_hello_space_world)! // 11 bytes
	r.note_final_size(5) or {
		assert err.msg().contains('FINAL_SIZE_ERROR')
		return
	}
	assert false, 'expected a final size smaller than already-received data to be rejected'
}

fn test_stream_reassembler_rejects_conflicting_final_size() {
	mut r := new_stream_reassembler()
	r.note_final_size(100)!
	r.note_final_size(200) or {
		assert err.msg().contains('FINAL_SIZE_ERROR')
		return
	}
	assert false, 'expected a changed final size to be rejected'
}

fn test_stream_reassembler_rejects_final_size_conflicting_with_pending_fragment() {
	mut r := new_stream_reassembler()
	r.add(50, final_size_fragment[..3])! // pending: covers offset [50,53)
	r.note_final_size(52) or {
		assert err.msg().contains('FINAL_SIZE_ERROR')
		return
	}
	assert false, 'expected a final size conflicting with a pending fragment to be rejected'
}

fn test_stream_reassembler_add_rejects_data_beyond_known_final_size() {
	mut r := new_stream_reassembler()
	r.note_final_size(10)!
	r.add(8, final_size_fragment) or {
		assert err.msg().contains('FINAL_SIZE_ERROR')
		return
	}
	assert false, 'expected data extending past a known final size to be rejected'
}

fn (mut e QpackEncoder) encode_test_field(stream_id u64, line QpackFieldLine) !QpackEncodedFieldSection {
	lines := [line]
	return e.encode_field_section(stream_id, lines)
}

fn test_qpack_is_sensitive_matches_known_fields() {
	assert qpack_is_sensitive('cookie')
	assert qpack_is_sensitive('authorization')
	assert qpack_is_sensitive('proxy-authorization')
	assert !qpack_is_sensitive('user-agent')
	assert !qpack_is_sensitive('accept')
}

fn test_encoder_never_index_line_matching_static_entry_uses_literal_with_name_ref_not_indexed() {
	// Mirrors net.http's h2_hpack.v `encode_field`: `if exact && !sensitive`
	// withholds a FULLY indexed representation (static or dynamic) for a
	// never_index line -- even one that exactly matches a static entry --
	// while a NAME-only static reference stays available. Same policy,
	// kept consistent across both compression schemes in this codebase.
	mut e := new_qpack_encoder()
	e.set_capacity(1000, 1000) or { panic('${err}') }
	result := e.encode_test_field(0,
		name:        ':method'
		value:       'GET'
		never_index: true
	)!
	mut expected := [u8(0x00), 0x00] // RIC=0, Base=0 -- no dynamic table reference at all
	expected << encode_literal_with_name_ref(true, true, 15, 'GET') // static name index 15 = :method
	assert result.field_section == expected
	assert e.dynamic_table.insert_count() == 0

	// Confirm it decodes back correctly too.
	mut dec := new_qpack_decoder(1000)
	decoded := dec.decode_field_section(0, result.field_section) or { panic('${err}') }
	assert decoded.lines[0].name == ':method'
	assert decoded.lines[0].value == 'GET'
	assert decoded.lines[0].never_index
}

fn test_encoder_never_index_line_is_not_inserted_into_dynamic_table() {
	mut e := new_qpack_encoder()
	e.set_capacity(1000, 1000) or { panic('${err}') }
	result := e.encode_test_field(0,
		name:        'authorization'
		value:       'Bearer secret-token'
		never_index: true
	)!
	assert e.dynamic_table.insert_count() == 0
	assert result.encoder_instructions.len == 0
}

fn test_encoder_sensitive_field_never_inserted_even_without_caller_flag() {
	// Defense-in-depth parity with h2_hpack.v's `encode_field`, which applies
	// `h2_is_sensitive` unconditionally: a caller that forgets to set
	// `never_index: true` on a Cookie/Authorization field must still not have
	// it inserted into the dynamic table.
	mut e := new_qpack_encoder()
	e.set_capacity(1000, 1000) or { panic('${err}') }
	result := e.encode_test_field(0,
		name:  'cookie'
		value: 'session=super-secret-value'
		// never_index deliberately left false here.
	)!
	assert e.dynamic_table.insert_count() == 0
	assert result.encoder_instructions.len == 0

	mut dec := new_qpack_decoder(1000)
	decoded := dec.decode_field_section(0, result.field_section) or { panic('${err}') }
	assert decoded.lines[0].name == 'cookie'
	assert decoded.lines[0].value == 'session=super-secret-value'
	assert decoded.lines[0].never_index
}

fn test_encoder_exact_static_match_never_touches_dynamic_table() {
	mut e := new_qpack_encoder()
	e.set_capacity(1000, 1000) or { panic('${err}') }
	result := e.encode_test_field(0,
		name:  ':method'
		value: 'GET'
	)!
	assert e.dynamic_table.insert_count() == 0
	assert result.field_section.len > 0
	// Decode it back to confirm it round-trips through a fresh decoder.
	mut dec := new_qpack_decoder(1000)
	decoded := dec.decode_field_section(0, result.field_section) or { panic('${err}') }
	assert decoded.lines[0].name == ':method'
	assert decoded.lines[0].value == 'GET'
}

fn test_encoder_zero_capacity_never_inserts_or_emits_instructions() {
	mut e := new_qpack_encoder()
	// peer_max_table_capacity defaults to 0 (never called set_capacity).
	result := e.encode_test_field(0,
		name:  'x-custom'
		value: 'value'
	)!
	assert e.dynamic_table.insert_count() == 0
	assert result.encoder_instructions.len == 0
}

fn test_encoder_set_capacity_rejects_exceeding_peer_max() {
	mut e := new_qpack_encoder()
	if _ := e.set_capacity(500, 100) {
		assert false, 'expected an error: requested capacity exceeds peer max'
	}
}

fn test_encoder_set_capacity_rejects_exceeding_implementation_limit() {
	mut e := new_qpack_encoder()
	huge := u64(qpack_max_dynamic_table_capacity_bytes) + 1
	if _ := e.set_capacity(huge, huge) {
		assert false, 'expected an error: exceeds implementation limit'
	}
}

fn test_encoder_full_round_trip_through_decoder_with_insertion() {
	mut e := new_qpack_encoder()
	cap_instr := e.set_capacity(1000, 1000) or { panic('${err}') }
	mut dec := new_qpack_decoder(1000)
	// A real caller must forward the Set Dynamic Table Capacity instruction
	// itself, same as any other encoder-stream bytes -- the decoder's own
	// mirrored table capacity stays 0 until it does (RFC 9204 §3.2.2's
	// "initial capacity is zero" applies independently on each side).
	dec.apply_encoder_instruction(cap_instr) or { panic('${err}') }

	result := e.encode_test_field(5,
		name:  'x-custom-header'
		value: 'custom-value'
	)!
	assert result.encoder_instructions.len > 0 // new name+value -> should insert

	applied := dec.apply_encoder_instruction(result.encoder_instructions) or { panic('${err}') }
	assert applied.applied
	assert applied.consumed == result.encoder_instructions.len

	dec_result := dec.decode_field_section(5, result.field_section) or { panic('${err}') }
	assert !dec_result.blocked
	assert dec_result.lines[0].name == 'x-custom-header'
	assert dec_result.lines[0].value == 'custom-value'
}

fn test_encoder_note_section_acknowledged_releases_references_and_advances_known_received_count() {
	mut e := new_qpack_encoder()
	e.set_capacity(1000, 1000) or { panic('${err}') }
	result := e.encode_test_field(1,
		name:  'x-a'
		value: '1'
	)!
	assert result.encoder_instructions.len > 0
	assert e.unacked.len == 1
	e.note_section_acknowledged(1) or { panic('${err}') }
	assert e.unacked.len == 0
	assert e.known_received_count == 1
}

fn test_encoder_note_section_acknowledged_errors_on_unknown_stream() {
	mut e := new_qpack_encoder()
	if _ := e.note_section_acknowledged(999) {
		assert false, 'expected an error: nothing outstanding on stream 999'
	} else {
		assert err.code() == int(QpackErrorCode.decoder_stream_error)
	}
}

fn test_encoder_note_stream_cancelled_releases_without_advancing_known_received_count() {
	mut e := new_qpack_encoder()
	e.set_capacity(1000, 1000) or { panic('${err}') }
	e.encode_test_field(2,
		name:  'x-b'
		value: '2'
	)!
	before := e.known_received_count
	e.note_stream_cancelled(2)
	assert e.known_received_count == before
	assert e.unacked.len == 0
}

fn test_encoder_note_insert_count_increment_rejects_zero() {
	mut e := new_qpack_encoder()
	if _ := e.note_insert_count_increment(0) {
		assert false, 'expected an error for a zero increment'
	} else {
		assert err.code() == int(QpackErrorCode.decoder_stream_error)
	}
}

fn test_encoder_note_insert_count_increment_rejects_exceeding_actual_inserts() {
	mut e := new_qpack_encoder()
	if _ := e.note_insert_count_increment(1) {
		assert false, 'expected an error: nothing has been inserted yet'
	} else {
		assert err.code() == int(QpackErrorCode.decoder_stream_error)
	}
}

fn test_phase_r_dynamic_name_reference_without_insertion_tracks_required_insert_count() {
	mut e := new_qpack_encoder()
	entry_a_size := qpack_entry_size('x-custom', 'original')
	cap_instr := e.set_capacity(u64(entry_a_size), u64(entry_a_size)) or { panic('${err}') }
	mut dec := new_qpack_decoder(u64(entry_a_size))
	dec.apply_encoder_instruction(cap_instr) or { panic('${err}') }

	first := e.encode_test_field(1,
		name:  'x-custom'
		value: 'original'
	)!
	assert first.encoder_instructions.len > 0 // confirms it actually got inserted

	e.note_section_acknowledged(1) or { panic('${err}') }

	// Same NAME, a value long enough that entry_size exceeds the 1-entry
	// capacity even after evicting everything -- can_insert must return
	// false, forcing the "use existing dynamic NAME reference, emit
	// literal" path this bug skips all tracking for.
	long_value := 'a-value-far-too-long-to-ever-fit-in-this-tiny-table'
	assert qpack_entry_size('x-custom', long_value) > entry_a_size

	second := e.encode_test_field(2,
		name:  'x-custom'
		value: long_value
	)!

	dec.apply_encoder_instruction(first.encoder_instructions) or { panic('${err}') }
	result := dec.decode_field_section(2, second.field_section) or {
		panic('BUG REPRODUCED: decoder rejected a field section the encoder itself produced: ${err}')
	}
	assert !result.blocked
	assert result.lines[0].value == long_value
}

fn test_phase_r_set_capacity_rejects_reducing_below_a_referenced_entry() {
	// Luna P1: QpackEncoder.set_capacity can evict entries with outstanding
	// references. It calls dynamic_table.set_capacity() unconditionally,
	// which evicts oldest-first purely on cur_size > capacity -- unlike
	// insert(), which goes through can_insert() first specifically to
	// simulate eviction safety (RFC 9204 SS2.1.1: an entry with any
	// outstanding reference, or not yet acknowledged, must not be evicted)
	// before committing to it.
	mut e := new_qpack_encoder()
	e.set_capacity(100, 100) or { panic('${err}') }
	e.encode_test_field(1,
		name:  'x'
		value: '1'
	)!
	assert e.dynamic_table.insert_count() == 1

	// abs 0 now has ref_count 1 (added by encode_field_section) and is
	// unacknowledged (known_received_count is still 0) -- RFC 9204 SS2.1.1
	// forbids evicting it. Capacity 10 can't hold the 34-byte entry, so
	// this reduction must be rejected outright, not silently applied by
	// evicting the still-referenced entry.
	e.set_capacity(10, 100) or {}
	got := e.dynamic_table.get(0) or {
		panic('BUG REPRODUCED: entry evicted by set_capacity while still referenced and unacknowledged: ${err}')
	}
	assert got.name == 'x'
	assert got.value == '1'
	assert e.dynamic_table.capacity() == 100 // the resize itself must not have taken effect
}

fn test_encode_decode_set_dynamic_table_capacity_roundtrip() {
	capacities := [u64(0), 1, 63, 64, 220, 1_000_000]!
	for cap in capacities {
		buf := encode_qpack_set_dynamic_table_capacity(cap)
		decoded := decode_qpack_encoder_instruction(buf) or { panic('cap=${cap}: ${err}') }
		assert decoded.has_instruction
		assert decoded.consumed == buf.len
		match decoded.instr {
			QpackSetDynamicTableCapacity {
				assert decoded.instr.capacity == cap
			}
			else {
				assert false, 'expected QpackSetDynamicTableCapacity'
			}
		}
	}
}

fn test_encode_decode_insert_with_name_ref_static_roundtrip() {
	buf := encode_qpack_insert_with_name_ref(true, 42, 'value here')
	decoded := decode_qpack_encoder_instruction(buf) or { panic('${err}') }
	assert decoded.has_instruction
	assert decoded.consumed == buf.len
	match decoded.instr {
		QpackInsertWithNameRef {
			assert decoded.instr.is_static
			assert decoded.instr.name_index == 42
			assert decoded.instr.value == 'value here'
		}
		else {
			assert false, 'expected QpackInsertWithNameRef'
		}
	}
}

fn test_encode_decode_insert_with_name_ref_dynamic_roundtrip() {
	buf := encode_qpack_insert_with_name_ref(false, 7, 'v')
	decoded := decode_qpack_encoder_instruction(buf) or { panic('${err}') }
	match decoded.instr {
		QpackInsertWithNameRef {
			assert !decoded.instr.is_static
			assert decoded.instr.name_index == 7
		}
		else {
			assert false, 'expected QpackInsertWithNameRef'
		}
	}
}

fn test_encode_decode_insert_with_literal_name_roundtrip() {
	buf := encode_qpack_insert_with_literal_name('x-custom-header', 'a value')
	decoded := decode_qpack_encoder_instruction(buf) or { panic('${err}') }
	assert decoded.has_instruction
	assert decoded.consumed == buf.len
	match decoded.instr {
		QpackInsertWithLiteralName {
			assert decoded.instr.name == 'x-custom-header'
			assert decoded.instr.value == 'a value'
		}
		else {
			assert false, 'expected QpackInsertWithLiteralName'
		}
	}
}

fn test_encode_decode_duplicate_roundtrip() {
	buf := encode_qpack_duplicate(9)
	decoded := decode_qpack_encoder_instruction(buf) or { panic('${err}') }
	assert decoded.has_instruction
	assert decoded.consumed == buf.len
	match decoded.instr {
		QpackDuplicate {
			assert decoded.instr.rel_index == 9
		}
		else {
			assert false, 'expected QpackDuplicate'
		}
	}
}

fn test_decode_qpack_encoder_instruction_returns_not_complete_on_empty_buffer() {
	decoded := decode_qpack_encoder_instruction([]u8{}) or { panic('${err}') }
	assert !decoded.has_instruction
}

fn test_decode_qpack_encoder_instruction_returns_not_complete_on_partial_instruction() {
	full := encode_qpack_insert_with_literal_name('name', 'value')
	for n in 1 .. full.len {
		decoded := decode_qpack_encoder_instruction(full[..n]) or {
			panic('unexpected error with only ${n}/${full.len} bytes buffered: ${err}')
		}
		assert !decoded.has_instruction, 'expected not-yet-complete with only ${n}/${full.len} bytes buffered'
	}
	decoded := decode_qpack_encoder_instruction(full) or {
		panic('expected success with full buffer')
	}
	assert decoded.has_instruction
	assert decoded.consumed == full.len
}

fn test_four_instruction_bit_patterns_are_mutually_exclusive() {
	// Sanity check the leading-bit-pattern dispatch doesn't misclassify.
	set_cap := encode_qpack_set_dynamic_table_capacity(5)
	insert_ref := encode_qpack_insert_with_name_ref(true, 5, 'v')
	insert_lit := encode_qpack_insert_with_literal_name('n', 'v')
	dup := encode_qpack_duplicate(5)

	d1 := decode_qpack_encoder_instruction(set_cap) or { panic('${err}') }
	d2 := decode_qpack_encoder_instruction(insert_ref) or { panic('${err}') }
	d3 := decode_qpack_encoder_instruction(insert_lit) or { panic('${err}') }
	d4 := decode_qpack_encoder_instruction(dup) or { panic('${err}') }

	assert d1.instr is QpackSetDynamicTableCapacity
	assert d2.instr is QpackInsertWithNameRef
	assert d3.instr is QpackInsertWithLiteralName
	assert d4.instr is QpackDuplicate
}

fn test_phase_r_malformed_huffman_value_is_not_silently_treated_as_incomplete() {
	// Insert With Literal Name: pattern '01' + H=0 + NameLen(5+)=4, name="test",
	// then H=1 + Len(7+)=4 + 4 bytes of Huffman data invalid for ANY valid
	// symbol boundary within 30 bits.
	buf := [u8(0x44), `t`, `e`, `s`, `t`, 0x84, 0xFF, 0xFF, 0xFF, 0xFF]

	// First confirm the underlying primitive genuinely treats this as
	// malformed (a real decode failure), not merely short -- i.e. this is
	// not a false-alarm truncation case.
	mut primitive_errored := false
	mut primitive_msg := ''
	if _, _, _ := decode_prefixed_string(buf[5..], 7) {
	} else {
		primitive_errored = true
		primitive_msg = err.msg()
	}
	assert primitive_errored, 'expected decode_prefixed_string to reject invalid Huffman data'
	assert primitive_msg.contains('huffman'), 'expected a Huffman-specific error, got: ${primitive_msg}'

	// decode_qpack_encoder_instruction must now propagate this as a real
	// error, carrying it up to QPACK_ENCODER_STREAM_ERROR at the
	// apply_encoder_instruction layer -- NOT report "not yet complete".
	if _ := decode_qpack_encoder_instruction(buf) {
		assert false, 'expected a propagated error for malformed Huffman data, not success'
	} else {
		assert err.msg().contains('huffman'), 'expected the Huffman error to propagate through, got: ${err.msg()}'
	}
}

fn test_decode_qpack_encoder_instruction_propagates_oversized_integer_error() {
	// Set Dynamic Table Capacity: pattern '001', 5-bit prefix forcing
	// continuation, with enough continuation bytes to exceed
	// qpack_max_prefixed_int -- genuinely malformed, not truncated.
	mut buf := []u8{len: 12, init: 0xff} // ten continuation bytes between prefix and terminator
	buf[0] = 0x3f
	buf[11] = 0x7f
	if _ := decode_qpack_encoder_instruction(buf) {
		assert false, 'expected a propagated error for an over-limit integer'
	} else {
		assert err.msg().contains('exceeds implementation limit')
	}
}

const empty_prefixed_input = []u8{}

fn test_decode_prefixed_int_single_byte() {
	buf := [u8(0x05)]
	value, consumed := decode_prefixed_int(buf, 5) or { panic('${err}') }
	assert value == 5
	assert consumed == 1
}

fn test_decode_prefixed_int_max_prefix_no_continuation_needed() {
	// prefix_bits=5, max_prefix=31 -- a value of exactly 30 fits without continuation.
	buf := [u8(30)]
	value, consumed := decode_prefixed_int(buf, 5) or { panic('${err}') }
	assert value == 30
	assert consumed == 1
}

fn test_decode_prefixed_int_with_continuation() {
	// RFC 9204 Appendix B.2's own Set Dynamic Table Capacity=220 example.
	buf := [u8(0x1f), 0xbd, 0x01]
	value, consumed := decode_prefixed_int(buf, 5) or { panic('${err}') }
	assert value == 220
	assert consumed == 3
}

fn test_encode_decode_prefixed_int_roundtrip_various_widths_and_values() {
	values := [u64(0), 1, 30, 31, 32, 100, 1000, 1_000_000, qpack_max_prefixed_int]!
	widths := [2, 3, 4, 5, 6, 7, 8]!
	mut out := []u8{cap: 10} // One prefix byte and up to nine continuation bytes.
	for w in widths {
		for v in values {
			out.clear()
			encode_prefixed_int(mut out, v, w, 0)
			decoded, consumed := decode_prefixed_int(out, w) or {
				panic('prefix_bits=${w} value=${v}: ${err}')
			}
			assert decoded == v
			assert consumed == out.len
		}
	}
}

fn test_encode_prefixed_int_preserves_high_bits() {
	mut out := []u8{}
	encode_prefixed_int(mut out, 5, 6, 0x80) // simulate T=1 pattern bit above a 6-bit prefix
	assert out == [u8(0x85)]
}

fn test_decode_prefixed_int_rejects_value_beyond_implementation_limit() {
	// A pathologically long continuation sequence that would decode past
	// qpack_max_prefixed_int (2^62-1) must be rejected, not wrapped.
	mut buf := []u8{len: 12, init: 0xff} // ten continuation bytes between prefix and terminator
	buf[0] = 0x1f
	buf[11] = 0x7f
	if _, _ := decode_prefixed_int(buf, 5) {
		assert false, 'expected an error for an over-limit integer'
	}
}

fn test_decode_prefixed_int_truncated_continuation_is_error() {
	buf := [u8(0x1f), 0xff]
	if _, _ := decode_prefixed_int(buf, 5) {
		assert false, 'expected truncated-continuation error'
	}
}

fn test_decode_prefixed_int_empty_buffer_is_error() {
	if _, _ := decode_prefixed_int(empty_prefixed_input, 5) {
		assert false, 'expected empty-buffer error'
	}
}

fn test_encode_decode_prefixed_string_roundtrip_raw_and_huffman() {
	// A short, punctuation-heavy string that Huffman-codes LONGER than raw
	// (forcing the raw path) and a plain-lowercase string Huffman codes well.
	strs := ['', 'a', 'www.example.com', '!!!===+++', 'the quick brown fox']!
	mut out := []u8{cap: 1 + strs[strs.len - 1].len}
	for s in strs {
		out.clear()
		encode_prefixed_string(mut out, s, 7, 0)
		decoded, _, consumed := decode_prefixed_string(out, 7) or { panic('"${s}": ${err}') }
		assert decoded == s
		assert consumed == out.len
	}
}

fn test_decode_prefixed_string_huffman_flag_set_correctly() {
	mut out := []u8{cap: 11}
	// Lowercase ASCII Huffman-codes shorter than raw for any string of
	// reasonable length -- assert the H bit reflects that choice.
	encode_prefixed_string(mut out, 'aaaaaaaaaa', 7, 0)
	_, huffman, _ := decode_prefixed_string(out, 7) or { panic('${err}') }
	assert huffman
	assert out.len < 11 // shorter than the 1 (length byte) + 10 (raw) it would take unencoded
}

fn test_decode_prefixed_string_rejects_oversized_declared_length() {
	mut out := []u8{cap: 4}
	encode_prefixed_int(mut out, u64(qpack_max_string_literal_len) + 1, 7, 0)
	if _, _, _ := decode_prefixed_string(out, 7) {
		assert false, 'expected an implementation-limit error'
	}
}

fn test_decode_prefixed_string_rejects_length_exceeding_buffer() {
	mut out := []u8{cap: 1}
	encode_prefixed_int(mut out, 100, 7, 0) // claims 100 bytes follow
	if _, _, _ := decode_prefixed_string(out, 7) {
		assert false, 'expected a truncated-buffer error'
	}
}

fn test_decode_prefixed_string_empty_buffer_is_error() {
	if _, _, _ := decode_prefixed_string(empty_prefixed_input, 7) {
		assert false, 'expected empty-buffer error'
	}
}

fn test_qpack_static_table_has_exactly_99_entries() {
	assert qpack_static_table.len == 99
}

fn test_qpack_static_table_indexed_from_zero_not_one() {
	// Explicit RFC 9204 §3.1 callout: unlike HPACK, index 0 is meaningful.
	e := qpack_static_lookup(0) or { panic('${err}') }
	assert e.name == ':authority'
	assert e.value == ''
}

fn test_qpack_static_table_last_entry() {
	e := qpack_static_lookup(98) or { panic('${err}') }
	assert e.name == 'x-frame-options'
	assert e.value == 'sameorigin'
}

fn test_qpack_static_lookup_rejects_out_of_range() {
	if _ := qpack_static_lookup(99) {
		assert false, 'expected an error for index 99'
	}
	if _ := qpack_static_lookup(-1) {
		assert false, 'expected an error for a negative index'
	}
}

fn test_qpack_static_find_exact_match() {
	idx := qpack_static_find(':method', 'GET') or { panic('expected a match') }
	assert idx == 17
}

fn test_qpack_static_find_no_match_for_wrong_value() {
	if _ := qpack_static_find(':method', 'TRACE') {
		assert false, 'TRACE is not in the static table'
	}
}

fn test_qpack_static_find_name_returns_first_occurrence() {
	// ":method" appears at indices 15-21 (CONNECT..PUT); find_name must
	// return the first one, not just any match.
	idx := qpack_static_find_name(':method') or { panic('expected a match') }
	assert idx == 15
}

fn test_qpack_static_find_name_no_match() {
	if _ := qpack_static_find_name('x-not-a-real-header') {
		assert false, 'expected no match'
	}
}

fn test_encode_decode_ric_roundtrip() {
	// The modular encoding only disambiguates losslessly for a RIC that is
	// "recent" relative to total_inserts -- which matches real usage, since
	// a Required Insert Count can only ever reference entries the dynamic
	// table hasn't evicted yet, and a table with capacity 220 (max_entries
	// 6, per RFC 9204 §4.5.1.1's own formula) never holds an entry from
	// hundreds of insertions ago. Testing v far below total_inserts (e.g.
	// v=1 when total_inserts=1000) would assert something no conformant
	// encoder would ever actually produce, not a real round-trip case.
	max_table_capacity := u64(220) // matches Appendix B.2's example, max_entries=6
	totals := [u64(0), 2, 4, 6, 50, 1000]!
	mut candidates := []u64{cap: 3}
	for total_inserts in totals {
		candidates.clear()
		candidates << u64(0)
		candidates << total_inserts
		if total_inserts >= 1 {
			candidates << total_inserts - 1
		}
		for v in candidates {
			enc := encode_ric(v, max_table_capacity) or { panic('v=${v}: ${err}') }
			dec := decode_ric(enc, total_inserts, max_table_capacity) or {
				panic('v=${v} total_inserts=${total_inserts}: ${err}')
			}
			assert dec == v
		}
	}
}

fn test_decode_ric_zero_stays_zero() {
	assert decode_ric(0, 100, 220)! == 0
}

fn test_decode_ric_rejects_encoded_value_above_full_range() {
	// max_entries = floor(32/32) = 1, full_range = 2. Encoded value 3 is
	// impossible for any conformant encoder to have produced.
	if _ := decode_ric(3, 0, 32) {
		assert false, 'expected an out-of-range error'
	}
}

fn test_decode_ric_rejects_zero_max_table_capacity_with_nonzero_encoded_value() {
	if _ := decode_ric(1, 0, 0) {
		assert false, 'max_table_capacity=0 means dynamic table is unusable; any nonzero RIC is invalid'
	}
}

fn test_phase_r_encode_ric_rejects_capacity_too_small_instead_of_dividing_by_zero() {
	// Luna P2: encode_ric used to divide by zero when qpack_max_entries(max_
	// table_capacity) == 0, i.e. max_table_capacity < 32 (not <64 as
	// originally cited -- qpack_max_entries divides by 32, so full_range=
	// 2*max_entries only reaches 0 below 32). decode_ric's own sibling
	// guard, exercised by
	// test_decode_ric_rejects_zero_max_table_capacity_with_nonzero_encoded_value
	// just above, already covered this exact case for the decode direction;
	// encode_ric never got the equivalent guard, crashing the whole process
	// on `% full_range` instead of returning a graceful error.
	if _ := encode_ric(1, 10) {
		assert false, 'max_table_capacity=10 cannot hold any entry (< 32 bytes); a nonzero RIC must be rejected, not silently miscomputed'
	}
	// req_insert_count=0 is unaffected -- it short-circuits before full_range
	// is ever computed, same as decode_ric's own zero fast path.
	assert encode_ric(0, 10)! == 0
}

fn test_decode_base_sign_zero() {
	assert decode_base(false, 5, 10)! == 15
}

fn test_decode_base_sign_one() {
	// RFC 9204 §4.5.1.2's own worked example: RIC=9, Sign=1, DeltaBase=2 -> Base=6.
	assert decode_base(true, 2, 9)! == 6
}

fn test_decode_base_rejects_negative_result() {
	if _ := decode_base(true, 5, 5) {
		assert false, 'Sign=1 with DeltaBase >= RIC must be rejected (would make Base negative)'
	}
	if _ := decode_base(true, 6, 5) {
		assert false, 'DeltaBase > RIC must also be rejected'
	}
}

fn test_encode_decode_base_roundtrip() {
	cases := [[u64(10), 15]!, [u64(9), 6]!, [u64(5), 5]!, [u64(0), 0]!]!
	for c in cases {
		req_insert_count, base := c[0], c[1]
		sign, delta := encode_base(base, req_insert_count)
		decoded := decode_base(sign, delta, req_insert_count) or { panic('${err}') }
		assert decoded == base
	}
}

fn test_decode_qpack_field_line_indexed_static() {
	// Static index 17, :method GET.
	buf := [u8(0xd1)]
	t := QpackDynamicTable{}
	result := decode_qpack_field_line(buf, 0, &t) or { panic('${err}') }
	assert result.line.name == ':method'
	assert result.line.value == 'GET'
	assert result.referenced_index == none
	assert result.consumed == buf.len
}

fn test_decode_qpack_field_line_indexed_dynamic_relative() {
	mut t := QpackDynamicTable{}
	t.set_capacity(1000)
	t.insert('x-custom', 'v1') or { panic('${err}') } // abs 0
	base := u64(1)
	// Relative index 0, base 1.
	buf := [u8(0x80)]
	result := decode_qpack_field_line(buf, base, &t) or { panic('${err}') }
	assert result.line.name == 'x-custom'
	assert result.line.value == 'v1'
	assert result.referenced_index? == u64(0)
}

fn test_decode_qpack_field_line_indexed_post_base() {
	mut t := QpackDynamicTable{}
	t.set_capacity(1000)
	t.insert('x-custom', 'v1') or { panic('${err}') } // abs 0, inserted AFTER base was fixed
	base := u64(0)
	// Post-base index 0.
	buf := [u8(0x10)]
	result := decode_qpack_field_line(buf, base, &t) or { panic('${err}') }
	assert result.line.name == 'x-custom'
	assert result.referenced_index? == u64(0)
}

fn test_decode_qpack_field_line_literal_with_static_name_ref() {
	// Static name 0 (:authority), Huffman-encoded example.org.
	buf := [u8(0x50), 0x88, 0x2f, 0x91, 0xd3, 0x5d, 0x05, 0x5c, 0xf6, 0x4d]
	t := QpackDynamicTable{}
	result := decode_qpack_field_line(buf, 0, &t) or { panic('${err}') }
	assert result.line.name == ':authority'
	assert result.line.value == 'example.org'
	assert result.referenced_index == none
	assert !result.line.never_index
}

fn test_decode_qpack_field_line_literal_with_dynamic_name_ref_never_indexed() {
	mut t := QpackDynamicTable{}
	t.set_capacity(1000)
	t.insert('cookie', 'stale') or { panic('${err}') } // abs 0
	// Never indexed, relative name 0, Huffman-encoded fresh.
	buf := [u8(0x60), 0x84, 0x96, 0xc2, 0xa2, 0x7f]
	result := decode_qpack_field_line(buf, 1, &t) or { panic('${err}') }
	assert result.line.name == 'cookie'
	assert result.line.value == 'fresh'
	assert result.line.never_index
	assert result.referenced_index? == u64(0)
}

fn test_decode_qpack_field_line_literal_with_post_base_name_ref() {
	mut t := QpackDynamicTable{}
	t.set_capacity(1000)
	t.insert('x-new', 'placeholder') or { panic('${err}') } // abs 0, inserted after base
	// Post-base name 0, Huffman-encoded actual-value.
	buf := [u8(0x00), 0x89, 0x19, 0x13, 0x68, 0xe8, 0x5b, 0xb8, 0xe8, 0xb4, 0xbf]
	assert encode_literal_with_post_base_name_ref(false, 0, 'actual-value') == buf
	result := decode_qpack_field_line(buf, 0, &t) or { panic('${err}') }
	assert result.line.name == 'x-new'
	assert result.line.value == 'actual-value'
}

fn test_decode_qpack_field_line_literal_with_literal_name() {
	// Huffman-encoded x-totally-custom and value.
	buf := [u8(0x2f), 0x05, 0xf2, 0xb2, 0x4e, 0x91, 0xd1, 0x47, 0xa5, 0x89, 0x6a, 0x12, 0x7a, 0x7f,
		0x84, 0xee, 0x3a, 0x2d, 0x2f]
	t := QpackDynamicTable{}
	result := decode_qpack_field_line(buf, 0, &t) or { panic('${err}') }
	assert result.line.name == 'x-totally-custom'
	assert result.line.value == 'value'
	assert result.referenced_index == none
}

fn test_decode_qpack_field_line_literal_with_literal_name_never_indexed_bit() {
	// Never indexed, Huffman-encoded authorization and secret.
	buf := [u8(0x3f), 0x02, 0x1d, 0xa9, 0x9c, 0xf6, 0x1b, 0xd8, 0xd2, 0x63, 0xd5, 0x84, 0x41, 0x49,
		0x61, 0x53]
	t := QpackDynamicTable{}
	result := decode_qpack_field_line(buf, 0, &t) or { panic('${err}') }
	assert result.line.never_index
}

fn test_decode_qpack_field_line_invalid_static_index_is_error() {
	// Static index 200 exceeds the 99-entry table.
	buf := [u8(0xff), 0x89, 0x01]
	t := QpackDynamicTable{}
	if _ := decode_qpack_field_line(buf, 0, &t) {
		assert false, 'expected an out-of-range static index error'
	}
}

fn test_decode_qpack_field_line_empty_buffer_is_error() {
	t := QpackDynamicTable{}
	if _ := decode_qpack_field_line([]u8{}, 0, &t) {
		assert false, 'expected a truncated-buffer error'
	}
}

fn test_decode_field_section_prefix_zero_ric_zero_base() {
	buf := []u8{len: 2}
	prefix, consumed := decode_field_section_prefix(buf, 0, 0) or { panic('${err}') }
	assert prefix.required_insert_count == 0
	assert prefix.base == 0
	assert consumed == 2
}

fn test_encode_decode_field_section_prefix_roundtrip() {
	max_table_capacity := u64(220)
	total_inserts := u64(4)
	req_insert_count := u64(4)
	base := u64(4)
	encoded := encode_field_section_prefix(req_insert_count, base, max_table_capacity) or {
		panic('${err}')
	}
	prefix, consumed := decode_field_section_prefix(encoded, total_inserts, max_table_capacity) or {
		panic('${err}')
	}
	assert prefix.required_insert_count == req_insert_count
	assert prefix.base == base
	assert consumed == encoded.len
}

// The following tests replay RFC 9204 Appendix B's worked examples byte-for-byte:
// the ONE place the RFC gives ground-truth wire bytes with their intended
// interpretation, rather than just prose rules. Every byte sequence below
// was hand-verified against this implementation's own algorithms while
// transcribing it from the fetched RFC text (decode_prefixed_int's
// continuation-byte math, decode_ric's wraparound arithmetic, decode_base's
// sign convention, and qpack_entry_size's 32-byte overhead all independently
// reproduce the RFC's own shown intermediate values -- e.g. Set Dynamic
// Table Capacity's 3-byte encoding of 220, and the running Size totals of
// 106/160/217/215) -- but hand-verification only proves the DERIVATION is
// consistent, not that the CODE is; these tests are what actually prove it.

fn test_appendix_b1_literal_field_line_with_name_reference() {
	mut dec := new_qpack_decoder(0)
	buf := [u8(0x00), 0x00, 0x51, 0x0b, 0x2f, 0x69, 0x6e, 0x64, 0x65, 0x78, 0x2e, 0x68, 0x74, 0x6d,
		0x6c]
	result := dec.decode_field_section(0, buf) or { panic('expected decode success: ${err}') }
	assert !result.blocked
	assert result.lines.len == 1
	assert result.lines[0].name == ':path'
	assert result.lines[0].value == '/index.html'
	// Required Insert Count 0 -> no Section Acknowledgment is sent (§4.4.1:
	// only "after processing a field section whose declared RIC is not zero").
	assert result.decoder_instructions.len == 0
}

const appendix_b_capacity = encode_qpack_set_dynamic_table_capacity(220)
const appendix_b_authority = encode_qpack_insert_with_name_ref(true, 0, 'www.example.com')
const appendix_b_path = encode_qpack_insert_with_name_ref(true, 1, '/sample/path')
const appendix_b_custom = encode_qpack_insert_with_literal_name('custom-key', 'custom-value')
const appendix_b_duplicate = encode_qpack_duplicate(2)

fn appendix_b_decoder_after_b2() !QpackDecoder {
	mut dec := new_qpack_decoder(220)
	dec.apply_encoder_instruction(appendix_b_capacity)!
	dec.apply_encoder_instruction(appendix_b_authority)!
	dec.apply_encoder_instruction(appendix_b_path)!
	return dec
}

fn test_appendix_b2_dynamic_table() {
	mut dec := new_qpack_decoder(220)

	expected_capacity := [u8(0x3f), 0xbd, 0x01]
	assert appendix_b_capacity == expected_capacity

	// Apply the capacity instruction and the first insert directly against the
	// exact bytes the RFC shows, to pin the wire format itself.
	cap_applied := dec.apply_encoder_instruction(appendix_b_capacity) or { panic('${err}') }
	assert cap_applied.consumed == 3
	ins1_applied := dec.apply_encoder_instruction(appendix_b_authority) or { panic('${err}') }
	assert ins1_applied.applied
	assert ins1_applied.decoder_instructions == encode_qpack_insert_count_increment(1)

	ins2_applied := dec.apply_encoder_instruction(appendix_b_path) or { panic('${err}') }
	assert ins2_applied.applied

	assert dec.dynamic_table.insert_count() == 2
	assert dec.dynamic_table.size() == 106 // RFC's own shown running total

	field_section := [u8(0x03), 0x81, 0x10, 0x11]
	result := dec.decode_field_section(4, field_section) or { panic('${err}') }
	assert !result.blocked
	assert result.lines.len == 2
	assert result.lines[0].name == ':authority'
	assert result.lines[0].value == 'www.example.com'
	assert result.lines[1].name == ':path'
	assert result.lines[1].value == '/sample/path'
	assert result.decoder_instructions == encode_qpack_section_ack(4)
	expected_ack := [u8(0x84)]
	assert result.decoder_instructions == expected_ack
}

fn test_appendix_b3_speculative_insert() {
	mut dec := appendix_b_decoder_after_b2()!

	r := dec.apply_encoder_instruction(appendix_b_custom) or { panic('${err}') }
	assert r.applied
	expected_increment := [u8(0x01)]
	assert r.decoder_instructions == expected_increment
	assert dec.dynamic_table.size() == 160
	assert dec.dynamic_table.insert_count() == 3
}

fn test_appendix_b4_duplicate_and_stream_cancellation() {
	mut dec := appendix_b_decoder_after_b2()!
	dec.apply_encoder_instruction(appendix_b_custom) or { panic('${err}') }

	expected_duplicate := [u8(0x02)]
	assert appendix_b_duplicate == expected_duplicate
	r := dec.apply_encoder_instruction(appendix_b_duplicate) or { panic('${err}') }
	assert r.applied
	assert dec.dynamic_table.size() == 217
	assert dec.dynamic_table.insert_count() == 4
	dup_entry := dec.dynamic_table.get(3) or { panic('${err}') }
	assert dup_entry.name == ':authority'
	assert dup_entry.value == 'www.example.com'

	field_section := [u8(0x05), 0x00, 0x80, 0xc1, 0x81]
	result := dec.decode_field_section(8, field_section) or { panic('${err}') }
	assert !result.blocked
	assert result.lines.len == 3
	assert result.lines[0].name == ':authority'
	assert result.lines[0].value == 'www.example.com'
	assert result.lines[1].name == ':path'
	assert result.lines[1].value == '/'
	assert result.lines[2].name == 'custom-key'
	assert result.lines[2].value == 'custom-value'

	cancel := encode_qpack_stream_cancellation(8)
	expected_cancel := [u8(0x48)]
	assert cancel == expected_cancel
}

fn test_appendix_b5_dynamic_table_insert_eviction() {
	mut dec := appendix_b_decoder_after_b2()!
	dec.apply_encoder_instruction(appendix_b_custom) or { panic('${err}') }
	dec.apply_encoder_instruction(appendix_b_duplicate) or { panic('${err}') }

	// This is the RFC's own literal wire bytes for this instruction, used as
	// DECODER input here (like B.1-B.4 above) rather than asserting our own
	// encoder reproduces them byte-for-byte: RFC 9204 §4.1.2 leaves Huffman
	// vs. raw purely to the encoder's own size choice, and this
	// implementation's `encode_prefixed_string` correctly picks Huffman for
	// "custom-value2" (it IS shorter), which the RFC's own illustrative,
	// human-readable example deliberately does not -- both are equally valid
	// on the wire, and requiring byte-identical output would be requiring a
	// less-optimal encoder than the one actually built here.
	insert5 := [u8(0x81), 0x0d, `c`, `u`, `s`, `t`, `o`, `m`, `-`, `v`, `a`, `l`, `u`, `e`, `2`]
	r := dec.apply_encoder_instruction(insert5) or { panic('${err}') }
	assert r.applied
	assert dec.dynamic_table.size() == 215
	assert dec.dynamic_table.insert_count() == 5
	// abs 0 (:authority, first copy) evicted to make room; abs 1.. still present.
	if _ := dec.dynamic_table.get(0) {
		assert false, 'expected entry 0 to have been evicted'
	}
	e1 := dec.dynamic_table.get(1) or { panic('${err}') }
	assert e1.name == ':path'
	e4 := dec.dynamic_table.get(4) or { panic('${err}') }
	assert e4.name == 'custom-key'
	assert e4.value == 'custom-value2'
}

fn test_decoder_apply_encoder_instruction_returns_not_applied_on_partial_buffer() {
	mut d := new_qpack_decoder(1000)
	// Literal name with three Huffman bytes declared and only one present.
	partial := [u8(0x63), 0xa8]
	r := d.apply_encoder_instruction(partial) or { panic('${err}') }
	assert !r.applied
}

fn test_decoder_apply_encoder_instruction_capacity_exceeds_own_configured_max_is_error() {
	mut d := new_qpack_decoder(100)
	buf := [u8(0x3f), 0xa9, 0x01] // Set Dynamic Table Capacity to 200
	if _ := d.apply_encoder_instruction(buf) {
		assert false, "expected an error: 200 exceeds this decoder's configured max of 100"
	} else {
		assert err.code() == int(QpackErrorCode.encoder_stream_error)
	}
}

fn test_decoder_apply_encoder_instruction_invalid_static_index_is_encoder_stream_error() {
	mut d := new_qpack_decoder(1000)
	// Static name index 200 exceeds the 99-entry table. The literal value is v.
	buf := [u8(0xff), 0x89, 0x01, 0x01, `v`]
	if _ := d.apply_encoder_instruction(buf) {
		assert false, 'expected an error'
	} else {
		assert err.code() == int(QpackErrorCode.encoder_stream_error)
	}
}

fn test_decoder_apply_encoder_instruction_insert_larger_than_capacity_is_error() {
	mut d := new_qpack_decoder(1000)
	capacity := [u8(0x2a)] // Set Dynamic Table Capacity to 10
	d.apply_encoder_instruction(capacity) or { panic('${err}') }
	buf := encode_qpack_insert_with_literal_name('a-fairly-long-name', 'and-a-long-value-too')
	if _ := d.apply_encoder_instruction(buf) {
		assert false, 'expected an error: entry larger than the 10-byte capacity'
	} else {
		assert err.code() == int(QpackErrorCode.encoder_stream_error)
	}
}

// Required Insert Count 1, Base 1, dynamic relative index 0.
const decoder_first_entry_section = [u8(0x02), 0x00, 0x80]

fn test_decoder_decode_field_section_blocked_when_ric_exceeds_insert_count() {
	mut d := new_qpack_decoder(1000)
	// The field section claims Required Insert Count = 1 (an
	// indexed dynamic reference), but no entries have been inserted yet.
	result := d.decode_field_section(0, decoder_first_entry_section) or { panic('${err}') }
	assert result.blocked
	assert result.lines.len == 0
}

fn test_decoder_decode_field_section_no_ack_when_ric_zero() {
	mut d := new_qpack_decoder(1000)
	buf := []u8{len: 2} // RIC=0, Base=0, no representations
	result := d.decode_field_section(0, buf) or { panic('${err}') }
	assert !result.blocked
	assert result.lines.len == 0
	assert result.decoder_instructions.len == 0
}

const decoder_capacity_1000 = encode_qpack_set_dynamic_table_capacity(1000)
const decoder_insert_a = encode_qpack_insert_with_literal_name('a', '1')
const decoder_insert_b = encode_qpack_insert_with_literal_name('b', '1')

fn test_decoder_decode_field_section_rejects_reference_beyond_declared_ric() {
	mut d := new_qpack_decoder(1000)
	d.apply_encoder_instruction(decoder_capacity_1000)!
	d.apply_encoder_instruction(decoder_insert_a)! // abs 0
	d.apply_encoder_instruction(decoder_insert_b)! // abs 1
	// Declare RIC=1 (only entry 0 "promised") but reference entry at abs 1
	// via post-base indexing with base=1: post-base 0 -> abs 1, which is
	// >= the declared RIC of 1.
	buf := [u8(0x02), 0x00, 0x10]
	if _ := d.decode_field_section(0, buf) {
		assert false, 'expected QPACK_DECOMPRESSION_FAILED'
	} else {
		assert err.code() == int(QpackErrorCode.decompression_failed)
	}
}

fn test_decoder_decode_field_section_rejects_reference_to_evicted_entry() {
	mut d := new_qpack_decoder(1000)
	one_entry_capacity := u64(qpack_entry_size('a', '1'))
	d.apply_encoder_instruction(encode_qpack_set_dynamic_table_capacity(one_entry_capacity)) or {
		panic('${err}')
	}
	d.apply_encoder_instruction(decoder_insert_a)! // abs 0
	d.apply_encoder_instruction(decoder_insert_b)! // abs 1, evicts abs 0
	// The wrap range uses the configured maximum capacity (1000). Using the
	// current one-entry capacity to encode RIC=2 gives 1, which decodes to zero here.
	invalid := [u8(0x01), 0x00, 0x81]
	if _ := d.decode_field_section(0, invalid) {
		assert false, 'expected an invalid Required Insert Count'
	} else {
		assert err.msg().contains('decodes to zero')
	}
	// Encoded count 3 gives RIC=2 and Base=2. Relative index 1 selects abs 0.
	buf := [u8(0x03), 0x00, 0x81]
	if _ := d.decode_field_section(0, buf) {
		assert false, 'expected an error: entry 0 was evicted'
	} else {
		assert err.msg().contains('evicted')
	}
}

fn test_decoder_decode_field_section_rejects_declared_ric_larger_than_actual_references() {
	mut d := new_qpack_decoder(1000)
	d.apply_encoder_instruction(decoder_capacity_1000)!
	d.apply_encoder_instruction(decoder_insert_a)! // abs 0
	d.apply_encoder_instruction(decoder_insert_b)! // abs 1
	// Declares RIC=2 (implying a reference up to abs 1) but the only
	// representation is a static reference -- no dynamic table reference at
	// all. This project enforces the "larger than expected" MAY-error case.
	buf := [u8(0x03), 0x00, 0xd1] // Base 2, static index 17 (:method GET)
	if _ := d.decode_field_section(0, buf) {
		assert false, 'expected an error: declared RIC does not match actual references'
	} else {
		assert err.code() == int(QpackErrorCode.decompression_failed)
	}
}

fn test_decoder_decode_field_section_emits_section_ack_only_when_ric_nonzero() {
	mut d := new_qpack_decoder(1000)
	d.apply_encoder_instruction(decoder_capacity_1000)!
	d.apply_encoder_instruction(decoder_insert_a)! // abs 0
	result := d.decode_field_section(7, decoder_first_entry_section) or { panic('${err}') }
	assert !result.blocked
	assert result.decoder_instructions == encode_qpack_section_ack(7)
}

fn test_encode_decode_section_ack_roundtrip() {
	stream_ids := [u64(0), 1, 4, 127, 128, 1_000_000]!
	for id in stream_ids {
		buf := encode_qpack_section_ack(id)
		decoded := decode_qpack_decoder_instruction(buf) or { panic('id=${id}: ${err}') }
		assert decoded.has_instruction
		assert decoded.consumed == buf.len
		match decoded.instr {
			QpackSectionAck {
				assert decoded.instr.stream_id == id
			}
			else {
				assert false, 'expected QpackSectionAck'
			}
		}
	}
}

fn test_encode_decode_stream_cancellation_roundtrip() {
	buf := encode_qpack_stream_cancellation(8)
	decoded := decode_qpack_decoder_instruction(buf) or { panic('${err}') }
	assert decoded.has_instruction
	assert decoded.consumed == buf.len
	match decoded.instr {
		QpackStreamCancellation {
			assert decoded.instr.stream_id == 8
		}
		else {
			assert false, 'expected QpackStreamCancellation'
		}
	}
}

fn test_encode_decode_insert_count_increment_roundtrip() {
	buf := encode_qpack_insert_count_increment(1)
	decoded := decode_qpack_decoder_instruction(buf) or { panic('${err}') }
	assert decoded.has_instruction
	assert decoded.consumed == buf.len
	match decoded.instr {
		QpackInsertCountIncrement {
			assert decoded.instr.increment == 1
		}
		else {
			assert false, 'expected QpackInsertCountIncrement'
		}
	}
}

fn test_decode_qpack_decoder_instruction_returns_not_complete_on_empty_buffer() {
	decoded := decode_qpack_decoder_instruction([]u8{}) or { panic('${err}') }
	assert !decoded.has_instruction
}

fn test_three_decoder_instruction_bit_patterns_are_mutually_exclusive() {
	d1 := decode_qpack_decoder_instruction(encode_qpack_section_ack(1)) or { panic('${err}') }
	d2 := decode_qpack_decoder_instruction(encode_qpack_stream_cancellation(1)) or {
		panic('${err}')
	}
	d3 := decode_qpack_decoder_instruction(encode_qpack_insert_count_increment(1)) or {
		panic('${err}')
	}
	assert d1.instr is QpackSectionAck
	assert d2.instr is QpackStreamCancellation
	assert d3.instr is QpackInsertCountIncrement
}

fn test_phase_r_decoder_instruction_malformed_oversized_integer_propagates_error() {
	// Sibling of the encoder regression above -- Insert
	// Count Increment (pattern '00', 6-bit prefix) forced into continuation
	// with enough bytes to exceed the implementation limit.
	mut buf := []u8{len: 12, init: 0xff} // ten continuation bytes between prefix and terminator
	buf[0] = 0x3f
	buf[11] = 0x7f
	if _ := decode_qpack_decoder_instruction(buf) {
		assert false, 'expected a propagated error for an over-limit integer'
	} else {
		assert err.msg().contains('exceeds implementation limit')
	}
}

fn test_qpack_entry_size_formula() {
	assert qpack_entry_size('a', 'bb') == 1 + 2 + 32
	assert qpack_entry_size('', '') == 32
}

fn test_dynamic_table_starts_empty_with_zero_capacity() {
	t := QpackDynamicTable{}
	assert t.capacity() == 0
	assert t.size() == 0
	assert t.insert_count() == 0
}

fn test_dynamic_table_insert_rejects_entry_larger_than_capacity() {
	mut t := QpackDynamicTable{}
	t.set_capacity(10)
	if _ := t.insert('name', 'value') {
		assert false, 'entry (name+value+32 > 10) must be rejected'
	}
}

fn test_dynamic_table_insert_evicts_oldest_to_fit() {
	mut t := QpackDynamicTable{}
	t.set_capacity(qpack_entry_size('a', '1') + qpack_entry_size('b', '1')) // room for exactly 2
	t.insert('a', '1') or { panic('${err}') }
	t.insert('b', '1') or { panic('${err}') }
	assert t.insert_count() == 2
	// Third insert must evict the oldest ("a") to make room.
	t.insert('c', '1') or { panic('${err}') }
	assert t.insert_count() == 3
	if _ := t.get(0) {
		assert false, 'entry 0 should have been evicted'
	}
	e1 := t.get(1) or { panic('${err}') }
	assert e1.name == 'b'
	e2 := t.get(2) or { panic('${err}') }
	assert e2.name == 'c'
}

fn test_dynamic_table_set_capacity_zero_clears_table() {
	mut t := QpackDynamicTable{}
	t.set_capacity(1000)
	t.insert('a', '1') or { panic('${err}') }
	t.insert('b', '1') or { panic('${err}') }
	assert t.size() > 0
	t.set_capacity(0)
	assert t.size() == 0
	// Evicted, not un-inserted: insert_count (and thus future absolute
	// indices) must not roll back.
	assert t.insert_count() == 2
}

fn test_dynamic_table_can_insert_blocked_by_unacknowledged_entry() {
	mut t := QpackDynamicTable{}
	t.set_capacity(qpack_entry_size('a', '1')) // room for exactly ONE entry
	abs := t.insert('a', '1') or { panic('${err}') }
	t.add_ref(abs) or { panic('${err}') }
	// known_received_count=0 means abs 0 isn't acknowledged yet, so even
	// though ref_count were later released, it still isn't acknowledged --
	// eviction must be refused either way while referenced.
	assert !t.can_insert('b', '1', 0)
}

fn test_dynamic_table_can_insert_blocked_by_unacknowledged_even_with_zero_refs() {
	mut t := QpackDynamicTable{}
	t.set_capacity(qpack_entry_size('a', '1'))
	t.insert('a', '1') or { panic('${err}') }
	// No references outstanding, but known_received_count=0 means this
	// entry (abs 0) has NOT been acknowledged yet (0 is not < 0).
	assert !t.can_insert('b', '1', 0)
}

fn test_dynamic_table_can_insert_allowed_once_acknowledged_and_unreferenced() {
	mut t := QpackDynamicTable{}
	t.set_capacity(qpack_entry_size('a', '1'))
	t.insert('a', '1') or { panic('${err}') }
	// known_received_count=1 means abs 0 (< 1) is acknowledged; no references.
	assert t.can_insert('b', '1', 1)
}

fn test_dynamic_table_duplicate_reinserts_without_evicting_source_if_room() {
	mut t := QpackDynamicTable{}
	t.set_capacity(3 * qpack_entry_size('a', '1'))
	t.insert('a', '1') or { panic('${err}') }
	new_abs := t.duplicate(0) or { panic('${err}') }
	assert new_abs == 1
	e := t.get(1) or { panic('${err}') }
	assert e.name == 'a'
	assert e.value == '1'
}

fn test_dynamic_table_resolve_relative_from_insert_count() {
	mut t := QpackDynamicTable{}
	t.set_capacity(1000)
	t.insert('a', '1') or { panic('${err}') } // abs 0
	t.insert('b', '1') or { panic('${err}') } // abs 1
	t.insert('c', '1') or { panic('${err}') } // abs 2, insert_count now 3
	// relative 0 = most recently inserted = abs 2.
	assert t.resolve_relative_from_insert_count(0)! == 2
	assert t.resolve_relative_from_insert_count(2)! == 0
	if _ := t.resolve_relative_from_insert_count(3) {
		assert false, 'relative index 3 is out of range (only 3 entries)'
	}
}

fn test_dynamic_table_resolve_relative_from_base_distinct_from_insert_count_context() {
	mut t := QpackDynamicTable{}
	t.set_capacity(1000)
	t.insert('a', '1') or { panic('${err}') } // abs 0
	t.insert('b', '1') or { panic('${err}') } // abs 1
	// Base = 1 (a field section encoded before "b" was inserted): relative
	// 0 = abs (base-1) = abs 0, NOT abs 1 (which resolve_relative_from_
	// insert_count(0) would give against the current insert_count of 2).
	assert t.resolve_relative_from_base(0, 1)! == 0
	assert t.resolve_relative_from_insert_count(0)! == 1
}

fn test_dynamic_table_resolve_relative_from_base_rejects_index_at_or_above_base() {
	mut t := QpackDynamicTable{}
	t.set_capacity(1000)
	t.insert('a', '1') or { panic('${err}') }
	if _ := t.resolve_relative_from_base(1, 1) {
		assert false, 'relative index 1 with base 1 has no valid target (would be abs -1)'
	}
}

fn test_dynamic_table_resolve_post_base() {
	mut t := QpackDynamicTable{}
	t.set_capacity(1000)
	t.insert('a', '1') or { panic('${err}') } // abs 0
	// base=0: post-base 0 = abs 0.
	assert t.resolve_post_base(0, 0)! == 0
	t.insert('b', '1') or { panic('${err}') } // abs 1
	assert t.resolve_post_base(1, 0)! == 1
}

fn test_dynamic_table_resolve_post_base_rejects_not_yet_inserted() {
	mut t := QpackDynamicTable{}
	t.set_capacity(1000)
	t.insert('a', '1') or { panic('${err}') } // insert_count now 1
	if _ := t.resolve_post_base(1, 0) {
		assert false, 'post-base 1 with base 0 references abs 1, which does not exist yet'
	}
}

fn test_dynamic_table_get_rejects_evicted_entry() {
	mut t := QpackDynamicTable{}
	t.set_capacity(qpack_entry_size('a', '1'))
	t.insert('a', '1') or { panic('${err}') }
	t.insert('b', '1') or { panic('${err}') } // evicts "a"
	if _ := t.get(0) {
		assert false, 'entry 0 was evicted'
	}
}

fn test_dynamic_table_release_ref_is_noop_below_zero() {
	mut t := QpackDynamicTable{}
	t.set_capacity(1000)
	abs := t.insert('a', '1') or { panic('${err}') }
	t.release_ref(abs) or { panic('${err}') } // no add_ref happened; must not panic or go negative
	e := t.get(abs) or { panic('${err}') }
	assert e.ref_count == 0
}

fn test_dynamic_table_find_exact_only_considers_entries_before_bound() {
	mut t := QpackDynamicTable{}
	t.set_capacity(1000)
	t.insert('a', '1') or { panic('${err}') } // abs 0
	t.insert('a', '1') or { panic('${err}') } // abs 1, duplicate name+value
	// before=1 should only see abs 0, not abs 1.
	found := t.find_exact('a', '1', 1) or { panic('expected a match below the bound') }
	assert found == 0
	if _ := t.find_exact('a', '1', 0) {
		assert false, 'before=0 should see no entries at all'
	}
}

fn test_dynamic_table_can_set_capacity_forbids_evicting_unacknowledged_entry() {
	mut t := QpackDynamicTable{}
	t.set_capacity(100)
	abs := t.insert('x', '1') or { panic('${err}') }
	t.add_ref(abs) or { panic('${err}') }
	// known_received_count=0 means abs 0 isn't acknowledged yet -- even with
	// no outstanding ref_count, it would still be non-evictable; ref_count=1
	// here makes it doubly so. Shrinking to 10 can't fit the 34-byte entry.
	assert !t.can_set_capacity(10, 0)
	assert t.can_set_capacity(100, 0) // no shrink needed -- always safe

	assert t.can_set_capacity(1000, 0) // growth -- always safe
}

fn test_dynamic_table_can_set_capacity_allows_evicting_acknowledged_unreferenced_entry() {
	mut t := QpackDynamicTable{}
	t.set_capacity(100)
	t.insert('x', '1') or { panic('${err}') }
	// known_received_count=1 acknowledges abs 0, and it was never add_ref'd.
	assert t.can_set_capacity(10, 1)
}

fn test_dynamic_table_can_set_capacity_rejects_negative_capacity_even_when_table_empty() {
	// Fresh-eyes /vreview finding on can_set_capacity itself (2026-08-19): the
	// eviction-simulation loop's tail case (ran out of entries before `freed`
	// reached what's needed) must return false, mirroring can_insert's own
	// `return freed >= needed` -- not an unconditional `return true`. An empty
	// table proves this without even needing entries: over = 0 - (-5) = 5,
	// nothing to evict (loop body never runs since entries.len == 0), so
	// freed(0) >= over(5) is false. Unreachable via the only current caller
	// (QpackEncoder.set_capacity, which never passes a negative value), but
	// this is a `pub` function and its correctness shouldn't depend on that.
	t := QpackDynamicTable{}
	assert !t.can_set_capacity(-5, 0)
}
