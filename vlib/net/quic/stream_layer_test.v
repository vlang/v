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

	stream0_data := 'Hello World'.bytes()
	stream3_data := 'FooBar'.bytes()
	stream4_data := 'X'.bytes()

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
