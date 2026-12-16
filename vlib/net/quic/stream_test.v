module quic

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

const stream_hello = 'hello'.bytes()
const stream_world = 'world'.bytes()
const stream_hello_world = 'helloworld'.bytes()
const stream_hello_space_world = 'hello world'.bytes()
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

fn test_stream_reassembler_bridges_matching_pending_fragments() {
	mut r := new_stream_reassembler()
	r.add(8, 'hij'.bytes())!
	r.add(1, 'abcd'.bytes())!
	r.add(3, 'cdefgh'.bytes())!
	assert r.pending.len == 1
	r.add(0, '0'.bytes())!
	assert r.data() == '0abcdefghij'.bytes()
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
	r.add(1, 'ab'.bytes())!
	data := []u8{len: int(max_stream_buffered_bytes), init: u8(98)}
	r.add(2, data) or {
		assert err.msg().contains('buffering limit')
		r.add(0, '0'.bytes())!
		assert r.data() == '0ab'.bytes()
		return
	}
	assert false, 'expected oversized merge to be rejected'
}

fn test_stream_reassembler_partial_overlap_at_fragment_limit() {
	mut r := new_stream_reassembler()
	r.add(2, 'bc'.bytes())!
	for i in 1 .. max_stream_pending_fragments {
		r.add(u64(10 + 2 * i), 'x'.bytes())!
	}
	r.add(1, 'ab'.bytes())!
	assert r.pending.len == max_stream_pending_fragments
	r.add(0, '0'.bytes())!
	assert r.data() == '0abc'.bytes()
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
		r.add(0, 'ab'.bytes())!
		assert r.data() == 'abworld'.bytes()
		return
	}
	assert false, 'expected oversized replacement to be rejected'
}

fn test_stream_reassembler_larger_retransmission_preserves_conflicts() {
	mut r := new_stream_reassembler()
	r.add(5, stream_world[..2])!
	r.add(7, 'XX'.bytes())!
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
	r.add(6, 'XXX'.bytes())!
	r.add(0, stream_hello) or {
		assert err.msg().contains('retransmission mismatch')
		return
	}
	assert false, 'expected conflicting pending bytes to be rejected'
}

fn test_stream_reassembler_rejects_mismatched_overlap() {
	mut r := new_stream_reassembler()
	r.add(0, stream_hello)!
	r.add(3, 'XX world'.bytes()) or {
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
	r.add(0, '0123456789'.bytes()) or {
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
	r.add(0, 'helloXXX'.bytes()) or {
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
	r.add(max_stream_buffered_bytes - 1, 'xy'.bytes())!
	r.add(0, head) or {
		assert err.msg().contains('buffering limit')
		assert r.consumed_len() == 0
		assert r.pending.len == 1
		r.add(0, head[..head.len - 1])!
		r.discard(1)!
		r.add(max_stream_buffered_bytes - 2, 'a'.bytes())!
		assert r.data().len == int(max_stream_buffered_bytes)
		assert r.data()[r.data().len - 3..] == 'axy'.bytes()
		return
	}
	assert false, 'expected filling the gap to exceed the byte limit'
}

fn test_stream_reassembler_readable_growth_reserves_distant_pending_data() {
	mut r := new_stream_reassembler()
	r.add(u64(1) << 30, 'x'.bytes())!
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
