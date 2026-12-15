module quic

fn test_connection_close_tracker_starts_active() {
	t := new_connection_close_tracker()
	assert t.state == .active
	assert t.may_send()
}

fn test_connection_close_tracker_enter_closing() {
	mut t := new_connection_close_tracker()
	t.enter_closing()
	assert t.state == .closing
	assert t.may_send()
}

fn test_connection_close_tracker_enter_closing_is_idempotent_and_one_way() {
	mut t := new_connection_close_tracker()
	t.enter_closing()
	t.enter_closing()
	assert t.state == .closing
}

// test_connection_close_tracker_closing_rate_limited_retransmission is the
// plan's own explicitly named test: while closing, this endpoint may
// retransmit its own CONNECTION_CLOSE at most once per received packet --
// a rate limit, not "never again" or "unlimited".
fn test_connection_close_tracker_closing_rate_limited_retransmission() {
	mut t := new_connection_close_tracker()
	t.enter_closing()

	assert t.note_packet_received_while_closing()
	assert t.note_packet_received_while_closing()
	assert t.note_packet_received_while_closing()
	assert t.packets_received_while_closing == 3

	// While active or draining, there is nothing to retransmit.
	mut active := new_connection_close_tracker()
	assert !active.note_packet_received_while_closing()

	mut draining := new_connection_close_tracker()
	draining.enter_draining()
	assert !draining.note_packet_received_while_closing()
}

// test_connection_close_tracker_draining_is_fully_silent is the plan's own
// explicitly named test: draining must be fully silent, distinct from
// closing's rate-limited-but-still-sending behavior.
fn test_connection_close_tracker_draining_is_fully_silent() {
	mut t := new_connection_close_tracker()
	t.enter_draining()
	assert t.state == .draining
	assert !t.may_send()
}

fn test_connection_close_tracker_receiving_close_while_closing_moves_to_draining() {
	mut t := new_connection_close_tracker()
	t.enter_closing()
	assert t.state == .closing

	t.enter_draining()
	assert t.state == .draining
	assert !t.may_send()
}

fn test_connection_close_tracker_active_may_send() {
	t := new_connection_close_tracker()
	assert t.may_send()
}

const reset_test_token = []u8{len: 16, init: 0x42}
const reset_test_cid = [u8(1), 2, 3]

fn test_record_token_rejects_wrong_length() {
	mut t := new_stateless_reset_tracker()
	candidate := []u8{len: 17, init: 0x99}
	lengths := [3, 15, 17]!
	for n in lengths {
		t.record_token(reset_test_cid, candidate[..n]) or {
			assert err.msg().contains('16 bytes')
			continue
		}
		assert false, 'accepted a ${n}-byte token'
	}
}

fn test_is_stateless_reset_recognized_only_via_a_matching_token() {
	mut t := new_stateless_reset_tracker()
	cid := [u8(0xaa), 0xbb, 0xcc, 0xdd]
	t.record_token(cid, reset_test_token)!

	mut datagram := []u8{len: 40, init: 0x99}
	assert !t.is_stateless_reset(cid, datagram)
	token_start := datagram.len - reset_test_token.len
	copy(mut datagram[token_start..], reset_test_token)
	assert t.is_stateless_reset(cid, datagram)
	assert !t.is_stateless_reset(reset_test_cid, datagram)

	// Only the trailing bytes matter, and every byte must match.
	datagram[0] ^= 1
	assert t.is_stateless_reset(cid, datagram)
	for i in token_start .. datagram.len {
		datagram[i] ^= 1
		assert !t.is_stateless_reset(cid, datagram), 'matched with a changed byte at index ${i}'
		datagram[i] ^= 1
	}
	assert t.is_stateless_reset(cid, datagram)

	t.forget_token(cid)
	assert !t.is_stateless_reset(cid, datagram)
}

fn test_is_stateless_reset_false_for_datagram_shorter_than_a_token() {
	mut t := new_stateless_reset_tracker()
	t.record_token(reset_test_cid, reset_test_token)!
	assert !t.is_stateless_reset(reset_test_cid, reset_test_token[..10])
	assert !t.is_stateless_reset(reset_test_cid, reset_test_token[..15])
	assert t.is_stateless_reset(reset_test_cid, reset_test_token)
}
