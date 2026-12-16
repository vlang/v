module quic

fn cc_test_packet(pn u64, time_sent u64) SentPacketInfo {
	return SentPacketInfo{
		packet_number:    pn
		time_sent:        time_sent
		sent_bytes:       1200
		is_ack_eliciting: true
		in_flight:        true
	}
}

const cc_first_packet = [cc_test_packet(0, 1000)]

fn test_new_newreno_starts_in_slow_start_with_initial_window() {
	c := new_newreno_congestion_control()
	assert c.congestion_window == initial_window
	assert c.bytes_in_flight == 0
	assert c.ssthresh == none
	assert c.is_in_slow_start()
}

fn test_on_packet_sent_cc_accumulates_bytes_in_flight() {
	mut c := new_newreno_congestion_control()
	c.on_packet_sent_cc(1200)
	c.on_packet_sent_cc(1200)
	assert c.bytes_in_flight == 2400
}

fn test_on_packets_acked_grows_window_fully_in_slow_start() {
	mut c := new_newreno_congestion_control()
	c.on_packet_sent_cc(1200)

	c.on_packets_acked(cc_first_packet)

	assert c.bytes_in_flight == 0
	assert c.congestion_window == initial_window + 1200
}

fn test_on_packets_acked_grows_window_proportionally_in_congestion_avoidance() {
	mut c := NewRenoCongestionControl{
		congestion_window: 12000
		ssthresh:          6000
	}
	c.on_packets_acked(cc_first_packet)
	// max_datagram_size(1200) * sent_bytes(1200) / cwnd(12000) = 120
	assert c.congestion_window == 12120
}

// test_slow_start_resumes_after_persistent_congestion_drops_below_ssthresh
// confirms is_in_slow_start() re-derives `congestion_window < ssthresh`
// rather than shortcutting to "a loss has ever happened": after a
// persistent-congestion collapse leaves cwnd below an already-set,
// larger ssthresh left over from the congestion event that triggered it,
// growth must go back to full slow-start increments, not the AIMD
// formula, until cwnd climbs back up to that ssthresh.
fn test_slow_start_resumes_after_persistent_congestion_drops_below_ssthresh() {
	mut c := NewRenoCongestionControl{
		congestion_window: 2400 // == minimum_window, as if just collapsed
		ssthresh:          6000 // left over from the triggering congestion event
	}
	assert c.is_in_slow_start()

	c.on_packets_acked(cc_first_packet)
	assert c.congestion_window == 2400 + 1200 // full slow-start growth
}

fn test_on_packets_acked_does_not_grow_window_during_recovery() {
	mut c := new_newreno_congestion_control()
	c.congestion_recovery_start_time = 5000
	before := c.congestion_window

	// Sent at-or-before recovery start: part of the episode that triggered
	// recovery, must not grow cwnd.
	acked := [cc_test_packet(0, 3000)]
	c.on_packets_acked(acked)
	assert c.congestion_window == before

	// Sent AFTER recovery started: a genuinely new packet, does grow cwnd.
	acked2 := [cc_test_packet(1, 6000)]
	c.on_packets_acked(acked2)
	assert c.congestion_window == before + 1200
}

fn test_on_packets_lost_ordinary_loss_halves_window_via_ssthresh() {
	mut c := new_newreno_congestion_control()
	c.on_packet_sent_cc(1200)

	c.on_packets_lost(cc_first_packet, false, 5000)

	assert c.bytes_in_flight == 0
	assert c.ssthresh or { 0 } == 6000 // initial_window(12000) * 0.5

	assert c.congestion_window == 6000
	assert c.congestion_recovery_start_time or { 0 } == 5000
}

// test_on_packets_lost_persistent_congestion_collapses_to_minimum_window
// is the plan's own explicitly named "persistent-congestion collapse"
// test, distinguished from ordinary-loss ssthresh halving above by its
// harsher direct reset to kMinimumWindow.
fn test_on_packets_lost_persistent_congestion_collapses_to_minimum_window() {
	mut c := new_newreno_congestion_control()
	c.on_packet_sent_cc(1200)

	c.on_packets_lost(cc_first_packet, true, 5000)

	assert c.congestion_window == minimum_window
	assert c.congestion_recovery_start_time == none
}

// test_single_reaction_per_recovery_episode is the plan's own explicitly
// named test: multiple losses within the SAME recovery episode must
// collapse the window exactly once, not once per lost packet; a loss from
// a genuinely LATER episode (sent after the current recovery began) must
// still react again.
fn test_single_reaction_per_recovery_episode() {
	mut c := new_newreno_congestion_control() // cwnd = 12000
	c.on_packet_sent_cc(3600)

	c.on_packets_lost(cc_first_packet, false, 5000)
	assert c.congestion_window == 6000 // 12000 * 0.5

	assert c.congestion_recovery_start_time or { 0 } == 5000

	// Sent at time 2000, BEFORE the recovery episode started (5000) --
	// belongs to the same episode, must NOT trigger a second halving.
	second_loss := [cc_test_packet(1, 2000)]
	c.on_packets_lost(second_loss, false, 6000)
	assert c.congestion_window == 6000 // unchanged: still one reaction

	assert c.congestion_recovery_start_time or { 0 } == 5000 // unchanged

	// Sent at time 7000, AFTER the recovery episode started (5000) -- a
	// genuinely new loss episode, must react again.
	third_loss := [cc_test_packet(2, 7000)]
	c.on_packets_lost(third_loss, false, 8000)
	assert c.congestion_window == 3000 // 6000 * 0.5

	assert c.congestion_recovery_start_time or { 0 } == 8000
}

fn test_on_packets_lost_with_empty_batch_is_a_no_op() {
	mut c := new_newreno_congestion_control()
	before := c.congestion_window
	c.on_packets_lost([]SentPacketInfo{}, false, 5000)
	assert c.congestion_window == before
	assert c.congestion_recovery_start_time == none
}

// test_ecn_state_parses_counts_without_erroring_and_never_validates is the
// plan's own explicitly named test: ECN counts from a received ACK frame
// are recorded without erroring, and NEVER treated as validated -- so no
// future congestion-control code path could react to them.
fn test_ecn_state_parses_counts_without_erroring_and_never_validates() {
	mut s := new_ecn_state()
	assert !s.is_validated()

	s.note_ack_ecn_counts(EcnCounts{
		ect0:   10
		ect1:   0
		ecn_ce: 3
	})
	assert s.last_ect0 == 10
	assert s.last_ect1 == 0
	assert s.last_ecn_ce == 3

	// Regardless of what was recorded -- including a non-zero ECN-CE
	// count, which a real ECN-reacting implementation would treat as a
	// congestion signal -- v1 never reports validated.
	assert !s.is_validated()
}

fn test_ecn_state_records_latest_cumulative_totals() {
	mut s := new_ecn_state()
	s.note_ack_ecn_counts(EcnCounts{
		ect0:   1
		ect1:   2
		ecn_ce: 3
	})
	s.note_ack_ecn_counts(EcnCounts{
		ect0:   5
		ect1:   6
		ecn_ce: 7
	})
	assert s.last_ect0 == 5
	assert s.last_ect1 == 6
	assert s.last_ecn_ce == 7
}

// test_fits_within_pmtu_runtime_assertion_at_1200_bytes is the plan's own
// explicitly named test: a runtime assertion that a datagram at exactly
// v1's pinned PMTU (1200 bytes) fits, one byte over does not, and the
// pinned value itself is RFC 9000 §14.1's safe minimum.
fn test_fits_within_pmtu_runtime_assertion_at_1200_bytes() {
	assert max_datagram_size == 1200
	assert fits_within_pmtu(1200)
	assert fits_within_pmtu(1199)
	assert fits_within_pmtu(0)
	assert !fits_within_pmtu(1201)
}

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
