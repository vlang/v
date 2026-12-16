module quic

import hash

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

fn sent_frames_test_info(pn u64) SentPacketInfo {
	return SentPacketInfo{
		packet_number: pn
	}
}

fn sent_frames_match(frames []&SentFrame, expected []string) bool {
	if frames.len != expected.len {
		return false
	}
	for i, frame in frames {
		text := expected[i]
		if frame.bytes.len != text.len {
			return false
		}
		for j, b in frame.bytes {
			if b != text[j] {
				return false
			}
		}
	}
	return true
}

fn sent_frames_test_frame(text string) &SentFrame {
	return &SentFrame{
		bytes: text.bytes()
	}
}

fn (mut s SentFrames) record_test_frame(pn u64, frame &SentFrame) {
	frames := [frame]
	s.record(pn, frames)
}

fn (mut s SentFrames) lose_test_packet(pn u64) {
	lost := [sent_frames_test_info(pn)]
	s.on_lost(lost)
}

fn (mut s SentFrames) ack_test_packet(pn u64) {
	acked := [sent_frames_test_info(pn)]
	s.on_acked(acked)
}

// Every lost packet of a list gives back every frame it carried, once.
fn test_lost_packets_queue_every_frame_once() {
	mut s := SentFrames{}
	s.record(4, [sent_frames_test_frame('a'), sent_frames_test_frame('b')])
	s.record_test_frame(5, sent_frames_test_frame('c'))
	s.record_test_frame(6, sent_frames_test_frame('d'))
	lost := [sent_frames_test_info(4), sent_frames_test_info(5)]
	s.on_lost(lost)
	s.on_lost(lost)
	assert sent_frames_match(s.take_lost(), ['a', 'b', 'c'])
	assert s.take_lost().len == 0
	assert sent_frames_match(s.oldest_unacked(), ['d'])
}

// An acknowledged packet's frames are never sent again, for every packet of
// the list.
fn test_acknowledged_packets_are_forgotten() {
	mut s := SentFrames{}
	s.record_test_frame(1, sent_frames_test_frame('a'))
	s.record_test_frame(2, sent_frames_test_frame('b'))
	packets := [sent_frames_test_info(1), sent_frames_test_info(2)]
	s.on_acked(packets)
	assert s.in_flight.len == 0
	s.on_lost(packets)
	assert s.take_lost().len == 0
}

// While a copy is in flight the loss of another copy queues nothing; once
// all are lost the frame is queued once.
fn test_a_frame_is_queued_when_its_last_copy_is_lost() {
	mut s := SentFrames{}
	frame := sent_frames_test_frame('copied')
	s.record_test_frame(1, frame)
	s.record_test_frame(2, frame)
	s.lose_test_packet(1)
	assert s.take_lost().len == 0, 'queued while a copy is in flight'
	s.lose_test_packet(2)
	assert sent_frames_match(s.take_lost(), ['copied'])
}

// Once any copy is acknowledged, losing the others queues nothing, and the
// probe skips them.
fn test_acknowledging_one_copy_ends_every_copy() {
	mut s := SentFrames{}
	frame := sent_frames_test_frame('copied')
	s.record_test_frame(1, frame)
	s.record_test_frame(2, frame)
	s.record_test_frame(3, sent_frames_test_frame('later'))
	s.ack_test_packet(2)
	assert sent_frames_match(s.oldest_unacked(), ['later'])
	s.lose_test_packet(1)
	assert s.take_lost().len == 0
}

// The probe repeats the lowest packet number's unacknowledged frames only.
fn test_oldest_unacked_is_the_lowest_packet_number() {
	mut s := SentFrames{}
	assert s.oldest_unacked().len == 0
	acked := sent_frames_test_frame('acked')
	s.record_test_frame(9, sent_frames_test_frame('nine'))
	s.record(3, [acked, sent_frames_test_frame('three')])
	s.record_test_frame(7, acked)
	s.record_test_frame(12, sent_frames_test_frame('twelve'))
	s.ack_test_packet(7)
	assert sent_frames_match(s.oldest_unacked(), ['three'])
}

// A lower packet whose frames were all acknowledged in another one does not
// hide the packets above it.
fn test_oldest_unacked_skips_an_acknowledged_lower_packet() {
	mut s := SentFrames{}
	acked := sent_frames_test_frame('acked')
	s.record_test_frame(9, sent_frames_test_frame('nine'))
	s.record_test_frame(3, acked)
	s.record_test_frame(4, acked)
	s.ack_test_packet(4)
	assert sent_frames_match(s.oldest_unacked(), ['nine'])
}

// Equal frames sent separately (a peer that asks for one retirement many
// times) are queued once, so a peer that acknowledges none of them cannot
// make the queue grow.
fn test_equal_lost_frames_are_queued_once() {
	mut s := SentFrames{}
	s.record(1, [sent_frames_test_frame('same'), sent_frames_test_frame('other')])
	s.record_test_frame(2, sent_frames_test_frame('same'))
	s.record_test_frame(3, sent_frames_test_frame('same'))
	lost := [sent_frames_test_info(1), sent_frames_test_info(2)]
	s.on_lost(lost)
	s.lose_test_packet(3)
	assert sent_frames_match(s.take_lost(), ['same', 'other'])
}

// Every frame of an acknowledged packet is ended in its other copies.
fn test_acknowledging_a_packet_ends_each_of_its_frames() {
	mut s := SentFrames{}
	frames := [sent_frames_test_frame('a'), sent_frames_test_frame('b'), sent_frames_test_frame('c')]
	s.record(1, frames)
	s.record(2, frames)
	s.ack_test_packet(2)
	assert s.oldest_unacked().len == 0
	s.lose_test_packet(1)
	assert s.take_lost().len == 0
	assert frames.all(it.copies == 0)
}

// A packet with nothing to repair leaves no record.
fn test_recording_no_frames_keeps_nothing() {
	mut s := SentFrames{}
	s.record(1, [])
	assert s.in_flight.len == 0
}

// A peer chooses the sequence numbers it has retired, so it can choose frames
// whose hashes collide. Enough of them overflow a map that is keyed by them.
// (These collide in a build without -prod, where maps use this hash.)
fn test_lost_frames_with_colliding_hashes_are_queued() {
	mut s := SentFrames{}
	mut want := []string{cap: 300}
	for seq := u64(1); want.len < 300; seq++ {
		frame := encode_retire_connection_id_frame(seq)!
		if hash.sum64(frame, 0) & 0xfff == 0 {
			want << frame.bytestr()
			s.record_test_frame(u64(want.len), &SentFrame{ bytes: frame })
			s.lose_test_packet(u64(want.len))
		}
	}
	assert sent_frames_match(s.take_lost(), want)
}

// Frames come back in the order they were first lost, whatever their bytes.
fn test_lost_frames_keep_the_order_they_were_lost_in() {
	mut s := SentFrames{}
	texts := ['m', 'z', 'a', 'z', 'k', 'a', 'm', 'b']!
	mut want := []string{cap: texts.len}
	for i, text in texts {
		s.record_test_frame(u64(i), sent_frames_test_frame(text))
		s.lose_test_packet(u64(i))
		if text !in want {
			want << text
		}
	}
	assert sent_frames_match(s.take_lost(), want)
}

// Equal frames compare by position, since the C library's sort may reorder
// elements that compare equal.
fn test_equal_lost_frames_compare_by_position() {
	frame := sent_frames_test_frame('same')
	first := LostFrame{
		frame:    frame
		bytes:    'same'
		position: 1
	}
	second := LostFrame{
		frame:    frame
		bytes:    'same'
		position: 2
	}
	assert compare_lost_frames(&first, &second) < 0
	assert compare_lost_frames(&second, &first) > 0
}

fn rp_range(smallest u64, largest u64) AckRange {
	return AckRange{
		smallest: smallest
		largest:  largest
	}
}

fn test_insert_merges_adjacent_packet_numbers_largest_first() {
	mut s := ReceivedPacketSet{}
	assert s.is_empty()
	packet_numbers := [u64(5), 1, 3, 2, 7]!
	for pn in packet_numbers {
		assert !s.contains(pn)
		s.insert(pn)
	}
	assert s.ranges == [rp_range(7, 7), rp_range(5, 5), rp_range(1, 3)]
	s.insert(4) // joins [5] and [1, 3]
	assert s.ranges == [rp_range(7, 7), rp_range(1, 5)]
	s.insert(6) // joins [7] and [1, 5]
	assert s.ranges == [rp_range(1, 7)]
	s.insert(0)
	assert s.ranges == [rp_range(0, 7)]
	for pn in u64(0) .. 8 {
		assert s.contains(pn)
	}
	assert !s.contains(8)
}

fn test_contains_reports_gaps_as_not_received() {
	mut s := ReceivedPacketSet{}
	s.insert(10)
	s.insert(4)
	assert !s.contains(11)
	assert !s.contains(7)
	assert !s.contains(3)
	assert s.contains(4) && s.contains(10)
}

// RFC 9000 §13.2.3: the number of ranges is capped; dropping the smallest
// raises the floor, so its packets are still treated as received.
fn test_insert_caps_ranges_and_raises_the_floor() {
	mut s := ReceivedPacketSet{}
	for i in u64(0) .. max_ack_ranges {
		s.insert(i * 2)
	}
	assert s.ranges.len == max_ack_ranges
	assert s.floor == none
	for i in u64(0) .. 3 {
		s.insert((max_ack_ranges + i) * 2)
		assert s.ranges.len == max_ack_ranges
		assert s.floor? == i * 2
	}
	assert s.ranges[0] == rp_range((max_ack_ranges + 2) * 2, (max_ack_ranges + 2) * 2)
	assert s.ranges.last() == rp_range(6, 6)
	assert s.contains(3), 'a gap below the floor counts as received'
	assert s.contains(0)
	assert !s.contains(5)
}

// RFC 9000 §13.2.4: once an ACK with Largest Acknowledged `pn` is itself
// acknowledged, packets up to `pn` are no longer acknowledged, and a range
// straddling `pn` keeps only its part above it.
fn test_forget_through_trims_ranges_and_raises_the_floor() {
	mut s := ReceivedPacketSet{}
	packet_numbers := [u64(1), 2, 3, 4, 5, 8, 9]!
	for pn in packet_numbers {
		s.insert(pn)
	}
	s.forget_through(3)
	assert s.ranges == [rp_range(8, 9), rp_range(4, 5)]
	assert s.contains(2), 'at or below the floor counts as received'
	s.forget_through(2) // never lowers the floor
	assert s.floor? == 3
	s.forget_through(9)
	assert s.is_empty()
	assert s.contains(7)
	assert !s.contains(10)
}

fn test_insert_ignores_a_packet_number_already_held() {
	mut s := ReceivedPacketSet{}
	packet_numbers := [u64(1), 2, 3, 7]!
	for pn in packet_numbers {
		s.insert(pn)
	}
	s.insert(2)
	s.insert(7)
	assert s.ranges == [rp_range(7, 7), rp_range(1, 3)]
}

// RFC 9000 §13.2.1: an ack-eliciting packet must be acknowledged at least
// once. At the cap, a packet below every range that does not touch the
// smallest one would be evicted by its own insert, so it counts as received
// and is dropped before processing. One that extends the smallest range is
// still accepted.
fn test_full_set_treats_a_packet_it_would_evict_as_received() {
	mut s := ReceivedPacketSet{
		ranges: []AckRange{cap: max_ack_ranges}
	}
	for i := max_ack_ranges - 1; i > 0; i-- {
		pn := u64(i * 10)
		s.ranges << rp_range(pn, pn)
	}
	assert !s.contains(5), 'one range is still available'
	s.insert(max_ack_ranges * 10)
	assert s.ranges.len == max_ack_ranges
	assert s.ranges.last() == rp_range(10, 10)
	assert s.floor == none
	assert s.contains(5), 'inserting 5 would evict it at once, so it must never be processed'
	s.insert(5)
	assert s.floor == none
	assert s.ranges.last() == rp_range(10, 10)
	assert !s.contains(9), '9 extends the smallest range and stays acknowledged'
	s.insert(9)
	assert s.ranges.last() == rp_range(9, 10)
	assert s.ranges.len == max_ack_ranges
}
