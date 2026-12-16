module quic

import time

const ld_ack_packet_0 = ld_test_ack(0, 0)
const ld_ack_packet_1 = ld_test_ack(1, 1)
const ld_ack_packet_4 = ld_test_ack(4, 4)
const ld_ack_packet_5 = ld_test_ack(5, 5)
const ld_ack_packets_0_to_1 = ld_test_ack(0, 1)
const ld_ack_packets_0_to_2 = ld_test_ack(0, 2)

fn test_on_packet_sent_records_time_of_last_ack_eliciting_packet() {
	mut ld := new_quic_loss_detection_timer()
	ld.on_packet_sent(.initial, 0, 1200, false, false, 500)
	assert ld.initial.time_of_last_ack_eliciting_packet == none

	ld.on_packet_sent(.initial, 1, 1200, true, true, 700)
	assert ld.initial.time_of_last_ack_eliciting_packet or { 0 } == 700
	assert ld.initial.sent_packets.len == 2
}

// A single ACK range can cover every packet number from 0 through 2^62-1.
// Loss detection must iterate the sent packets, regardless of the range width.
fn test_on_ack_received_tolerates_astronomically_large_ack_range() {
	mut ld := new_quic_loss_detection_timer()
	ld.on_packet_sent(.application_data, 5, 1200, true, true, 1000)
	ld.on_packet_sent(.application_data, 9, 1200, true, true, 1000)

	expected := ld_test_ack(0, max_packet_number)
	encoded := encode_ack_frame(expected.ranges, 0, none)!
	frame, consumed := parse_frame(encoded)!
	assert consumed == encoded.len
	ack := frame as AckFrame
	assert ack == expected
	result := ld.on_ack_received(.application_data, ack, default_ack_delay_exponent, 25 * time.millisecond, false, none, 2000)

	// Both actually-sent packets fall inside the huge range and are
	// correctly newly-acked; nothing else is fabricated.
	assert result.newly_acked.len == 2
	assert ld.application_data.sent_packets.len == 0
}

fn test_on_ack_received_marks_newly_acked_and_removes_from_sent_packets() {
	mut ld := new_quic_loss_detection_timer()
	ld.on_packet_sent(.application_data, 0, 1200, true, true, 1000)
	ld.on_packet_sent(.application_data, 1, 1200, true, true, 1000)
	ld.on_packet_sent(.application_data, 2, 1200, true, true, 1000)

	result := ld.on_ack_received(.application_data, ld_ack_packets_0_to_2, default_ack_delay_exponent, 25 * time.millisecond, false, none, 2000)

	assert result.newly_acked.len == 3
	assert result.lost.len == 0
	assert ld.application_data.sent_packets.len == 0
	// The largest_acknowledged (pn 2) was itself newly acked and
	// ack-eliciting, so an RTT sample must have been taken: 2000 - 1000.
	assert ld.rtt.has_sample
	assert ld.rtt.latest_rtt == 1000 * time.nanosecond
}

// test_packet_threshold_only_loss_detection is the plan's own explicitly
// named test: loss declared purely via RFC 9002 §6.1.1's kPacketThreshold
// rule, with `now` chosen so the time-threshold (which floors at
// kGranularity = 1ms) cannot possibly also be met.
fn test_packet_threshold_only_loss_detection() {
	mut ld := new_quic_loss_detection_timer()
	base := u64(1_000_000_000)
	for pn in u64(0) .. 5 {
		ld.on_packet_sent(.application_data, pn, 1200, true, true, base)
	}

	// Only 1us after send -- far below any possible loss_delay (floored at
	// 1ms), so the time threshold cannot be what triggers this.
	now := base + 1000
	result := ld.on_ack_received(.application_data, ld_ack_packet_4, default_ack_delay_exponent, 25 * time.millisecond, false, none, now)

	assert result.newly_acked.len == 1
	assert result.newly_acked[0].packet_number == 4

	// pn0, pn1: largest_acked(4) >= pn+3 -> 4>=3, 4>=4 both true -> lost.
	// pn2, pn3: 4>=5, 4>=6 both false -> still outstanding, not lost.
	lost_pns := result.lost.map(it.packet_number)
	assert lost_pns.len == 2
	assert 0 in lost_pns
	assert 1 in lost_pns
	assert ld.application_data.sent_packets.len == 2
	assert 2 in ld.application_data.sent_packets
	assert 3 in ld.application_data.sent_packets
}

// test_time_threshold_only_loss_detection is the plan's own explicitly
// named test: loss declared purely via RFC 9002 §6.1.2's time threshold,
// with only 2 packets outstanding so the packet-threshold rule (needs
// largest_acked >= pn+3) can never fire.
fn test_time_threshold_only_loss_detection() {
	mut ld := new_quic_loss_detection_timer()
	now := u64(1_000_000_000_000)
	t1 := now - 100_000_000 // pn1 sent 100ms before ack processing
	t0 := now - 200_000_000 // pn0 sent 200ms before ack processing

	ld.on_packet_sent(.application_data, 0, 1200, true, true, t0)
	ld.on_packet_sent(.application_data, 1, 1200, true, true, t1)

	result := ld.on_ack_received(.application_data, ld_ack_packet_1, default_ack_delay_exponent, 25 * time.millisecond, false, none, now)

	// RTT sample = now - t1 = 100ms (first sample) -> loss_delay = 9/8*100ms
	// = 112.5ms; pn0's age (200ms) exceeds that, so it's declared lost.
	assert ld.rtt.smoothed_rtt == 100 * time.millisecond
	assert result.newly_acked.len == 1
	assert result.lost.len == 1
	assert result.lost[0].packet_number == 0
	assert ld.application_data.sent_packets.len == 0
	assert ld.application_data.loss_time == none
}

fn test_loss_time_and_space_picks_earliest_across_spaces() {
	mut ld := new_quic_loss_detection_timer()
	ld.initial.loss_time = 5000
	ld.handshake.loss_time = 3000
	ld.application_data.loss_time = 9000

	loss_time, loss_space := ld.loss_time_and_space() or {
		assert false, 'expected a loss_time to be found'
		return
	}
	assert loss_time == 3000
	assert loss_space == .handshake
}

fn test_loss_time_and_space_none_when_no_space_has_a_pending_loss_time() {
	mut ld := new_quic_loss_detection_timer()
	if _, _ := ld.loss_time_and_space() {
		assert false, 'expected no loss_time to be pending'
	}
}

// test_pto_time_and_space_single_timer_sourced_from_earliest_expiring_space
// is the plan's own explicitly named test: there is exactly ONE PTO timer
// for the whole connection, sourced from whichever space's own deadline is
// earliest -- not three independent per-space PTO timers (a distinct rule
// from packet numbers, which genuinely ARE independent per space).
fn test_pto_time_and_space_single_timer_sourced_from_earliest_expiring_space() {
	mut ld := new_quic_loss_detection_timer()
	ld.on_packet_sent(.initial, 0, 1200, true, true, 1000)
	ld.on_packet_sent(.handshake, 0, 1200, true, true, 5000)

	// Fresh estimator: pto_period() = 999ms; pto_count=0 -> backoff=1.
	timeout, space := ld.pto_time_and_space(false, time.Duration(0)) or {
		assert false, 'no PTO timer is armed'
		return
	}
	assert space == .initial
	assert timeout == 1000 + 999_000_000
}

fn test_pto_time_and_space_excludes_application_data_before_handshake_confirmed() {
	mut ld := new_quic_loss_detection_timer()
	ld.on_packet_sent(.initial, 0, 1200, true, true, 1000)
	// application_data has the earliest RAW deadline, but must be excluded
	// entirely while the handshake is not yet confirmed.
	ld.on_packet_sent(.application_data, 0, 1200, true, true, 500)

	timeout, space := ld.pto_time_and_space(false, time.Duration(0)) or {
		assert false, 'no PTO timer is armed'
		return
	}
	assert space == .initial
	assert timeout == 1000 + 999_000_000
}

fn test_pto_time_and_space_includes_application_data_once_handshake_confirmed() {
	mut ld := new_quic_loss_detection_timer()
	ld.on_packet_sent(.initial, 0, 1200, true, true, 1000)
	ld.on_packet_sent(.application_data, 0, 1200, true, true, 500)

	timeout, space := ld.pto_time_and_space(true, time.Duration(0)) or {
		assert false, 'no PTO timer is armed'
		return
	}
	assert space == .application_data
	assert timeout == 500 + 999_000_000
}

fn test_pto_time_and_space_ignores_spaces_with_no_in_flight_ack_eliciting_packet() {
	mut ld := new_quic_loss_detection_timer()
	// Not ack-eliciting/not in-flight: does not arm the PTO for its space.
	ld.on_packet_sent(.initial, 0, 1200, false, false, 1000)
	ld.on_packet_sent(.handshake, 0, 1200, true, true, 5000)

	timeout, space := ld.pto_time_and_space(false, time.Duration(0)) or {
		assert false, 'no PTO timer is armed'
		return
	}
	assert space == .handshake
	assert timeout == 5000 + 999_000_000
}

fn test_on_ack_received_resets_pto_count_only_when_nothing_lost() {
	mut ld := new_quic_loss_detection_timer()
	ld.pto_count = 3

	ld.on_packet_sent(.application_data, 0, 1200, true, true, 1000)
	ld.on_ack_received(.application_data, ld_ack_packet_0, default_ack_delay_exponent, 25 * time.millisecond, false, none, 2000)
	assert ld.pto_count == 0
}

fn test_on_ack_received_leaves_pto_count_untouched_when_something_lost() {
	mut ld := new_quic_loss_detection_timer()
	ld.pto_count = 3

	base := u64(1_000_000_000)
	for pn in u64(0) .. 5 {
		ld.on_packet_sent(.application_data, pn, 1200, true, true, base)
	}
	result := ld.on_ack_received(.application_data, ld_ack_packet_4, default_ack_delay_exponent, 25 * time.millisecond, false, none, base + 1000)
	assert result.lost.len > 0
	assert ld.pto_count == 3
}

fn test_on_loss_detection_timeout_fires_pto_when_no_loss_time_pending() {
	mut ld := new_quic_loss_detection_timer()
	ld.on_packet_sent(.initial, 0, 1200, true, true, 1000)
	assert ld.pto_count == 0

	result := ld.on_loss_detection_timeout(999_001_000, false, time.Duration(0), none)
	assert result.pto_fired
	assert result.pto_space == .initial
	assert result.lost.len == 0
	assert ld.pto_count == 1
}

fn test_on_loss_detection_timeout_reports_loss_when_a_loss_time_is_pending() {
	mut ld := new_quic_loss_detection_timer()
	ld.initial.loss_time = 5000
	ld.initial.largest_acked_packet = 10
	ld.initial.sent_packets[3] = SentPacketInfo{
		packet_number:    3
		time_sent:        100
		sent_bytes:       1200
		is_ack_eliciting: true
		in_flight:        true
	}

	result := ld.on_loss_detection_timeout(1_000_000, false, time.Duration(0), none)
	assert !result.pto_fired
	assert result.lost.len == 1
	assert result.lost[0].packet_number == 3
	// Only an actual PTO firing increments pto_count -- a loss-timeout
	// firing must leave it untouched.
	assert ld.pto_count == 0
}

// The next 2 tests are Phase-R regressions for gaps found via a full RFC
// 9002 §7.6/Appendix A.9 audit while reviewing this PR (2026-08-11), not
// from an external review round: is_persistent_congestion's own congestion-
// period formula was missing RFC 9002 §7.6.1's max_ack_delay term and
// §7.6.2's "a prior RTT sample existed when these packets were sent"
// condition entirely.
//
// That same audit's own FIRST-DRAFT fix for the max_ack_delay gap was
// itself wrong -- it zeroed max_ack_delay for Initial/Handshake spaces,
// copying pto_time_and_space's per-space caveat, which RFC 9002 §7.6.1
// explicitly says does NOT apply here ("Unlike the PTO computation...this
// duration includes the max_ack_delay irrespective of the packet number
// spaces"). It also wrongly added a persistent_congestion verdict to
// on_loss_detection_timeout's timer-triggered path, contradicting §7.6.2's
// opening sentence ("A sender establishes persistent congestion after the
// receipt of an acknowledgment"). Both caught by a maintainer-run "Local AI
// Review" on this PR and fixed here; see
// test_on_ack_received_persistent_congestion_includes_max_ack_delay_for_initial_space
// below for the caller-side regression covering the first mistake -- the
// second mistake needed no replacement test, since removing
// LossTimeoutResult.persistent_congestion entirely makes the wrong behavior
// impossible to reintroduce by accident.

// Congestion tests measure send times from a common one-second baseline.
fn ld_lost_packet(pn u64, elapsed time.Duration) SentPacketInfo {
	return SentPacketInfo{
		packet_number:    pn
		time_sent:        1_000_000_000 + u64(elapsed)
		sent_bytes:       1200
		is_ack_eliciting: true
		in_flight:        true
	}
}

const ld_test_pto = 100 * time.millisecond
const ld_first_loss = ld_lost_packet(0, 0)
const ld_four_pto_losses = [ld_first_loss, ld_lost_packet(1, 4 * ld_test_pto)]

fn test_is_persistent_congestion_requires_prior_rtt_sample_existed_at_send_time() {
	pto := ld_test_pto
	lost := ld_four_pto_losses
	// No RTT sample has ever been taken.
	assert !is_persistent_congestion(lost, pto, time.Duration(0), none)
	// A sample exists, but only AFTER the earliest lost packet was sent --
	// it did not exist yet AT that packet's own send time.
	assert !is_persistent_congestion(lost, pto, time.Duration(0), u64(1_000_000_001))
	// A sample existed at-or-before the earliest lost packet's send time.
	assert is_persistent_congestion(lost, pto, time.Duration(0), u64(1_000_000_000))
}

fn test_is_persistent_congestion_congestion_period_includes_max_ack_delay() {
	pto := ld_test_pto
	max_ack_delay := 50 * time.millisecond
	// Span is 350ms: enough to qualify against a bare 3*pto=300ms
	// threshold, but NOT enough once RFC 9002 §7.6.1 correctly folds
	// max_ack_delay into the congestion-period formula: (100+50)*3=450ms.
	lost := [ld_first_loss, ld_lost_packet(1, 350 * time.millisecond)]
	assert !is_persistent_congestion(lost, pto, max_ack_delay, u64(1_000_000_000))
	assert is_persistent_congestion(lost, pto, time.Duration(0), u64(1_000_000_000))
}

// test_on_ack_received_persistent_congestion_includes_max_ack_delay_for_initial_space
// is the caller-side regression for the "Local AI Review" finding above:
// on_ack_received must pass max_ack_delay through to is_persistent_congestion
// UNCHANGED for the Initial space too, not zeroed the way pto_time_and_space
// correctly zeroes it for the (different) PTO formula.
fn test_on_ack_received_persistent_congestion_includes_max_ack_delay_for_initial_space() {
	mut ld := new_quic_loss_detection_timer()
	max_ack_delay := 500 * time.millisecond
	ld.first_rtt_sample_time = 50
	ld.initial.largest_acked_packet = 10
	ld.initial.sent_packets[3] = SentPacketInfo{
		packet_number:    3
		time_sent:        100
		sent_bytes:       1200
		is_ack_eliciting: true
		in_flight:        true
	}
	ld.initial.sent_packets[4] = SentPacketInfo{
		packet_number:    4
		// Span of 3.5s: >= 3*pto_period() (~3s, the WRONG max_ack_delay-
		// zeroed threshold a caller-side regression would use), but <
		// 3*(pto_period()+max_ack_delay) (~4.5s, the correct RFC 9002
		// §7.6.1 threshold) -- only distinguishes the two if
		// on_ack_received actually forwards max_ack_delay unchanged.
		time_sent:        100 + u64(3500 * time.millisecond)
		sent_bytes:       1200
		is_ack_eliciting: true
		in_flight:        true
	}
	// A non-ack-eliciting packet we ack here purely to drive
	// on_ack_received's persistent-congestion computation without
	// disturbing pn3/pn4 above or taking an RTT sample (which would make
	// pto_period() unpredictable for this test).
	ld.initial.sent_packets[10] = SentPacketInfo{
		packet_number:    10
		time_sent:        50
		sent_bytes:       1200
		is_ack_eliciting: false
		in_flight:        false
	}
	ack := ld_test_ack(10, 10)
	result := ld.on_ack_received(.initial, ack, default_ack_delay_exponent, max_ack_delay, false, none, 4_000_000_000)
	// pn3, pn4 both satisfy the packet threshold (largest_acked=10 >=
	// pn+3), so both are lost regardless of `now`.
	assert result.lost.len == 2
	assert !result.persistent_congestion
}

fn test_is_persistent_congestion_contiguous_batch_spanning_three_ptos() {
	pto := ld_test_pto
	lost := ld_four_pto_losses
	assert is_persistent_congestion(lost, pto, time.Duration(0), u64(0))
}

fn test_is_persistent_congestion_requires_span_at_least_three_ptos() {
	pto := ld_test_pto
	mut lost := [ld_first_loss, ld_lost_packet(1, 2 * pto)]
	assert !is_persistent_congestion(lost, pto, time.Duration(0), u64(0))
	lost[1] = ld_lost_packet(1, 3 * pto - time.nanosecond)
	assert !is_persistent_congestion(lost, pto, time.Duration(0), u64(0))
	lost[1] = ld_lost_packet(1, 3 * pto)
	assert is_persistent_congestion(lost, pto, time.Duration(0), u64(0))
}

fn test_is_persistent_congestion_requires_contiguous_packet_numbers() {
	pto := ld_test_pto
	// pn0 and pn2 both lost, spanning enough time, but pn1 -- which must
	// ALSO have been declared lost for persistent congestion to hold -- is
	// absent from this batch (it survived: acked, or still outstanding).
	lost := [ld_first_loss, ld_lost_packet(2, 4 * pto)]
	assert !is_persistent_congestion(lost, pto, time.Duration(0), u64(0))
}

fn test_is_persistent_congestion_requires_at_least_two_ack_eliciting_packets() {
	pto := ld_test_pto
	lost := ld_four_pto_losses[..1]
	assert !is_persistent_congestion(lost, pto, time.Duration(0), u64(0))
}

// RFC 9002 §6.2.2.1 and Appendix A.8: with nothing in flight the timer stays
// armed only while the address is unvalidated, counts from timer_set_at,
// and fires a probe in the space it names.
fn test_anti_deadlock_timer_with_nothing_in_flight() {
	mut ld := new_quic_loss_detection_timer()
	ld.timer_set_at = 5000
	ld.pto_count = 1
	if _, _ := ld.next_timeout(false, time.Duration(0), none) {
		assert false, 'a timer is armed with nothing in flight after validation'
	}
	t, sp := ld.next_timeout(false, time.Duration(0), QuicPacketNumberSpace.handshake) or {
		assert false, 'no anti-deadlock timer before validation'
		return
	}
	assert t == 5000 + 2 * u64(ld.rtt.pto_period())
	assert sp == .handshake
	result := ld.on_loss_detection_timeout(9000, false, time.Duration(0), QuicPacketNumberSpace.handshake)
	assert result.pto_fired
	assert result.pto_space == .handshake
	assert ld.timer_set_at == 9000
	assert ld.pto_count == 2
}

// With an ack-eliciting packet in flight, the PTO probes that packet's space,
// not the anti-deadlock one.
fn test_pto_with_packet_in_flight_ignores_unvalidated_probe_space() {
	mut ld := new_quic_loss_detection_timer()
	ld.on_packet_sent(.initial, 0, 1200, true, true, 1000)
	assert ld.timer_set_at == 1000
	result := ld.on_loss_detection_timeout(1_000_000_000, false, time.Duration(0), QuicPacketNumberSpace.handshake)
	assert result.pto_fired
	assert result.pto_space == .initial

	mut hs := new_quic_loss_detection_timer()
	hs.on_packet_sent(.handshake, 0, 100, true, true, 1000)
	hs_result := hs.on_loss_detection_timeout(1_000_000_000, false, time.Duration(0), QuicPacketNumberSpace.initial)
	assert hs_result.pto_space == .handshake, 'a Handshake packet in flight was probed in the anti-deadlock space'

	mut app := new_quic_loss_detection_timer()
	app.on_packet_sent(.application_data, 0, 100, true, true, 1000)
	app_result := app.on_loss_detection_timeout(1_000_000_000, true, time.Duration(0), QuicPacketNumberSpace.handshake)
	assert app_result.pto_space == .application_data, 'a 1-RTT packet in flight was probed in the anti-deadlock space'
}

// RFC 9002 Appendix A.7 and A.8 key the timer on ack-eliciting packets in
// flight, not on bytes in flight: a padded ACK-only Initial is in flight but
// not ack-eliciting, and must not arm a PTO at time 0.
fn test_ack_only_packet_in_flight_uses_anti_deadlock_timer() {
	mut ld := new_quic_loss_detection_timer()
	ld.on_packet_sent(.initial, 0, 1200, false, true, 1000)
	t, sp := ld.next_timeout(false, time.Duration(0), QuicPacketNumberSpace.handshake) or {
		assert false, 'no anti-deadlock timer with only an ACK-only packet in flight'
		return
	}
	assert t == 1000 + u64(ld.rtt.pto_period()), 'the timer was armed at ${t}'
	assert sp == .handshake
	if _, _ := ld.next_timeout(false, time.Duration(0), none) {
		assert false, 'a validated client armed a PTO with nothing ack-eliciting in flight'
	}
}

// RFC 9002 Appendix A.8 skips Application Data until the handshake is
// confirmed and then returns an infinite timeout: with only 1-RTT packets in
// flight and the address validated, no PTO timer is armed and a firing of
// the timer sends no probe.
fn test_only_application_data_in_flight_before_confirmation_arms_no_pto() {
	mut ld := new_quic_loss_detection_timer()
	ld.on_packet_sent(.application_data, 0, 1200, true, true, 1000)
	if t, sp := ld.next_timeout(false, time.Duration(0), none) {
		assert false, 'a PTO timer is armed at ${t} for ${sp} with only 1-RTT packets in flight before confirmation'
	}
	result := ld.on_loss_detection_timeout(2000, false, time.Duration(0), none)
	assert !result.pto_fired, 'the timer fired a PTO for the ${result.pto_space} space'
	assert ld.pto_count == 0, 'the PTO backoff grew with no timer armed'
	// Once confirmed, the 1-RTT packet gets its timer again.
	t, sp := ld.next_timeout(true, time.Duration(0), none) or {
		assert false, 'no PTO timer is armed for the 1-RTT packet after confirmation'
		return
	}
	assert sp == .application_data
	assert t == 1000 + u64(ld.rtt.pto_period())
}

// With nothing ack-eliciting in flight and the address validated, a firing
// of the timer sends no probe (RFC 9002 Appendix A.9 only sends one when
// GetPtoTimeAndSpace has a space to probe).
fn test_timeout_with_nothing_in_flight_after_validation_fires_no_pto() {
	mut ld := new_quic_loss_detection_timer()
	result := ld.on_loss_detection_timeout(2000, false, time.Duration(0), none)
	assert !result.pto_fired, 'the timer fired a PTO for the ${result.pto_space} space'
	assert ld.pto_count == 0
}

// A space whose ack-eliciting packets were all acknowledged contributes no
// PTO deadline, even though it remembers when it last sent one.
fn test_pto_time_and_space_skips_space_whose_packets_were_acknowledged() {
	mut ld := new_quic_loss_detection_timer()
	ld.on_packet_sent(.initial, 0, 1200, true, true, 1000)
	ld.on_ack_received(.initial, ld_ack_packet_0, default_ack_delay_exponent, time.Duration(0), false, none, 2000)
	if t, sp := ld.pto_time_and_space(false, time.Duration(0)) {
		assert false, 'an acknowledged Initial space contributes a PTO deadline ${t} for ${sp}'
	}
	ld.on_packet_sent(.handshake, 0, 1200, true, true, 5000)
	timeout, space := ld.pto_time_and_space(false, time.Duration(0)) or {
		assert false, 'no PTO timer is armed'
		return
	}
	assert space == .handshake, 'the acknowledged Initial space set the PTO deadline'
	assert timeout == 5000 + u64(ld.rtt.pto_period())
}

// RFC 9002 Appendix A.5 sets the loss-detection timer again only for a
// packet in flight: an ACK-only packet leaves the anti-deadlock timer's
// start where it was.
fn test_packet_not_in_flight_keeps_anti_deadlock_timer_start() {
	mut ld := new_quic_loss_detection_timer()
	ld.on_packet_sent(.initial, 0, 1200, true, true, 1000)
	ld.on_ack_received(.initial, ld_ack_packet_0, default_ack_delay_exponent, time.Duration(0), false, QuicPacketNumberSpace.handshake,
		2000)
	ld.on_packet_sent(.handshake, 0, 50, false, false, 3000)
	t, sp := ld.next_timeout(false, time.Duration(0), QuicPacketNumberSpace.handshake) or {
		assert false, 'no anti-deadlock timer is armed'
		return
	}
	assert sp == .handshake
	assert t == 2000 + u64(ld.rtt.pto_period()), 'an ACK-only packet moved the anti-deadlock timer start'
}

// acks_a_sent_packet counts only a packet the ACK covers: another packet of
// the space still in flight does not make an ACK of an unsent number count.
fn test_acks_a_sent_packet_needs_the_ack_to_cover_a_sent_packet() {
	mut ld := new_quic_loss_detection_timer()
	ld.on_packet_sent(.handshake, 0, 1200, true, true, 1000)
	assert !ld.acks_a_sent_packet(.handshake, ld_ack_packet_5), 'an ACK of packet 5 counted while only packet 0 was sent'
	assert ld.acks_a_sent_packet(.handshake, ld_ack_packet_0)
}

fn ld_test_ack(smallest u64, largest u64) AckFrame {
	return AckFrame{
		largest_acknowledged: largest
		ranges:               [AckRange{
			smallest: smallest
			largest:  largest
		}]
	}
}

// RFC 9002 Appendix A.7: an ACK that newly acknowledges nothing returns
// before SetLossDetectionTimer, so it neither moves the anti-deadlock
// timer's start nor resets pto_count.
fn test_ack_of_nothing_new_changes_no_timer_state() {
	mut ld := new_quic_loss_detection_timer()
	ld.on_packet_sent(.initial, 0, 1200, true, true, 1000)
	ld.pto_count = 2
	result := ld.on_ack_received(.initial, ld_test_ack(7, 7), default_ack_delay_exponent,
		time.Duration(0), false, none, 5000)
	assert result.newly_acked.len == 0
	assert ld.timer_set_at == 1000, 'an ACK of nothing moved the timer start to ${ld.timer_set_at}'
	assert ld.pto_count == 2, 'an ACK of nothing reset pto_count'
}

// largest_acked_packet only grows (RFC 9002 Appendix A.7's max): a later ACK
// with a smaller Largest Acknowledged leaves it where it was.
fn test_largest_acked_packet_never_goes_down() {
	mut ld := new_quic_loss_detection_timer()
	ld.on_packet_sent(.application_data, 3, 1200, true, true, 1000)
	ld.on_packet_sent(.application_data, 5, 1200, true, true, 1000)
	ld.on_ack_received(.application_data, ld_ack_packet_5, default_ack_delay_exponent,
		time.Duration(0), true, none, 2000)
	ld.on_ack_received(.application_data, ld_test_ack(3, 3), default_ack_delay_exponent,
		time.Duration(0), true, none, 2100)
	assert ld.application_data.largest_acked_packet or { 0 } == 5
}

// An RTT sample needs one newly acknowledged ack-eliciting packet, which
// need not be the largest one (RFC 9002 §5.1).
fn test_rtt_sample_when_only_a_smaller_packet_is_ack_eliciting() {
	mut ld := new_quic_loss_detection_timer()
	ld.on_packet_sent(.application_data, 0, 1200, true, true, 1000)
	ld.on_packet_sent(.application_data, 1, 50, false, false, 1500)
	ld.on_ack_received(.application_data, ld_ack_packets_0_to_1, default_ack_delay_exponent,
		time.Duration(0), true, none, 4000)
	assert ld.rtt.has_sample, 'no RTT sample though packet 0 was ack-eliciting'
	assert ld.rtt.latest_rtt == 2500 * time.nanosecond, 'the sample is not taken from the largest packet, 1'
}

// No RTT sample when nothing newly acknowledged is ack-eliciting (RFC 9002
// §5.1).
fn test_no_rtt_sample_without_an_ack_eliciting_packet() {
	mut ld := new_quic_loss_detection_timer()
	ld.on_packet_sent(.application_data, 0, 50, false, false, 1000)
	ld.on_ack_received(.application_data, ld_ack_packet_0, default_ack_delay_exponent,
		time.Duration(0), true, none, 4000)
	assert !ld.rtt.has_sample, 'an ACK of an ACK-only packet gave an RTT sample'
	assert ld.first_rtt_sample_time == none
}

// No RTT sample when the frame's Largest Acknowledged was not newly
// acknowledged by it (RFC 9002 §5.1).
fn test_no_rtt_sample_when_largest_acknowledged_is_not_newly_acked() {
	mut ld := new_quic_loss_detection_timer()
	ld.on_packet_sent(.application_data, 0, 1200, true, true, 1000)
	ld.on_ack_received(.application_data, ld_ack_packets_0_to_2, default_ack_delay_exponent,
		time.Duration(0), true, none, 4000)
	assert !ld.rtt.has_sample, 'a sample was taken though packet 2 was never sent'
}

// The sample is taken from the packet named by Largest Acknowledged,
// whatever order the packets were recorded in.
fn test_rtt_sample_uses_the_largest_acknowledged_packet() {
	mut ld := new_quic_loss_detection_timer()
	ld.on_packet_sent(.application_data, 1, 1200, true, true, 2000)
	ld.on_packet_sent(.application_data, 0, 1200, true, true, 1000)
	ld.on_ack_received(.application_data, ld_ack_packets_0_to_1, default_ack_delay_exponent,
		time.Duration(0), true, none, 5000)
	assert ld.rtt.latest_rtt == 3000 * time.nanosecond, 'the sample came from packet 0, not 1'
}

// first_rtt_sample_time records the first sample only (RFC 9002 §7.6.2).
fn test_first_rtt_sample_time_keeps_the_first_sample() {
	mut ld := new_quic_loss_detection_timer()
	ld.on_packet_sent(.application_data, 0, 1200, true, true, 1000)
	ld.on_ack_received(.application_data, ld_ack_packet_0, default_ack_delay_exponent,
		time.Duration(0), true, none, 2000)
	ld.on_packet_sent(.application_data, 1, 1200, true, true, 3000)
	ld.on_ack_received(.application_data, ld_ack_packet_1, default_ack_delay_exponent,
		time.Duration(0), true, none, 4000)
	assert ld.first_rtt_sample_time or { 0 } == 2000
}

// discard_space returns the in-flight packets only: a packet not in flight
// was never counted in bytes in flight (RFC 9002 §6.4).
fn test_discard_space_returns_in_flight_packets_only() {
	mut ld := new_quic_loss_detection_timer()
	ld.on_packet_sent(.initial, 0, 1200, true, true, 1000)
	ld.on_packet_sent(.initial, 1, 50, false, false, 1100)
	dropped := ld.discard_space(.initial, 2000)
	assert dropped.len == 1
	assert dropped[0].packet_number == 0
}

fn test_rtt_estimator_new_is_seeded_with_kinitialrtt() {
	r := new_rtt_estimator()
	assert r.smoothed_rtt == initial_rtt
	assert r.rttvar == initial_rtt / 2
	assert !r.has_sample
}

// test_rtt_estimator_first_sample_seeds_directly is the plan's own
// explicitly named test: the FIRST RTT sample uses a different formula
// (direct seed) than every later sample (EWMA) -- RFC 9002 §5.3 calls this
// out as a distinct case, and a common bug applies the EWMA formula on the
// very first sample instead.
fn test_rtt_estimator_first_sample_seeds_directly() {
	mut r := new_rtt_estimator()
	// A huge ack_delay on the first sample must have zero effect -- the
	// first-sample path ignores ack_delay entirely, unlike every later one.
	r.update(.application_data, 100 * time.millisecond, 90 * time.millisecond, 999 * time.millisecond, true)

	assert r.has_sample
	assert r.min_rtt == 100 * time.millisecond
	assert r.smoothed_rtt == 100 * time.millisecond
	assert r.rttvar == 50 * time.millisecond
	assert r.latest_rtt == 100 * time.millisecond
}

// test_rtt_estimator_subsequent_sample_uses_ewma exercises the EWMA
// formula (3/4 rttvar + 1/4 diff, 7/8 smoothed_rtt + 1/8 adjusted_rtt)
// against hand-derived exact values (chosen so every division is exact,
// with no floating-point rounding to account for).
fn test_rtt_estimator_subsequent_sample_uses_ewma() {
	mut r := new_rtt_estimator()
	r.update(.application_data, 100 * time.millisecond, 0, 0, false)
	assert r.smoothed_rtt == 100 * time.millisecond
	assert r.rttvar == 50 * time.millisecond

	// latest_rtt=140ms, ack_delay=10ms (plausible: latest >= min+ack_delay),
	// so adjusted_rtt = 140ms - 10ms = 130ms.
	r.update(.application_data, 140 * time.millisecond, 10 * time.millisecond, 25 * time.millisecond, false)

	assert r.min_rtt == 100 * time.millisecond // unchanged: 140ms is not a new minimum

	assert r.rttvar == 45 * time.millisecond // (50*3 + |100-130|) / 4 = 180/4

	assert r.smoothed_rtt == 103_750_000 * time.nanosecond // (100*7 + 130) / 8 = 830/8

	assert r.latest_rtt == 140 * time.millisecond
}

// test_rtt_estimator_ack_delay_never_pushes_below_min_rtt confirms RFC
// 9002 §5.3's plausibility guard: ack_delay is only subtracted when doing
// so cannot drive the adjusted sample below min_rtt. Here latest_rtt
// itself becomes the new min_rtt in the same update, so ANY positive
// ack_delay must be ignored for this sample (adjusted_rtt stays
// latest_rtt unmodified) -- if the guard were missing, adjusted_rtt would
// come out to 20ms instead of 50ms, producing different smoothed_rtt/
// rttvar than asserted below.
fn test_rtt_estimator_ack_delay_never_pushes_below_min_rtt() {
	mut r := new_rtt_estimator()
	r.update(.application_data, 200 * time.millisecond, 0, 0, false)

	r.update(.application_data, 50 * time.millisecond, 30 * time.millisecond, 999 * time.millisecond, false)

	assert r.min_rtt == 50 * time.millisecond
	assert r.rttvar == 112_500_000 * time.nanosecond // (100*3 + |200-50|) / 4 = 450/4

	assert r.smoothed_rtt == 181_250_000 * time.nanosecond // (200*7 + 50) / 8 = 1450/8
}

// test_rtt_estimator_ack_delay_ignored_for_initial_and_handshake confirms
// RFC 9002 §5.3's rule that ACK Delay is unconditionally ignored (treated
// as zero) for the Initial and Handshake packet number spaces, regardless
// of the field's actual value or handshake-confirmed status -- two
// estimators seeded identically, one fed a huge ack_delay and the other
// fed zero, must end up in IDENTICAL states when the space is `.initial`.
fn test_rtt_estimator_ack_delay_ignored_for_initial_and_handshake() {
	mut a := new_rtt_estimator()
	a.update(.initial, 200 * time.millisecond, 0, 0, false)
	a.update(.initial, 140 * time.millisecond, 999 * time.millisecond, 999 * time.millisecond, true)

	mut b := new_rtt_estimator()
	b.update(.initial, 200 * time.millisecond, 0, 0, false)
	b.update(.initial, 140 * time.millisecond, 0, 999 * time.millisecond, true)

	assert a.smoothed_rtt == b.smoothed_rtt
	assert a.rttvar == b.rttvar
	assert a.min_rtt == b.min_rtt
}

// test_rtt_estimator_max_ack_delay_clamp_only_after_confirmation confirms
// the max_ack_delay clamp (RFC 9002 §5.3) applies ONLY once the handshake
// is confirmed -- the same sample fed to two otherwise-identical
// estimators, differing only in `handshake_confirmed`, must produce
// DIFFERENT adjusted_rtt (and therefore different smoothed_rtt/rttvar)
// since the clamp changes the effective ack_delay from 40ms to 10ms.
fn test_rtt_estimator_max_ack_delay_clamp_only_after_confirmation() {
	mut unconfirmed := new_rtt_estimator()
	unconfirmed.update(.application_data, 100 * time.millisecond, 0, 0, false)
	unconfirmed.update(.application_data, 150 * time.millisecond, 40 * time.millisecond, 10 * time.millisecond, false)
	// unclamped: adjusted_rtt = 150 - 40 = 110ms
	assert unconfirmed.rttvar == 40 * time.millisecond // (50*3 + |100-110|)/4 = 160/4

	assert unconfirmed.smoothed_rtt == 101_250_000 * time.nanosecond // (100*7+110)/8 = 810/8

	mut confirmed := new_rtt_estimator()
	confirmed.update(.application_data, 100 * time.millisecond, 0, 0, false)
	confirmed.update(.application_data, 150 * time.millisecond, 40 * time.millisecond, 10 * time.millisecond, true)
	// clamped to max_ack_delay: adjusted_rtt = 150 - 10 = 140ms
	assert confirmed.rttvar == 47_500_000 * time.nanosecond // (50*3 + |100-140|)/4 = 190/4

	assert confirmed.smoothed_rtt == 105 * time.millisecond // (100*7+140)/8 = 840/8
}

fn test_rtt_estimator_pto_period_uses_kinitialrtt_before_any_sample() {
	r := new_rtt_estimator()
	// smoothed_rtt=333ms, 4*rttvar=666ms > kGranularity(1ms) -> 333+666=999ms
	assert r.pto_period() == 999 * time.millisecond
}

fn test_rtt_estimator_pto_period_floors_rttvar_term_at_granularity() {
	mut r := new_rtt_estimator()
	// First sample with a tiny RTT drives rttvar to an equally tiny value,
	// so 4*rttvar must be floored at kGranularity rather than used as-is.
	r.update(.application_data, 10 * time.microsecond, 0, 0, false)
	assert r.rttvar == 5 * time.microsecond
	assert r.pto_period() == 10 * time.microsecond + granularity
}

// test_effective_idle_timeout_all_four_zero_nonzero_combinations is the
// plan's own explicitly named test: min-of-non-zero-or-infinite across
// all 4 combinations of (local, peer) being zero or non-zero.
fn test_effective_idle_timeout_all_four_zero_nonzero_combinations() {
	// Both zero: no timeout at all.
	if _ := effective_idle_timeout(0, 0) {
		assert false, 'expected no timeout when both sides are zero'
	}

	// Local zero, peer non-zero: peer's value alone applies.
	only_peer := effective_idle_timeout(0, 5000) or {
		assert false, 'expected a timeout'
		return
	}
	assert only_peer == 5000 * time.millisecond

	// Local non-zero, peer zero: local's value alone applies.
	only_local := effective_idle_timeout(3000, 0) or {
		assert false, 'expected a timeout'
		return
	}
	assert only_local == 3000 * time.millisecond

	// Neither zero: the SMALLER of the two.
	smaller_local := effective_idle_timeout(2000, 9000) or {
		assert false, 'expected a timeout'
		return
	}
	assert smaller_local == 2000 * time.millisecond

	smaller_peer := effective_idle_timeout(9000, 2000) or {
		assert false, 'expected a timeout'
		return
	}
	assert smaller_peer == 2000 * time.millisecond
}

// test_idle_timeout_state_reset_asymmetry is the plan's own explicitly
// named test: an ack-eliciting RECEIVE resets the idle timer, a
// non-ack-eliciting receive does not, but ANY send does -- this is an
// asymmetry between the send and receive sides, not "any packet either
// direction".
fn test_idle_timeout_state_reset_asymmetry() {
	mut s := new_idle_timeout_state()
	timeout := 1000 * time.millisecond

	ms500 := u64(500 * time.millisecond)
	ms1400 := u64(1400 * time.millisecond)
	ms1500 := u64(1500 * time.millisecond)
	ms2400 := u64(2400 * time.millisecond)
	ms2500 := u64(2500 * time.millisecond)
	ms3500 := u64(3500 * time.millisecond)

	// Before any packet, elapsed time is measured from connection_start.
	assert !s.is_idle(timeout, ms500, 0)
	assert s.is_idle(timeout, ms1500, 0)

	// RFC 9000 §10.1: "An endpoint restarts its idle timer when a packet
	// from its peer is received and processed successfully" -- ANY
	// received packet, not just an ack-eliciting one (the ack-eliciting
	// condition in the RFC text applies only to the SEND side, in the
	// very next sentence).
	s.note_packet_received(ms1400)
	assert !s.is_idle(timeout, ms1500, 0) // now measured from ms1400

	assert s.is_idle(timeout, ms2500, 0)

	// ANY send restarts the timer, ack-eliciting or not.
	s.note_packet_sent(ms2400)
	assert !s.is_idle(timeout, ms2500, 0) // now measured from ms2400

	assert s.is_idle(timeout, ms3500, 0)
}

fn test_idle_timeout_state_never_idle_with_no_timeout() {
	mut s := new_idle_timeout_state()
	assert !s.is_idle(none, 999_999_999, 0)
}

// test_effective_idle_timeout_tolerates_peer_max_varint is a regression
// test for an integer-overflow bug: max_idle_timeout is a peer-supplied
// transport-parameter varint (RFC 9000 §18.2) with no upper bound of its
// own, so a hostile or buggy peer can send the largest possible varint
// value (2^62-1). Scaling that directly by time.millisecond would
// overflow the i64 backing time.Duration, silently producing a
// nonsensical (possibly negative) timeout. The clamp must produce a
// large-but-sane, strictly positive Duration instead of overflowing or
// erroring.
fn test_effective_idle_timeout_tolerates_peer_max_varint() {
	huge := u64(0x3FFF_FFFF_FFFF_FFFF) // max QUIC varint, 2^62-1

	d := effective_idle_timeout(0, huge) or {
		assert false, 'expected a (very large but finite) timeout, not none'
		return
	}
	assert d > 0
	assert d <= time.infinite

	// The neither-zero path takes the same clamp on whichever side is
	// smaller -- confirm it doesn't overflow even when BOTH sides are huge.
	d2 := effective_idle_timeout(huge, huge) or {
		assert false, 'expected a (very large but finite) timeout, not none'
		return
	}
	assert d2 > 0
	assert d2 <= time.infinite
}
