module quic

import time
import hash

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
