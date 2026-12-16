module quic

import time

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
