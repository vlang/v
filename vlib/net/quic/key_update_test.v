module quic

import crypto.hkdf
import crypto.sha256
import encoding.hex

const initial_test_secret = []u8{len: 32, init: u8(index)}

// Two successive RFC 9001 key updates calculated independently with Python's
// hmac.digest using SHA-256 and the TLS 1.3 "quic ku" label.
const first_test_secret = hex.decode('6a4ca349a77d8643fc3d19b944d2c3de71cfc6727dff1962e00a30a6c5f4a7cd')!
const second_test_secret = hex.decode('035c2e10c0849c79e2ae34b09716245b8903e0a7562aa6e60fd9cc9b571c67e4')!

fn test_derive_updated_secret_matches_independent_hkdf_computation() {
	got := derive_updated_secret(initial_test_secret)!

	// Cross-check against a hand-assembled HkdfLabel + hkdf.expand call,
	// bypassing derive_updated_secret/hkdf_expand_label entirely, so this
	// isn't just checking derive_updated_secret against itself.
	full_label := 'tls13 quic ku'
	mut hkdf_label := []u8{cap: 2 + 1 + full_label.len + 1}
	hkdf_label << u8(32 >> 8)
	hkdf_label << u8(32)
	hkdf_label << u8(full_label.len)
	hkdf_label << full_label.bytes()
	hkdf_label << u8(0) // empty context
	independently := hkdf.expand(sha256.new, initial_test_secret, hkdf_label.bytestr(), 32)!
	assert got == independently
	assert got.len == 32
}

fn test_key_update_state_starts_at_phase_zero() {
	s := new_key_update_state(initial_test_secret)!
	assert s.current_phase_bit() == false
}

fn test_key_update_state_matched_phase_resolves_to_current_keys() {
	s := new_key_update_state(initial_test_secret)!
	resolution := s.resolve_read_keys(false, 5)!
	assert resolution.is_new_update == false
	assert resolution.is_previous_phase == false
	assert resolution.keys == s.current_keys
}

fn test_key_update_state_full_update_and_reordered_previous_phase_packet() {
	mut s := new_key_update_state(initial_test_secret)!
	original_keys := s.current_keys

	// First mismatched-phase packet: no packet has been processed yet in
	// the current phase, so this can only be a genuine new update.
	first_resolution := s.resolve_read_keys(true, 100)!
	assert first_resolution.is_new_update == true
	assert first_resolution.is_previous_phase == false
	assert first_resolution.keys != original_keys

	s.note_successful_decrypt(first_resolution, 100)!
	assert s.current_phase_bit() == true
	assert s.current_keys == first_resolution.keys

	// A packet matching the NEW current phase, with a higher packet
	// number, resolves normally.
	matched := s.resolve_read_keys(true, 150)!
	assert matched.is_new_update == false
	assert matched.is_previous_phase == false
	s.note_successful_decrypt(matched, 150)!

	// A reordered packet from BEFORE the update (old phase bit, packet
	// number lower than anything seen in the current phase) must resolve
	// to the RETAINED previous keys -- exactly the original ones.
	reordered := s.resolve_read_keys(false, 50)!
	assert reordered.is_new_update == false
	assert reordered.is_previous_phase == true
	assert reordered.keys == original_keys

	// Processing the reordered packet must NOT disturb current-phase
	// bookkeeping.
	s.note_successful_decrypt(reordered, 50)!
	still_matched := s.resolve_read_keys(true, 149)!
	// 149 < 150 (the min_pn_in_current_phase) but STILL matches the
	// current phase bit, so this is not a phase mismatch at all --
	// matched-phase packets always use current keys regardless of
	// ordering.
	assert still_matched.is_new_update == false
	assert still_matched.is_previous_phase == false
}

// test_key_update_state_tolerates_resolving_before_committing simulates a
// caller that resolves TWO packets (e.g. from the same coalesced datagram)
// before committing EITHER -- both resolutions look like a genuine new
// update at resolve time, since neither has actually been committed yet.
// note_successful_decrypt must still only apply ONE real key update: the
// second commit re-derives its classification fresh against the state AS
// OF THAT COMMIT (already advanced by the first), recognizing it as an
// ordinary matched-phase packet rather than mis-promoting a second time.
fn test_key_update_state_tolerates_resolving_before_committing() {
	mut s := new_key_update_state(initial_test_secret)!

	resolution_a := s.resolve_read_keys(true, 100)!
	resolution_b := s.resolve_read_keys(true, 105)!
	assert resolution_a.is_new_update == true
	assert resolution_b.is_new_update == true // stale-but-expected: nothing committed yet

	s.note_successful_decrypt(resolution_a, 100)!
	assert s.current_phase_bit() == true
	assert s.updates_accepted == 1

	s.note_successful_decrypt(resolution_b, 105)!
	assert s.updates_accepted == 1
	assert s.current_phase_bit() == true
}

fn test_key_update_state_rejects_previous_phase_packet_once_discarded() {
	mut s := new_key_update_state(initial_test_secret)!
	first_resolution := s.resolve_read_keys(true, 100)!
	s.note_successful_decrypt(first_resolution, 100)!

	s.discard_previous_keys()
	s.resolve_read_keys(false, 50) or {
		assert err.msg().contains('no previous keys are retained')
		return
	}
	assert false, 'expected resolving a previous-phase packet to fail once discarded'
}

// test_key_update_state_preserves_header_protection_key_across_update is a
// Phase-R reproduction (Copilot findings on vlang/v#27881, pullrequestreview
// 4885595852): RFC 9001 §6 rotates ONLY the packet-protection key/IV on a
// key update -- the header-protection key is derived once per encryption
// level and never updates within it. Deriving `hp` fresh (as
// derive_packet_protection_keys does for EVERY field) desyncs this client's
// header-protection key from what a real, compliant peer keeps.
fn test_key_update_state_preserves_header_protection_key_across_update() {
	mut s := new_key_update_state(initial_test_secret)!
	original_hp := s.current_keys.hp

	resolution := s.resolve_read_keys(true, 100)!
	assert resolution.keys.hp == original_hp

	s.note_successful_decrypt(resolution, 100)!
	assert s.current_keys.hp == original_hp
}

// test_key_update_state_second_update_does_not_corrupt_bookkeeping_via_stale_reordered_packet
// is a Phase-R reproduction (same review): the phase bit is a single bit
// with period-2 parity, so after a SECOND update the phase bit cycles back
// to the value it had at generation 0. note_successful_decrypt's matched-
// phase branch compared resolution.packet_phase against s.current_phase --
// a genuinely old generation-0 packet, committed AFTER a second update has
// already flipped current_phase back to that same bit value, was
// mis-classified as belonging to the NEW (generation 2) phase, corrupting
// min_pn_in_current_phase and misleading subsequent resolutions.
fn test_key_update_state_second_update_does_not_corrupt_bookkeeping_via_stale_reordered_packet() {
	mut s := new_key_update_state(initial_test_secret)!

	// First update: generation 0 -> generation 1 (phase false -> true).
	first := s.resolve_read_keys(true, 100)!
	s.note_successful_decrypt(first, 100)!
	assert s.current_secret == first_test_secret
	assert s.current_phase_bit() == true

	// Resolve BOTH before committing either -- a genuinely reordered
	// generation-0 packet (PN 50, phase false) and a genuine second update
	// (generation 2, also phase false -- phase alternates and 2 is even).
	old_resolution := s.resolve_read_keys(false, 50)!
	assert old_resolution.is_previous_phase == true
	new_resolution := s.resolve_read_keys(false, 200)!
	assert new_resolution.is_new_update == true

	// Commit the genuine second update first.
	s.note_successful_decrypt(new_resolution, 200)!
	assert s.current_secret == second_test_secret
	assert s.current_phase_bit() == false // back to phase 0, by parity -- generation 2

	// Commit the OLD, generation-0 resolution. Its phase bit (false) now
	// coincidentally matches s.current_phase (also false, but for
	// generation 2) -- it must NOT be treated as belonging to generation 2.
	s.note_successful_decrypt(old_resolution, 50)!
	assert s.current_secret == second_test_secret

	// A genuinely still-outstanding generation-1 packet (reordered, PN
	// between the corrupted-50 and correct-200 thresholds) must still
	// resolve as a previous-phase packet using the retained generation-1
	// keys -- not be misread as yet another brand new update because
	// bookkeeping was corrupted down to 50.
	still_generation_one := s.resolve_read_keys(true, 100)!
	assert still_generation_one.is_previous_phase == true
	assert still_generation_one.is_new_update == false
	assert still_generation_one.keys == first.keys
}

fn test_key_update_state_enforces_update_count_limit() {
	mut s := new_key_update_state(initial_test_secret)!
	mut phase_to_use := true
	mut pn := u64(1)

	for _ in 0 .. max_key_updates_accepted {
		resolution := s.resolve_read_keys(phase_to_use, pn)!
		s.note_successful_decrypt(resolution, pn)!
		phase_to_use = !phase_to_use
		pn += 10
	}

	resolution := s.resolve_read_keys(phase_to_use, pn)!
	s.note_successful_decrypt(resolution, pn) or {
		assert err.msg().contains('too many key updates')
		return
	}
	assert false, 'expected the update count limit to be enforced'
}
