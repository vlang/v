module quic

const crypto_hello = crypto_test_bytes('hello')
const crypto_world = crypto_test_bytes('world')
const crypto_hello_world = crypto_test_bytes('helloworld')
const crypto_hello_space_world = crypto_test_bytes('hello world')
const crypto_fragment_a = []u8{len: 4, init: 0x41}
const zero_block = []u8{len: 100}

fn crypto_test_bytes(text string) []u8 {
	// The reassembler copies input data. Assertions only read these literal views.
	return unsafe { text.str.vbytes(text.len) }
}

fn test_crypto_stream_reassembler_in_order() {
	mut r := new_crypto_stream_reassembler()
	r.add(0, crypto_hello)!
	r.add(5, crypto_world)!
	assert r.data() == crypto_hello_world
	assert r.consumed_len() == 10
}

fn test_crypto_stream_reassembler_data_returns_independent_copy() {
	// data() must return a COPY, not a shared view into r.received -- V's
	// plain array assignment shares backing storage rather than copying it,
	// so a caller mutating what it believes is an independent snapshot must
	// never be able to corrupt the reassembler's own contiguous transcript.
	mut r := new_crypto_stream_reassembler()
	r.add(0, crypto_hello)!

	mut snapshot := r.data()
	snapshot[0] = u8(0x58) // 'X'

	assert r.data() == crypto_hello_world[..5]
}

fn test_crypto_stream_reassembler_out_of_order() {
	mut r := new_crypto_stream_reassembler()
	r.add(5, crypto_world)! // arrives first -> held in pending, gap before it
	assert r.consumed_len() == 0
	r.add(0, crypto_hello)! // closes the gap -> both promoted
	assert r.data() == crypto_hello_world
	assert r.consumed_len() == 10
}

fn test_crypto_stream_reassembler_tolerates_identical_overlap() {
	mut r := new_crypto_stream_reassembler()
	r.add(0, crypto_hello)!
	r.add(0, crypto_hello)! // exact duplicate retransmission
	assert r.data() == crypto_hello
	r.add(3, crypto_hello_space_world[3..])! // overlaps bytes [3,5) with identical "lo", extends past it
	assert r.data() == crypto_hello_space_world
}

fn test_crypto_stream_reassembler_rejects_mismatched_overlap() {
	mut r := new_crypto_stream_reassembler()
	r.add(0, crypto_hello)!
	r.add(3, crypto_test_bytes('XX world')) or {
		assert err.msg().contains('retransmission mismatch')
		return
	}
	assert false, 'expected a mismatched overlap to be rejected'
}

fn test_crypto_stream_reassembler_rejects_mismatch_between_two_pending_fragments() {
	// Both fragments are still out-of-order (the offset-0 gap stays open)
	// when the second is added -- merge_or_add_pending validates overlap
	// against every existing pending fragment immediately, so the mismatch
	// is caught right at the second add call, not deferred to promotion.
	mut r := new_crypto_stream_reassembler()
	second := []u8{len: 4, init: 0x42}
	r.add(10, crypto_fragment_a)! // covers stream bytes [10,14)
	r.add(12, second) or {
		// covers [12,16), disagreeing with the first fragment on the
		// shared [12,14) span ('AA' vs 'BB')
		assert err.msg().contains('retransmission mismatch')
		return
	}
	assert false, 'expected the pending-fragment mismatch to be rejected at merge time'
}

fn test_crypto_stream_reassembler_merges_partially_overlapping_pending_fragments() {
	// RFC 9000 never requires a sender to retransmit CRYPTO data with
	// byte-identical frame boundaries -- a retransmission shifted by even
	// one byte from a previous attempt is ordinary loss-recovery behavior,
	// not an attack, and must not be treated as a brand new distinct
	// fragment every time (that would exhaust
	// max_crypto_stream_pending_fragments on legitimate traffic alone).
	mut r := new_crypto_stream_reassembler()
	count := max_crypto_stream_pending_fragments + 10
	fragment := []u8{len: 100, init: 0x41}
	for i in 0 .. count {
		// fragment i covers [100+i, 200+i) -- heavily overlapping its
		// immediate predecessor, never identical, never fully containing
		// or contained by it.
		r.add(u64(100 + i), fragment)!
	}
	assert r.pending.len == 1 // all merged into one entry, never hit the cap

	assert r.consumed_len() == 0 // gap before offset 100 still open

	r.add(0, zero_block)! // close the gap
	// merged pending range is [100, 200+count-1) -- union of every
	// fragment's span -- plus the 100 bytes explicitly added at offset 0.
	assert r.consumed_len() == u64(200 + count - 1)
	assert r.pending.len == 0
}

fn test_crypto_stream_reassembler_rejects_data_beyond_buffering_limit() {
	mut r := new_crypto_stream_reassembler()
	offset := max_crypto_stream_buffered_bytes - 2
	r.add(offset, zero_block) or {
		assert err.msg().contains('buffering limit')
		return
	}
	assert false, 'expected data past the buffering limit to be rejected'
}

fn test_crypto_stream_reassembler_rejects_extension_past_buffering_limit() {
	mut r := new_crypto_stream_reassembler()
	offset := max_crypto_stream_buffered_bytes - 2
	r.add(offset, zero_block[..2])!
	assert r.pending.len == 1
	r.add(offset, zero_block[..3]) or {
		assert err.msg().contains('buffering limit')
		assert r.pending.len == 1
		assert r.pending[0].offset == offset
		assert r.pending[0].data == zero_block[..2]
		return
	}
	assert false, 'expected data one byte past the buffering limit to be rejected'
}

fn test_crypto_stream_reassembler_rejects_offset_near_u64_max() {
	// offset + u64(data.len) is u64 arithmetic -- an offset this close to
	// u64's own max wraps the sum back down to a small value, which would
	// silently pass an `end > max_crypto_stream_buffered_bytes` check
	// computed from the wrapped result alone (Codex P3,
	// pullrequestreview-4840201604). `add` must reject on `offset` itself
	// before ever computing that sum.
	mut r := new_crypto_stream_reassembler()
	r.add(max_u64, crypto_fragment_a[..1]) or {
		assert err.msg().contains('buffering limit')
		return
	}
	assert false, 'expected an offset near u64 max to be rejected, not wrap around'
}

fn test_crypto_stream_reassembler_ignores_zero_length_add() {
	mut r := new_crypto_stream_reassembler()
	empty := []u8{}
	r.add(0, empty)!
	assert r.consumed_len() == 0
	r.add(5, empty)! // even at a far-future offset, zero bytes is a no-op
	assert r.consumed_len() == 0
}

fn test_crypto_stream_reassembler_rejects_too_many_pending_fragments() {
	mut r := new_crypto_stream_reassembler()
	// Each fragment is 1 byte, at a distinct even offset, none contiguous
	// with r.received (which stays empty throughout) or with each other --
	// none ever gets promoted, so they all sit in r.pending simultaneously.
	fragment := [u8(0x42)]
	limit := max_crypto_stream_pending_fragments
	for i in 0 .. limit {
		r.add(u64(2 + i * 2), fragment)!
	}
	assert r.pending.len == limit
	r.add(u64(2 + limit * 2), [u8(0x43)]) or {
		assert err.msg().contains('too many out-of-order fragments')
		assert r.pending.len == limit
		assert r.pending.all(it.data == fragment)
		return
	}
	assert false, 'expected the first fragment beyond the limit to be rejected'
}

fn test_crypto_stream_reassembler_deduplicates_retransmitted_pending_fragment() {
	// A peer retransmitting the SAME out-of-order CRYPTO fragment while an
	// earlier gap remains open (ordinary loss recovery -- a lost ACK, not
	// malicious behavior) must not count each retransmission as a NEW
	// distinct fragment against the max_crypto_stream_pending_fragments cap,
	// or enough ordinary retransmissions abort an otherwise-healthy
	// handshake. Contrast with
	// test_crypto_stream_reassembler_rejects_too_many_pending_fragments,
	// which uses DISTINCT offsets and must still hit the cap.
	mut r := new_crypto_stream_reassembler()
	retransmission := crypto_test_bytes('retransmitted')
	for _ in 0 .. max_crypto_stream_pending_fragments + 10 {
		r.add(100, retransmission)!
	}
	assert r.consumed_len() == 0 // gap before offset 100 still open

	r.add(0, zero_block)! // close the gap
	received := r.data()[100..]
	assert received == retransmission
}

fn test_crypto_stream_reassembler_three_way_out_of_order() {
	mut r := new_crypto_stream_reassembler()
	message := crypto_test_bytes('Hello, World!')
	r.add(7, message[7..])! // 'Hello'(5) + ', '(2) = offset 7
	r.add(5, message[5..7])!
	assert r.consumed_len() == 0 // still a gap before offset 5

	r.add(0, message[..5])!
	assert r.data() == message
}
