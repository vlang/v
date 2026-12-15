module quic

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
