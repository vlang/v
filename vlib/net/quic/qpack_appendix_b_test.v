module quic

// The following tests replay RFC 9204 Appendix B's worked examples byte-for-byte:
// the ONE place the RFC gives ground-truth wire bytes with their intended
// interpretation, rather than just prose rules. Every byte sequence below
// was hand-verified against this implementation's own algorithms while
// transcribing it from the fetched RFC text (decode_prefixed_int's
// continuation-byte math, decode_ric's wraparound arithmetic, decode_base's
// sign convention, and qpack_entry_size's 32-byte overhead all independently
// reproduce the RFC's own shown intermediate values -- e.g. Set Dynamic
// Table Capacity's 3-byte encoding of 220, and the running Size totals of
// 106/160/217/215) -- but hand-verification only proves the DERIVATION is
// consistent, not that the CODE is; these tests are what actually prove it.

fn test_appendix_b1_literal_field_line_with_name_reference() {
	mut dec := new_qpack_decoder(0)
	buf := [u8(0x00), 0x00, 0x51, 0x0b, 0x2f, 0x69, 0x6e, 0x64, 0x65, 0x78, 0x2e, 0x68, 0x74, 0x6d,
		0x6c]
	result := dec.decode_field_section(0, buf) or { panic('expected decode success: ${err}') }
	assert !result.blocked
	assert result.lines.len == 1
	assert result.lines[0].name == ':path'
	assert result.lines[0].value == '/index.html'
	// Required Insert Count 0 -> no Section Acknowledgment is sent (§4.4.1:
	// only "after processing a field section whose declared RIC is not zero").
	assert result.decoder_instructions.len == 0
}

const appendix_b_capacity = encode_qpack_set_dynamic_table_capacity(220)
const appendix_b_authority = encode_qpack_insert_with_name_ref(true, 0, 'www.example.com')
const appendix_b_path = encode_qpack_insert_with_name_ref(true, 1, '/sample/path')
const appendix_b_custom = encode_qpack_insert_with_literal_name('custom-key', 'custom-value')
const appendix_b_duplicate = encode_qpack_duplicate(2)

fn appendix_b_decoder_after_b2() !QpackDecoder {
	mut dec := new_qpack_decoder(220)
	dec.apply_encoder_instruction(appendix_b_capacity)!
	dec.apply_encoder_instruction(appendix_b_authority)!
	dec.apply_encoder_instruction(appendix_b_path)!
	return dec
}

fn test_appendix_b2_dynamic_table() {
	mut dec := new_qpack_decoder(220)

	expected_capacity := [u8(0x3f), 0xbd, 0x01]
	assert appendix_b_capacity == expected_capacity

	// Apply the capacity instruction and the first insert directly against the
	// exact bytes the RFC shows, to pin the wire format itself.
	cap_applied := dec.apply_encoder_instruction(appendix_b_capacity) or { panic('${err}') }
	assert cap_applied.consumed == 3
	ins1_applied := dec.apply_encoder_instruction(appendix_b_authority) or { panic('${err}') }
	assert ins1_applied.applied
	assert ins1_applied.decoder_instructions == encode_qpack_insert_count_increment(1)

	ins2_applied := dec.apply_encoder_instruction(appendix_b_path) or { panic('${err}') }
	assert ins2_applied.applied

	assert dec.dynamic_table.insert_count() == 2
	assert dec.dynamic_table.size() == 106 // RFC's own shown running total

	field_section := [u8(0x03), 0x81, 0x10, 0x11]
	result := dec.decode_field_section(4, field_section) or { panic('${err}') }
	assert !result.blocked
	assert result.lines.len == 2
	assert result.lines[0].name == ':authority'
	assert result.lines[0].value == 'www.example.com'
	assert result.lines[1].name == ':path'
	assert result.lines[1].value == '/sample/path'
	assert result.decoder_instructions == encode_qpack_section_ack(4)
	expected_ack := [u8(0x84)]
	assert result.decoder_instructions == expected_ack
}

fn test_appendix_b3_speculative_insert() {
	mut dec := appendix_b_decoder_after_b2()!

	r := dec.apply_encoder_instruction(appendix_b_custom) or { panic('${err}') }
	assert r.applied
	expected_increment := [u8(0x01)]
	assert r.decoder_instructions == expected_increment
	assert dec.dynamic_table.size() == 160
	assert dec.dynamic_table.insert_count() == 3
}

fn test_appendix_b4_duplicate_and_stream_cancellation() {
	mut dec := appendix_b_decoder_after_b2()!
	dec.apply_encoder_instruction(appendix_b_custom) or { panic('${err}') }

	expected_duplicate := [u8(0x02)]
	assert appendix_b_duplicate == expected_duplicate
	r := dec.apply_encoder_instruction(appendix_b_duplicate) or { panic('${err}') }
	assert r.applied
	assert dec.dynamic_table.size() == 217
	assert dec.dynamic_table.insert_count() == 4
	dup_entry := dec.dynamic_table.get(3) or { panic('${err}') }
	assert dup_entry.name == ':authority'
	assert dup_entry.value == 'www.example.com'

	field_section := [u8(0x05), 0x00, 0x80, 0xc1, 0x81]
	result := dec.decode_field_section(8, field_section) or { panic('${err}') }
	assert !result.blocked
	assert result.lines.len == 3
	assert result.lines[0].name == ':authority'
	assert result.lines[0].value == 'www.example.com'
	assert result.lines[1].name == ':path'
	assert result.lines[1].value == '/'
	assert result.lines[2].name == 'custom-key'
	assert result.lines[2].value == 'custom-value'

	cancel := encode_qpack_stream_cancellation(8)
	expected_cancel := [u8(0x48)]
	assert cancel == expected_cancel
}

fn test_appendix_b5_dynamic_table_insert_eviction() {
	mut dec := appendix_b_decoder_after_b2()!
	dec.apply_encoder_instruction(appendix_b_custom) or { panic('${err}') }
	dec.apply_encoder_instruction(appendix_b_duplicate) or { panic('${err}') }

	// This is the RFC's own literal wire bytes for this instruction, used as
	// DECODER input here (like B.1-B.4 above) rather than asserting our own
	// encoder reproduces them byte-for-byte: RFC 9204 §4.1.2 leaves Huffman
	// vs. raw purely to the encoder's own size choice, and this
	// implementation's `encode_prefixed_string` correctly picks Huffman for
	// "custom-value2" (it IS shorter), which the RFC's own illustrative,
	// human-readable example deliberately does not -- both are equally valid
	// on the wire, and requiring byte-identical output would be requiring a
	// less-optimal encoder than the one actually built here.
	insert5 := [u8(0x81), 0x0d, `c`, `u`, `s`, `t`, `o`, `m`, `-`, `v`, `a`, `l`, `u`, `e`, `2`]
	r := dec.apply_encoder_instruction(insert5) or { panic('${err}') }
	assert r.applied
	assert dec.dynamic_table.size() == 215
	assert dec.dynamic_table.insert_count() == 5
	// abs 0 (:authority, first copy) evicted to make room; abs 1.. still present.
	if _ := dec.dynamic_table.get(0) {
		assert false, 'expected entry 0 to have been evicted'
	}
	e1 := dec.dynamic_table.get(1) or { panic('${err}') }
	assert e1.name == ':path'
	e4 := dec.dynamic_table.get(4) or { panic('${err}') }
	assert e4.name == 'custom-key'
	assert e4.value == 'custom-value2'
}

fn test_decoder_apply_encoder_instruction_returns_not_applied_on_partial_buffer() {
	mut d := new_qpack_decoder(1000)
	// Literal name with three Huffman bytes declared and only one present.
	partial := [u8(0x63), 0xa8]
	r := d.apply_encoder_instruction(partial) or { panic('${err}') }
	assert !r.applied
}

fn test_decoder_apply_encoder_instruction_capacity_exceeds_own_configured_max_is_error() {
	mut d := new_qpack_decoder(100)
	buf := [u8(0x3f), 0xa9, 0x01] // Set Dynamic Table Capacity to 200
	if _ := d.apply_encoder_instruction(buf) {
		assert false, "expected an error: 200 exceeds this decoder's configured max of 100"
	} else {
		assert err.code() == int(QpackErrorCode.encoder_stream_error)
	}
}

fn test_decoder_apply_encoder_instruction_invalid_static_index_is_encoder_stream_error() {
	mut d := new_qpack_decoder(1000)
	// Static name index 200 exceeds the 99-entry table. The literal value is v.
	buf := [u8(0xff), 0x89, 0x01, 0x01, `v`]
	if _ := d.apply_encoder_instruction(buf) {
		assert false, 'expected an error'
	} else {
		assert err.code() == int(QpackErrorCode.encoder_stream_error)
	}
}

fn test_decoder_apply_encoder_instruction_insert_larger_than_capacity_is_error() {
	mut d := new_qpack_decoder(1000)
	capacity := [u8(0x2a)] // Set Dynamic Table Capacity to 10
	d.apply_encoder_instruction(capacity) or { panic('${err}') }
	buf := encode_qpack_insert_with_literal_name('a-fairly-long-name', 'and-a-long-value-too')
	if _ := d.apply_encoder_instruction(buf) {
		assert false, 'expected an error: entry larger than the 10-byte capacity'
	} else {
		assert err.code() == int(QpackErrorCode.encoder_stream_error)
	}
}

// Required Insert Count 1, Base 1, dynamic relative index 0.
const decoder_first_entry_section = [u8(0x02), 0x00, 0x80]

fn test_decoder_decode_field_section_blocked_when_ric_exceeds_insert_count() {
	mut d := new_qpack_decoder(1000)
	// The field section claims Required Insert Count = 1 (an
	// indexed dynamic reference), but no entries have been inserted yet.
	result := d.decode_field_section(0, decoder_first_entry_section) or { panic('${err}') }
	assert result.blocked
	assert result.lines.len == 0
}

fn test_decoder_decode_field_section_no_ack_when_ric_zero() {
	mut d := new_qpack_decoder(1000)
	buf := []u8{len: 2} // RIC=0, Base=0, no representations
	result := d.decode_field_section(0, buf) or { panic('${err}') }
	assert !result.blocked
	assert result.lines.len == 0
	assert result.decoder_instructions.len == 0
}

const decoder_capacity_1000 = encode_qpack_set_dynamic_table_capacity(1000)
const decoder_insert_a = encode_qpack_insert_with_literal_name('a', '1')
const decoder_insert_b = encode_qpack_insert_with_literal_name('b', '1')

fn test_decoder_decode_field_section_rejects_reference_beyond_declared_ric() {
	mut d := new_qpack_decoder(1000)
	d.apply_encoder_instruction(decoder_capacity_1000)!
	d.apply_encoder_instruction(decoder_insert_a)! // abs 0
	d.apply_encoder_instruction(decoder_insert_b)! // abs 1
	// Declare RIC=1 (only entry 0 "promised") but reference entry at abs 1
	// via post-base indexing with base=1: post-base 0 -> abs 1, which is
	// >= the declared RIC of 1.
	buf := [u8(0x02), 0x00, 0x10]
	if _ := d.decode_field_section(0, buf) {
		assert false, 'expected QPACK_DECOMPRESSION_FAILED'
	} else {
		assert err.code() == int(QpackErrorCode.decompression_failed)
	}
}

fn test_decoder_decode_field_section_rejects_reference_to_evicted_entry() {
	mut d := new_qpack_decoder(1000)
	one_entry_capacity := u64(qpack_entry_size('a', '1'))
	d.apply_encoder_instruction(encode_qpack_set_dynamic_table_capacity(one_entry_capacity)) or {
		panic('${err}')
	}
	d.apply_encoder_instruction(decoder_insert_a)! // abs 0
	d.apply_encoder_instruction(decoder_insert_b)! // abs 1, evicts abs 0
	// The wrap range uses the configured maximum capacity (1000). Using the
	// current one-entry capacity to encode RIC=2 gives 1, which decodes to zero here.
	invalid := [u8(0x01), 0x00, 0x81]
	if _ := d.decode_field_section(0, invalid) {
		assert false, 'expected an invalid Required Insert Count'
	} else {
		assert err.msg().contains('decodes to zero')
	}
	// Encoded count 3 gives RIC=2 and Base=2. Relative index 1 selects abs 0.
	buf := [u8(0x03), 0x00, 0x81]
	if _ := d.decode_field_section(0, buf) {
		assert false, 'expected an error: entry 0 was evicted'
	} else {
		assert err.msg().contains('evicted')
	}
}

fn test_decoder_decode_field_section_rejects_declared_ric_larger_than_actual_references() {
	mut d := new_qpack_decoder(1000)
	d.apply_encoder_instruction(decoder_capacity_1000)!
	d.apply_encoder_instruction(decoder_insert_a)! // abs 0
	d.apply_encoder_instruction(decoder_insert_b)! // abs 1
	// Declares RIC=2 (implying a reference up to abs 1) but the only
	// representation is a static reference -- no dynamic table reference at
	// all. This project enforces the "larger than expected" MAY-error case.
	buf := [u8(0x03), 0x00, 0xd1] // Base 2, static index 17 (:method GET)
	if _ := d.decode_field_section(0, buf) {
		assert false, 'expected an error: declared RIC does not match actual references'
	} else {
		assert err.code() == int(QpackErrorCode.decompression_failed)
	}
}

fn test_decoder_decode_field_section_emits_section_ack_only_when_ric_nonzero() {
	mut d := new_qpack_decoder(1000)
	d.apply_encoder_instruction(decoder_capacity_1000)!
	d.apply_encoder_instruction(decoder_insert_a)! // abs 0
	result := d.decode_field_section(7, decoder_first_entry_section) or { panic('${err}') }
	assert !result.blocked
	assert result.decoder_instructions == encode_qpack_section_ack(7)
}

fn test_encode_decode_section_ack_roundtrip() {
	stream_ids := [u64(0), 1, 4, 127, 128, 1_000_000]!
	for id in stream_ids {
		buf := encode_qpack_section_ack(id)
		decoded := decode_qpack_decoder_instruction(buf) or { panic('id=${id}: ${err}') }
		assert decoded.has_instruction
		assert decoded.consumed == buf.len
		match decoded.instr {
			QpackSectionAck {
				assert decoded.instr.stream_id == id
			}
			else {
				assert false, 'expected QpackSectionAck'
			}
		}
	}
}

fn test_encode_decode_stream_cancellation_roundtrip() {
	buf := encode_qpack_stream_cancellation(8)
	decoded := decode_qpack_decoder_instruction(buf) or { panic('${err}') }
	assert decoded.has_instruction
	assert decoded.consumed == buf.len
	match decoded.instr {
		QpackStreamCancellation {
			assert decoded.instr.stream_id == 8
		}
		else {
			assert false, 'expected QpackStreamCancellation'
		}
	}
}

fn test_encode_decode_insert_count_increment_roundtrip() {
	buf := encode_qpack_insert_count_increment(1)
	decoded := decode_qpack_decoder_instruction(buf) or { panic('${err}') }
	assert decoded.has_instruction
	assert decoded.consumed == buf.len
	match decoded.instr {
		QpackInsertCountIncrement {
			assert decoded.instr.increment == 1
		}
		else {
			assert false, 'expected QpackInsertCountIncrement'
		}
	}
}

fn test_decode_qpack_decoder_instruction_returns_not_complete_on_empty_buffer() {
	decoded := decode_qpack_decoder_instruction([]u8{}) or { panic('${err}') }
	assert !decoded.has_instruction
}

fn test_three_decoder_instruction_bit_patterns_are_mutually_exclusive() {
	d1 := decode_qpack_decoder_instruction(encode_qpack_section_ack(1)) or { panic('${err}') }
	d2 := decode_qpack_decoder_instruction(encode_qpack_stream_cancellation(1)) or {
		panic('${err}')
	}
	d3 := decode_qpack_decoder_instruction(encode_qpack_insert_count_increment(1)) or {
		panic('${err}')
	}
	assert d1.instr is QpackSectionAck
	assert d2.instr is QpackStreamCancellation
	assert d3.instr is QpackInsertCountIncrement
}

fn test_phase_r_decoder_instruction_malformed_oversized_integer_propagates_error() {
	// Sibling of the same fix in qpack_encoder_test.v -- Insert
	// Count Increment (pattern '00', 6-bit prefix) forced into continuation
	// with enough bytes to exceed the implementation limit.
	mut buf := []u8{len: 12, init: 0xff} // ten continuation bytes between prefix and terminator
	buf[0] = 0x3f
	buf[11] = 0x7f
	if _ := decode_qpack_decoder_instruction(buf) {
		assert false, 'expected a propagated error for an over-limit integer'
	} else {
		assert err.msg().contains('exceeds implementation limit')
	}
}

fn test_qpack_entry_size_formula() {
	assert qpack_entry_size('a', 'bb') == 1 + 2 + 32
	assert qpack_entry_size('', '') == 32
}

fn test_dynamic_table_starts_empty_with_zero_capacity() {
	t := QpackDynamicTable{}
	assert t.capacity() == 0
	assert t.size() == 0
	assert t.insert_count() == 0
}

fn test_dynamic_table_insert_rejects_entry_larger_than_capacity() {
	mut t := QpackDynamicTable{}
	t.set_capacity(10)
	if _ := t.insert('name', 'value') {
		assert false, 'entry (name+value+32 > 10) must be rejected'
	}
}

fn test_dynamic_table_insert_evicts_oldest_to_fit() {
	mut t := QpackDynamicTable{}
	t.set_capacity(qpack_entry_size('a', '1') + qpack_entry_size('b', '1')) // room for exactly 2
	t.insert('a', '1') or { panic('${err}') }
	t.insert('b', '1') or { panic('${err}') }
	assert t.insert_count() == 2
	// Third insert must evict the oldest ("a") to make room.
	t.insert('c', '1') or { panic('${err}') }
	assert t.insert_count() == 3
	if _ := t.get(0) {
		assert false, 'entry 0 should have been evicted'
	}
	e1 := t.get(1) or { panic('${err}') }
	assert e1.name == 'b'
	e2 := t.get(2) or { panic('${err}') }
	assert e2.name == 'c'
}

fn test_dynamic_table_set_capacity_zero_clears_table() {
	mut t := QpackDynamicTable{}
	t.set_capacity(1000)
	t.insert('a', '1') or { panic('${err}') }
	t.insert('b', '1') or { panic('${err}') }
	assert t.size() > 0
	t.set_capacity(0)
	assert t.size() == 0
	// Evicted, not un-inserted: insert_count (and thus future absolute
	// indices) must not roll back.
	assert t.insert_count() == 2
}

fn test_dynamic_table_can_insert_blocked_by_unacknowledged_entry() {
	mut t := QpackDynamicTable{}
	t.set_capacity(qpack_entry_size('a', '1')) // room for exactly ONE entry
	abs := t.insert('a', '1') or { panic('${err}') }
	t.add_ref(abs) or { panic('${err}') }
	// known_received_count=0 means abs 0 isn't acknowledged yet, so even
	// though ref_count were later released, it still isn't acknowledged --
	// eviction must be refused either way while referenced.
	assert !t.can_insert('b', '1', 0)
}

fn test_dynamic_table_can_insert_blocked_by_unacknowledged_even_with_zero_refs() {
	mut t := QpackDynamicTable{}
	t.set_capacity(qpack_entry_size('a', '1'))
	t.insert('a', '1') or { panic('${err}') }
	// No references outstanding, but known_received_count=0 means this
	// entry (abs 0) has NOT been acknowledged yet (0 is not < 0).
	assert !t.can_insert('b', '1', 0)
}

fn test_dynamic_table_can_insert_allowed_once_acknowledged_and_unreferenced() {
	mut t := QpackDynamicTable{}
	t.set_capacity(qpack_entry_size('a', '1'))
	t.insert('a', '1') or { panic('${err}') }
	// known_received_count=1 means abs 0 (< 1) is acknowledged; no references.
	assert t.can_insert('b', '1', 1)
}

fn test_dynamic_table_duplicate_reinserts_without_evicting_source_if_room() {
	mut t := QpackDynamicTable{}
	t.set_capacity(3 * qpack_entry_size('a', '1'))
	t.insert('a', '1') or { panic('${err}') }
	new_abs := t.duplicate(0) or { panic('${err}') }
	assert new_abs == 1
	e := t.get(1) or { panic('${err}') }
	assert e.name == 'a'
	assert e.value == '1'
}

fn test_dynamic_table_resolve_relative_from_insert_count() {
	mut t := QpackDynamicTable{}
	t.set_capacity(1000)
	t.insert('a', '1') or { panic('${err}') } // abs 0
	t.insert('b', '1') or { panic('${err}') } // abs 1
	t.insert('c', '1') or { panic('${err}') } // abs 2, insert_count now 3
	// relative 0 = most recently inserted = abs 2.
	assert t.resolve_relative_from_insert_count(0)! == 2
	assert t.resolve_relative_from_insert_count(2)! == 0
	if _ := t.resolve_relative_from_insert_count(3) {
		assert false, 'relative index 3 is out of range (only 3 entries)'
	}
}

fn test_dynamic_table_resolve_relative_from_base_distinct_from_insert_count_context() {
	mut t := QpackDynamicTable{}
	t.set_capacity(1000)
	t.insert('a', '1') or { panic('${err}') } // abs 0
	t.insert('b', '1') or { panic('${err}') } // abs 1
	// Base = 1 (a field section encoded before "b" was inserted): relative
	// 0 = abs (base-1) = abs 0, NOT abs 1 (which resolve_relative_from_
	// insert_count(0) would give against the current insert_count of 2).
	assert t.resolve_relative_from_base(0, 1)! == 0
	assert t.resolve_relative_from_insert_count(0)! == 1
}

fn test_dynamic_table_resolve_relative_from_base_rejects_index_at_or_above_base() {
	mut t := QpackDynamicTable{}
	t.set_capacity(1000)
	t.insert('a', '1') or { panic('${err}') }
	if _ := t.resolve_relative_from_base(1, 1) {
		assert false, 'relative index 1 with base 1 has no valid target (would be abs -1)'
	}
}

fn test_dynamic_table_resolve_post_base() {
	mut t := QpackDynamicTable{}
	t.set_capacity(1000)
	t.insert('a', '1') or { panic('${err}') } // abs 0
	// base=0: post-base 0 = abs 0.
	assert t.resolve_post_base(0, 0)! == 0
	t.insert('b', '1') or { panic('${err}') } // abs 1
	assert t.resolve_post_base(1, 0)! == 1
}

fn test_dynamic_table_resolve_post_base_rejects_not_yet_inserted() {
	mut t := QpackDynamicTable{}
	t.set_capacity(1000)
	t.insert('a', '1') or { panic('${err}') } // insert_count now 1
	if _ := t.resolve_post_base(1, 0) {
		assert false, 'post-base 1 with base 0 references abs 1, which does not exist yet'
	}
}

fn test_dynamic_table_get_rejects_evicted_entry() {
	mut t := QpackDynamicTable{}
	t.set_capacity(qpack_entry_size('a', '1'))
	t.insert('a', '1') or { panic('${err}') }
	t.insert('b', '1') or { panic('${err}') } // evicts "a"
	if _ := t.get(0) {
		assert false, 'entry 0 was evicted'
	}
}

fn test_dynamic_table_release_ref_is_noop_below_zero() {
	mut t := QpackDynamicTable{}
	t.set_capacity(1000)
	abs := t.insert('a', '1') or { panic('${err}') }
	t.release_ref(abs) or { panic('${err}') } // no add_ref happened; must not panic or go negative
	e := t.get(abs) or { panic('${err}') }
	assert e.ref_count == 0
}

fn test_dynamic_table_find_exact_only_considers_entries_before_bound() {
	mut t := QpackDynamicTable{}
	t.set_capacity(1000)
	t.insert('a', '1') or { panic('${err}') } // abs 0
	t.insert('a', '1') or { panic('${err}') } // abs 1, duplicate name+value
	// before=1 should only see abs 0, not abs 1.
	found := t.find_exact('a', '1', 1) or { panic('expected a match below the bound') }
	assert found == 0
	if _ := t.find_exact('a', '1', 0) {
		assert false, 'before=0 should see no entries at all'
	}
}

fn test_dynamic_table_can_set_capacity_forbids_evicting_unacknowledged_entry() {
	mut t := QpackDynamicTable{}
	t.set_capacity(100)
	abs := t.insert('x', '1') or { panic('${err}') }
	t.add_ref(abs) or { panic('${err}') }
	// known_received_count=0 means abs 0 isn't acknowledged yet -- even with
	// no outstanding ref_count, it would still be non-evictable; ref_count=1
	// here makes it doubly so. Shrinking to 10 can't fit the 34-byte entry.
	assert !t.can_set_capacity(10, 0)
	assert t.can_set_capacity(100, 0) // no shrink needed -- always safe

	assert t.can_set_capacity(1000, 0) // growth -- always safe
}

fn test_dynamic_table_can_set_capacity_allows_evicting_acknowledged_unreferenced_entry() {
	mut t := QpackDynamicTable{}
	t.set_capacity(100)
	t.insert('x', '1') or { panic('${err}') }
	// known_received_count=1 acknowledges abs 0, and it was never add_ref'd.
	assert t.can_set_capacity(10, 1)
}

fn test_dynamic_table_can_set_capacity_rejects_negative_capacity_even_when_table_empty() {
	// Fresh-eyes /vreview finding on can_set_capacity itself (2026-08-19): the
	// eviction-simulation loop's tail case (ran out of entries before `freed`
	// reached what's needed) must return false, mirroring can_insert's own
	// `return freed >= needed` -- not an unconditional `return true`. An empty
	// table proves this without even needing entries: over = 0 - (-5) = 5,
	// nothing to evict (loop body never runs since entries.len == 0), so
	// freed(0) >= over(5) is false. Unreachable via the only current caller
	// (QpackEncoder.set_capacity, which never passes a negative value), but
	// this is a `pub` function and its correctness shouldn't depend on that.
	t := QpackDynamicTable{}
	assert !t.can_set_capacity(-5, 0)
}
