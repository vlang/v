module quic

const empty_prefixed_input = []u8{}

fn test_decode_prefixed_int_single_byte() {
	buf := [u8(0x05)]
	value, consumed := decode_prefixed_int(buf, 5) or { panic('${err}') }
	assert value == 5
	assert consumed == 1
}

fn test_decode_prefixed_int_max_prefix_no_continuation_needed() {
	// prefix_bits=5, max_prefix=31 -- a value of exactly 30 fits without continuation.
	buf := [u8(30)]
	value, consumed := decode_prefixed_int(buf, 5) or { panic('${err}') }
	assert value == 30
	assert consumed == 1
}

fn test_decode_prefixed_int_with_continuation() {
	// RFC 9204 Appendix B.2's own Set Dynamic Table Capacity=220 example.
	buf := [u8(0x1f), 0xbd, 0x01]
	value, consumed := decode_prefixed_int(buf, 5) or { panic('${err}') }
	assert value == 220
	assert consumed == 3
}

fn test_encode_decode_prefixed_int_roundtrip_various_widths_and_values() {
	values := [u64(0), 1, 30, 31, 32, 100, 1000, 1_000_000, qpack_max_prefixed_int]!
	widths := [2, 3, 4, 5, 6, 7, 8]!
	mut out := []u8{cap: 10} // One prefix byte and up to nine continuation bytes.
	for w in widths {
		for v in values {
			out.clear()
			encode_prefixed_int(mut out, v, w, 0)
			decoded, consumed := decode_prefixed_int(out, w) or {
				panic('prefix_bits=${w} value=${v}: ${err}')
			}
			assert decoded == v
			assert consumed == out.len
		}
	}
}

fn test_encode_prefixed_int_preserves_high_bits() {
	mut out := []u8{}
	encode_prefixed_int(mut out, 5, 6, 0x80) // simulate T=1 pattern bit above a 6-bit prefix
	assert out == [u8(0x85)]
}

fn test_decode_prefixed_int_rejects_value_beyond_implementation_limit() {
	// A pathologically long continuation sequence that would decode past
	// qpack_max_prefixed_int (2^62-1) must be rejected, not wrapped.
	mut buf := []u8{len: 12, init: 0xff} // ten continuation bytes between prefix and terminator
	buf[0] = 0x1f
	buf[11] = 0x7f
	if _, _ := decode_prefixed_int(buf, 5) {
		assert false, 'expected an error for an over-limit integer'
	}
}

fn test_decode_prefixed_int_truncated_continuation_is_error() {
	buf := [u8(0x1f), 0xff]
	if _, _ := decode_prefixed_int(buf, 5) {
		assert false, 'expected truncated-continuation error'
	}
}

fn test_decode_prefixed_int_empty_buffer_is_error() {
	if _, _ := decode_prefixed_int(empty_prefixed_input, 5) {
		assert false, 'expected empty-buffer error'
	}
}

fn test_encode_decode_prefixed_string_roundtrip_raw_and_huffman() {
	// A short, punctuation-heavy string that Huffman-codes LONGER than raw
	// (forcing the raw path) and a plain-lowercase string Huffman codes well.
	strs := ['', 'a', 'www.example.com', '!!!===+++', 'the quick brown fox']!
	mut out := []u8{cap: 1 + strs[strs.len - 1].len}
	for s in strs {
		out.clear()
		encode_prefixed_string(mut out, s, 7, 0)
		decoded, _, consumed := decode_prefixed_string(out, 7) or { panic('"${s}": ${err}') }
		assert decoded == s
		assert consumed == out.len
	}
}

fn test_decode_prefixed_string_huffman_flag_set_correctly() {
	mut out := []u8{cap: 11}
	// Lowercase ASCII Huffman-codes shorter than raw for any string of
	// reasonable length -- assert the H bit reflects that choice.
	encode_prefixed_string(mut out, 'aaaaaaaaaa', 7, 0)
	_, huffman, _ := decode_prefixed_string(out, 7) or { panic('${err}') }
	assert huffman
	assert out.len < 11 // shorter than the 1 (length byte) + 10 (raw) it would take unencoded
}

fn test_decode_prefixed_string_rejects_oversized_declared_length() {
	mut out := []u8{cap: 4}
	encode_prefixed_int(mut out, u64(qpack_max_string_literal_len) + 1, 7, 0)
	if _, _, _ := decode_prefixed_string(out, 7) {
		assert false, 'expected an implementation-limit error'
	}
}

fn test_decode_prefixed_string_rejects_length_exceeding_buffer() {
	mut out := []u8{cap: 1}
	encode_prefixed_int(mut out, 100, 7, 0) // claims 100 bytes follow
	if _, _, _ := decode_prefixed_string(out, 7) {
		assert false, 'expected a truncated-buffer error'
	}
}

fn test_decode_prefixed_string_empty_buffer_is_error() {
	if _, _, _ := decode_prefixed_string(empty_prefixed_input, 7) {
		assert false, 'expected empty-buffer error'
	}
}

fn test_qpack_static_table_has_exactly_99_entries() {
	assert qpack_static_table.len == 99
}

fn test_qpack_static_table_indexed_from_zero_not_one() {
	// Explicit RFC 9204 §3.1 callout: unlike HPACK, index 0 is meaningful.
	e := qpack_static_lookup(0) or { panic('${err}') }
	assert e.name == ':authority'
	assert e.value == ''
}

fn test_qpack_static_table_last_entry() {
	e := qpack_static_lookup(98) or { panic('${err}') }
	assert e.name == 'x-frame-options'
	assert e.value == 'sameorigin'
}

fn test_qpack_static_lookup_rejects_out_of_range() {
	if _ := qpack_static_lookup(99) {
		assert false, 'expected an error for index 99'
	}
	if _ := qpack_static_lookup(-1) {
		assert false, 'expected an error for a negative index'
	}
}

fn test_qpack_static_find_exact_match() {
	idx := qpack_static_find(':method', 'GET') or { panic('expected a match') }
	assert idx == 17
}

fn test_qpack_static_find_no_match_for_wrong_value() {
	if _ := qpack_static_find(':method', 'TRACE') {
		assert false, 'TRACE is not in the static table'
	}
}

fn test_qpack_static_find_name_returns_first_occurrence() {
	// ":method" appears at indices 15-21 (CONNECT..PUT); find_name must
	// return the first one, not just any match.
	idx := qpack_static_find_name(':method') or { panic('expected a match') }
	assert idx == 15
}

fn test_qpack_static_find_name_no_match() {
	if _ := qpack_static_find_name('x-not-a-real-header') {
		assert false, 'expected no match'
	}
}

fn test_encode_decode_ric_roundtrip() {
	// The modular encoding only disambiguates losslessly for a RIC that is
	// "recent" relative to total_inserts -- which matches real usage, since
	// a Required Insert Count can only ever reference entries the dynamic
	// table hasn't evicted yet, and a table with capacity 220 (max_entries
	// 6, per RFC 9204 §4.5.1.1's own formula) never holds an entry from
	// hundreds of insertions ago. Testing v far below total_inserts (e.g.
	// v=1 when total_inserts=1000) would assert something no conformant
	// encoder would ever actually produce, not a real round-trip case.
	max_table_capacity := u64(220) // matches Appendix B.2's example, max_entries=6
	totals := [u64(0), 2, 4, 6, 50, 1000]!
	mut candidates := []u64{cap: 3}
	for total_inserts in totals {
		candidates.clear()
		candidates << u64(0)
		candidates << total_inserts
		if total_inserts >= 1 {
			candidates << total_inserts - 1
		}
		for v in candidates {
			enc := encode_ric(v, max_table_capacity) or { panic('v=${v}: ${err}') }
			dec := decode_ric(enc, total_inserts, max_table_capacity) or {
				panic('v=${v} total_inserts=${total_inserts}: ${err}')
			}
			assert dec == v
		}
	}
}

fn test_decode_ric_zero_stays_zero() {
	assert decode_ric(0, 100, 220)! == 0
}

fn test_decode_ric_rejects_encoded_value_above_full_range() {
	// max_entries = floor(32/32) = 1, full_range = 2. Encoded value 3 is
	// impossible for any conformant encoder to have produced.
	if _ := decode_ric(3, 0, 32) {
		assert false, 'expected an out-of-range error'
	}
}

fn test_decode_ric_rejects_zero_max_table_capacity_with_nonzero_encoded_value() {
	if _ := decode_ric(1, 0, 0) {
		assert false, 'max_table_capacity=0 means dynamic table is unusable; any nonzero RIC is invalid'
	}
}

fn test_phase_r_encode_ric_rejects_capacity_too_small_instead_of_dividing_by_zero() {
	// Luna P2: encode_ric used to divide by zero when qpack_max_entries(max_
	// table_capacity) == 0, i.e. max_table_capacity < 32 (not <64 as
	// originally cited -- qpack_max_entries divides by 32, so full_range=
	// 2*max_entries only reaches 0 below 32). decode_ric's own sibling
	// guard, exercised by
	// test_decode_ric_rejects_zero_max_table_capacity_with_nonzero_encoded_value
	// just above, already covered this exact case for the decode direction;
	// encode_ric never got the equivalent guard, crashing the whole process
	// on `% full_range` instead of returning a graceful error.
	if _ := encode_ric(1, 10) {
		assert false, 'max_table_capacity=10 cannot hold any entry (< 32 bytes); a nonzero RIC must be rejected, not silently miscomputed'
	}
	// req_insert_count=0 is unaffected -- it short-circuits before full_range
	// is ever computed, same as decode_ric's own zero fast path.
	assert encode_ric(0, 10)! == 0
}

fn test_decode_base_sign_zero() {
	assert decode_base(false, 5, 10)! == 15
}

fn test_decode_base_sign_one() {
	// RFC 9204 §4.5.1.2's own worked example: RIC=9, Sign=1, DeltaBase=2 -> Base=6.
	assert decode_base(true, 2, 9)! == 6
}

fn test_decode_base_rejects_negative_result() {
	if _ := decode_base(true, 5, 5) {
		assert false, 'Sign=1 with DeltaBase >= RIC must be rejected (would make Base negative)'
	}
	if _ := decode_base(true, 6, 5) {
		assert false, 'DeltaBase > RIC must also be rejected'
	}
}

fn test_encode_decode_base_roundtrip() {
	cases := [[u64(10), 15]!, [u64(9), 6]!, [u64(5), 5]!, [u64(0), 0]!]!
	for c in cases {
		req_insert_count, base := c[0], c[1]
		sign, delta := encode_base(base, req_insert_count)
		decoded := decode_base(sign, delta, req_insert_count) or { panic('${err}') }
		assert decoded == base
	}
}

fn test_decode_qpack_field_line_indexed_static() {
	// Static index 17, :method GET.
	buf := [u8(0xd1)]
	t := QpackDynamicTable{}
	result := decode_qpack_field_line(buf, 0, &t) or { panic('${err}') }
	assert result.line.name == ':method'
	assert result.line.value == 'GET'
	assert result.referenced_index == none
	assert result.consumed == buf.len
}

fn test_decode_qpack_field_line_indexed_dynamic_relative() {
	mut t := QpackDynamicTable{}
	t.set_capacity(1000)
	t.insert('x-custom', 'v1') or { panic('${err}') } // abs 0
	base := u64(1)
	// Relative index 0, base 1.
	buf := [u8(0x80)]
	result := decode_qpack_field_line(buf, base, &t) or { panic('${err}') }
	assert result.line.name == 'x-custom'
	assert result.line.value == 'v1'
	assert result.referenced_index? == u64(0)
}

fn test_decode_qpack_field_line_indexed_post_base() {
	mut t := QpackDynamicTable{}
	t.set_capacity(1000)
	t.insert('x-custom', 'v1') or { panic('${err}') } // abs 0, inserted AFTER base was fixed
	base := u64(0)
	// Post-base index 0.
	buf := [u8(0x10)]
	result := decode_qpack_field_line(buf, base, &t) or { panic('${err}') }
	assert result.line.name == 'x-custom'
	assert result.referenced_index? == u64(0)
}

fn test_decode_qpack_field_line_literal_with_static_name_ref() {
	// Static name 0 (:authority), Huffman-encoded example.org.
	buf := [u8(0x50), 0x88, 0x2f, 0x91, 0xd3, 0x5d, 0x05, 0x5c, 0xf6, 0x4d]
	t := QpackDynamicTable{}
	result := decode_qpack_field_line(buf, 0, &t) or { panic('${err}') }
	assert result.line.name == ':authority'
	assert result.line.value == 'example.org'
	assert result.referenced_index == none
	assert !result.line.never_index
}

fn test_decode_qpack_field_line_literal_with_dynamic_name_ref_never_indexed() {
	mut t := QpackDynamicTable{}
	t.set_capacity(1000)
	t.insert('cookie', 'stale') or { panic('${err}') } // abs 0
	// Never indexed, relative name 0, Huffman-encoded fresh.
	buf := [u8(0x60), 0x84, 0x96, 0xc2, 0xa2, 0x7f]
	result := decode_qpack_field_line(buf, 1, &t) or { panic('${err}') }
	assert result.line.name == 'cookie'
	assert result.line.value == 'fresh'
	assert result.line.never_index
	assert result.referenced_index? == u64(0)
}

fn test_decode_qpack_field_line_literal_with_post_base_name_ref() {
	mut t := QpackDynamicTable{}
	t.set_capacity(1000)
	t.insert('x-new', 'placeholder') or { panic('${err}') } // abs 0, inserted after base
	// Post-base name 0, Huffman-encoded actual-value.
	buf := [u8(0x00), 0x89, 0x19, 0x13, 0x68, 0xe8, 0x5b, 0xb8, 0xe8, 0xb4, 0xbf]
	assert encode_literal_with_post_base_name_ref(false, 0, 'actual-value') == buf
	result := decode_qpack_field_line(buf, 0, &t) or { panic('${err}') }
	assert result.line.name == 'x-new'
	assert result.line.value == 'actual-value'
}

fn test_decode_qpack_field_line_literal_with_literal_name() {
	// Huffman-encoded x-totally-custom and value.
	buf := [u8(0x2f), 0x05, 0xf2, 0xb2, 0x4e, 0x91, 0xd1, 0x47, 0xa5, 0x89, 0x6a, 0x12, 0x7a, 0x7f,
		0x84, 0xee, 0x3a, 0x2d, 0x2f]
	t := QpackDynamicTable{}
	result := decode_qpack_field_line(buf, 0, &t) or { panic('${err}') }
	assert result.line.name == 'x-totally-custom'
	assert result.line.value == 'value'
	assert result.referenced_index == none
}

fn test_decode_qpack_field_line_literal_with_literal_name_never_indexed_bit() {
	// Never indexed, Huffman-encoded authorization and secret.
	buf := [u8(0x3f), 0x02, 0x1d, 0xa9, 0x9c, 0xf6, 0x1b, 0xd8, 0xd2, 0x63, 0xd5, 0x84, 0x41, 0x49,
		0x61, 0x53]
	t := QpackDynamicTable{}
	result := decode_qpack_field_line(buf, 0, &t) or { panic('${err}') }
	assert result.line.never_index
}

fn test_decode_qpack_field_line_invalid_static_index_is_error() {
	// Static index 200 exceeds the 99-entry table.
	buf := [u8(0xff), 0x89, 0x01]
	t := QpackDynamicTable{}
	if _ := decode_qpack_field_line(buf, 0, &t) {
		assert false, 'expected an out-of-range static index error'
	}
}

fn test_decode_qpack_field_line_empty_buffer_is_error() {
	t := QpackDynamicTable{}
	if _ := decode_qpack_field_line([]u8{}, 0, &t) {
		assert false, 'expected a truncated-buffer error'
	}
}

fn test_decode_field_section_prefix_zero_ric_zero_base() {
	buf := []u8{len: 2}
	prefix, consumed := decode_field_section_prefix(buf, 0, 0) or { panic('${err}') }
	assert prefix.required_insert_count == 0
	assert prefix.base == 0
	assert consumed == 2
}

fn test_encode_decode_field_section_prefix_roundtrip() {
	max_table_capacity := u64(220)
	total_inserts := u64(4)
	req_insert_count := u64(4)
	base := u64(4)
	encoded := encode_field_section_prefix(req_insert_count, base, max_table_capacity) or {
		panic('${err}')
	}
	prefix, consumed := decode_field_section_prefix(encoded, total_inserts, max_table_capacity) or {
		panic('${err}')
	}
	assert prefix.required_insert_count == req_insert_count
	assert prefix.base == base
	assert consumed == encoded.len
}
