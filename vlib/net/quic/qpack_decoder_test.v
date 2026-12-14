module quic

fn test_decoder_apply_encoder_instruction_returns_not_applied_on_partial_buffer() {
	mut d := new_qpack_decoder(1000)
	// Literal name with three Huffman bytes declared and only one present.
	partial := [u8(0x63), 0xa8]!
	r := d.apply_encoder_instruction(partial[..]) or { panic('${err}') }
	assert !r.applied
}

fn test_decoder_apply_encoder_instruction_capacity_exceeds_own_configured_max_is_error() {
	mut d := new_qpack_decoder(100)
	buf := [u8(0x3f), 0xa9, 0x01]! // Set Dynamic Table Capacity to 200
	if _ := d.apply_encoder_instruction(buf[..]) {
		assert false, "expected an error: 200 exceeds this decoder's configured max of 100"
	} else {
		assert err.code() == int(QpackErrorCode.encoder_stream_error)
	}
}

fn test_decoder_apply_encoder_instruction_invalid_static_index_is_encoder_stream_error() {
	mut d := new_qpack_decoder(1000)
	// Static name index 200 exceeds the 99-entry table. The literal value is v.
	buf := [u8(0xff), 0x89, 0x01, 0x01, `v`]!
	if _ := d.apply_encoder_instruction(buf[..]) {
		assert false, 'expected an error'
	} else {
		assert err.code() == int(QpackErrorCode.encoder_stream_error)
	}
}

fn test_decoder_apply_encoder_instruction_insert_larger_than_capacity_is_error() {
	mut d := new_qpack_decoder(1000)
	capacity := [u8(0x2a)]! // Set Dynamic Table Capacity to 10
	d.apply_encoder_instruction(capacity[..]) or { panic('${err}') }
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
	buf := [u8(0x02), 0x00, 0x10]!
	if _ := d.decode_field_section(0, buf[..]) {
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
	invalid := [u8(0x01), 0x00, 0x81]!
	if _ := d.decode_field_section(0, invalid[..]) {
		assert false, 'expected an invalid Required Insert Count'
	} else {
		assert err.msg().contains('decodes to zero')
	}
	// Encoded count 3 gives RIC=2 and Base=2. Relative index 1 selects abs 0.
	buf := [u8(0x03), 0x00, 0x81]!
	if _ := d.decode_field_section(0, buf[..]) {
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
	buf := [u8(0x03), 0x00, 0xd1]! // Base 2, static index 17 (:method GET)
	if _ := d.decode_field_section(0, buf[..]) {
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
