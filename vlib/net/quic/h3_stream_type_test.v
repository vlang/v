module quic

fn test_classify_h3_unidirectional_stream_type_known_kinds() {
	assert classify_h3_unidirectional_stream_type(0x00) == .control
	assert classify_h3_unidirectional_stream_type(0x01) == .push
	assert classify_h3_unidirectional_stream_type(0x21) == .reserved
	assert classify_h3_unidirectional_stream_type(0x40) == .reserved
	// 0x02/0x03 are QPACK's encoder/decoder stream types (RFC 9204) --
	// unrecognized here since QPACK is Phase 11, but MUST NOT be grease.
	assert classify_h3_unidirectional_stream_type(0x02) == .unknown
	assert classify_h3_unidirectional_stream_type(0x03) == .unknown
	assert classify_h3_unidirectional_stream_type(0xff) == .unknown
}

fn test_parse_h3_unidirectional_stream_header_control() {
	buf := [u8(0x00)]
	header := parse_h3_unidirectional_stream_header(buf) or { panic('expected a decoded header') }
	assert header.kind == .control
	assert header.raw_type == 0x00
	assert header.push_id == none
	assert header.consumed == 1
}

fn test_parse_h3_unidirectional_stream_header_push() {
	encoded := encode_h3_push_stream_header(12345)!
	header := parse_h3_unidirectional_stream_header(encoded) or {
		panic('expected a decoded header')
	}
	assert header.kind == .push
	assert header.raw_type == 0x01
	assert header.push_id? == u64(12345)
	assert header.consumed == encoded.len
}

fn test_parse_h3_unidirectional_stream_header_push_id_at_varint_max() {
	encoded := encode_h3_push_stream_header(max_varint)!
	header := parse_h3_unidirectional_stream_header(encoded) or {
		panic('expected a decoded header')
	}
	assert header.push_id? == max_varint
	assert header.consumed == encoded.len
}

fn test_parse_h3_unidirectional_stream_header_reserved() {
	buf := [u8(0x21)]
	header := parse_h3_unidirectional_stream_header(buf) or { panic('expected a decoded header') }
	assert header.kind == .reserved
}

// h3_header_is_none is a small test helper: true iff parsing buf returns
// `none` (not a decoded header) -- V's Option type has no direct `== none`
// comparison on a plain variable, so this wraps the idiomatic if-unwrap.
fn h3_header_is_none(buf []u8) bool {
	if _ := parse_h3_unidirectional_stream_header(buf) {
		return false
	}
	return true
}

fn test_parse_h3_unidirectional_stream_header_returns_none_on_empty_buffer() {
	buf := []u8{}
	assert h3_header_is_none(buf)
}

fn test_parse_h3_unidirectional_stream_header_returns_none_on_partial_type_varint() {
	// 0xC0-prefixed first byte declares an 8-byte varint -- one byte alone
	// is not enough, and this must be "wait for more", not an error.
	buf := [u8(0xC0)]
	assert h3_header_is_none(buf)
}

fn test_parse_h3_unidirectional_stream_header_returns_none_on_partial_push_id() {
	// Stream Type byte (push, 1 byte) present, but the Push ID varint's
	// declared length exceeds what's buffered so far.
	buf := [u8(h3_push_stream_type), 0x40] // 2-byte varint prefix, second byte missing
	assert h3_header_is_none(buf)
}

fn test_parse_h3_unidirectional_stream_header_incremental_feed_byte_by_byte() {
	full := encode_h3_push_stream_header(999)!
	for n in 1 .. full.len {
		partial := full[..n]
		assert h3_header_is_none(partial), 'expected none with only ${n}/${full.len} bytes buffered'
	}
	header := parse_h3_unidirectional_stream_header(full) or {
		panic('expected success with the full buffer')
	}
	assert header.push_id? == u64(999)
	assert header.consumed == full.len
}

fn test_encode_h3_control_stream_header_roundtrip() {
	encoded := encode_h3_control_stream_header()!
	header := parse_h3_unidirectional_stream_header(encoded) or {
		panic('expected a decoded header')
	}
	assert header.kind == .control
	assert header.consumed == encoded.len
}

fn test_is_h3_reserved_codepoint_matches_known_grease_values() {
	// RFC 9114 §6.2.3/§7.2.4.1/§7.2.8/§8.1 give the same first few terms
	// explicitly: 0x21, 0x40, ... through 0x3ffffffffffffffe.
	assert is_h3_reserved_codepoint(0x21)
	assert is_h3_reserved_codepoint(0x40)
	assert is_h3_reserved_codepoint(0x5f)
	assert is_h3_reserved_codepoint(0x7e)
	assert is_h3_reserved_codepoint(0x3ffffffffffffffe)
}

fn test_is_h3_reserved_codepoint_rejects_adjacent_non_grease_values() {
	// Boundary values immediately next to grease values must NOT match --
	// this is exactly the off-by-one a modular-arithmetic slip would produce.
	assert !is_h3_reserved_codepoint(0x20)
	assert !is_h3_reserved_codepoint(0x22)
	assert !is_h3_reserved_codepoint(0x3f)
	assert !is_h3_reserved_codepoint(0x41)
	assert !is_h3_reserved_codepoint(0x5e)
	assert !is_h3_reserved_codepoint(0x60)
}

fn test_is_h3_reserved_codepoint_rejects_defined_values() {
	// None of the values this phase actually assigns meaning to may ever
	// collide with the grease sequence -- spot-check the ones in scope.
	assert !is_h3_reserved_codepoint(0x00) // DATA / control stream type

	assert !is_h3_reserved_codepoint(0x01) // HEADERS / push stream type

	assert !is_h3_reserved_codepoint(0x03) // CANCEL_PUSH

	assert !is_h3_reserved_codepoint(0x04) // SETTINGS

	assert !is_h3_reserved_codepoint(0x06) // MAX_FIELD_SECTION_SIZE setting

	assert !is_h3_reserved_codepoint(0x07) // GOAWAY

	assert !is_h3_reserved_codepoint(0x0d) // MAX_PUSH_ID

	assert !is_h3_reserved_codepoint(0x0100) // H3_NO_ERROR

	assert !is_h3_reserved_codepoint(0x0110) // H3_VERSION_FALLBACK
}

fn test_is_h3_reserved_codepoint_rejects_values_below_first_grease_term() {
	assert !is_h3_reserved_codepoint(0)
	assert !is_h3_reserved_codepoint(1)
	assert !is_h3_reserved_codepoint(0x1f)
}

fn test_classify_qpack_stream_type() {
	assert classify_qpack_stream_type(0x02)? == .encoder
	assert classify_qpack_stream_type(0x03)? == .decoder
}

fn test_classify_qpack_stream_type_returns_none_for_non_qpack_types() {
	if _ := classify_qpack_stream_type(0x00) {
		assert false, '0x00 is HTTP/3 control, not QPACK'
	}
	if _ := classify_qpack_stream_type(0x01) {
		assert false, '0x01 is HTTP/3 push, not QPACK'
	}
	if _ := classify_qpack_stream_type(0x21) {
		assert false, '0x21 is a grease value, not QPACK'
	}
}

fn test_stream_registry_accepts_first_encoder_and_decoder_stream() {
	mut r := new_qpack_stream_registry()
	r.note_stream_opened(.encoder)!
	r.note_stream_opened(.decoder)!
}

fn test_stream_registry_rejects_second_encoder_stream() {
	mut r := new_qpack_stream_registry()
	r.note_stream_opened(.encoder)!
	if _ := r.note_stream_opened(.encoder) {
		assert false, 'expected an error for a second encoder stream'
	} else {
		assert err.code() == int(H3ErrorCode.stream_creation_error)
	}
}

fn test_stream_registry_rejects_second_decoder_stream() {
	mut r := new_qpack_stream_registry()
	r.note_stream_opened(.decoder)!
	if _ := r.note_stream_opened(.decoder) {
		assert false, 'expected an error for a second decoder stream'
	} else {
		assert err.code() == int(H3ErrorCode.stream_creation_error)
	}
}

fn test_stream_registry_encoder_and_decoder_are_independent() {
	mut r := new_qpack_stream_registry()
	r.note_stream_opened(.encoder)!
	// A second DECODER stream is fine -- only a REPEAT of the same kind errors.
	r.note_stream_opened(.decoder)!
}

fn test_qpack_max_table_capacity_from_settings_default_zero() {
	assert qpack_max_table_capacity_from_settings([]H3Setting{}) == 0
}

fn test_qpack_max_table_capacity_from_settings_present() {
	settings := [
		H3Setting{
			identifier: qpack_settings_max_table_capacity_id
			value:      4096
		},
	]
	assert qpack_max_table_capacity_from_settings(settings) == 4096
}

fn test_qpack_blocked_streams_from_settings_default_zero() {
	assert qpack_blocked_streams_from_settings([]H3Setting{}) == 0
}

fn test_qpack_blocked_streams_from_settings_present() {
	settings := [
		H3Setting{
			identifier: qpack_settings_blocked_streams_id
			value:      16
		},
	]
	assert qpack_blocked_streams_from_settings(settings) == 16
}

fn test_qpack_settings_ignore_unrelated_identifiers() {
	settings := [H3Setting{ identifier: 0x06, value: 999 }] // MAX_FIELD_SECTION_SIZE, unrelated
	assert qpack_max_table_capacity_from_settings(settings) == 0
	assert qpack_blocked_streams_from_settings(settings) == 0
}
