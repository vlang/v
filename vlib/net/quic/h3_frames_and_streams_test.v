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

fn test_h3_request_stream_starts_awaiting_response_headers() {
	s := new_h3_request_stream_state()
	assert s.phase() == .awaiting_response_headers
}

fn test_h3_request_stream_rejects_non_headers_first_frame() {
	mut s := new_h3_request_stream_state()
	if _ := s.note_frame_kind(false, true) {
		assert false, 'a DATA frame first must be rejected'
	} else {
		assert err.code() == int(H3ErrorCode.frame_unexpected)
	}
	assert s.phase() == .awaiting_response_headers
}

// A HEADERS frame no longer unconditionally advances the phase on its own:
// h3_conn.v decides, after QPACK-decoding the block's :status, whether it
// was the final response (note_final_response_headers()) or an RFC 9110
// §15.2 interim response (phase left unchanged, so the NEXT HEADERS is
// still treated as a response-headers candidate, not trailers). This is
// what lets any number of 1xx responses precede the final one.
fn test_h3_request_stream_headers_alone_does_not_advance_past_awaiting_response_headers() {
	mut s := new_h3_request_stream_state()
	s.note_frame_kind(true, false)! // e.g. a 103 Early Hints block
	assert s.phase() == .awaiting_response_headers
	s.note_frame_kind(true, false)! // e.g. the final 200 response
	assert s.phase() == .awaiting_response_headers, 'still not advanced -- note_final_response_headers() is what advances it'
}

fn test_h3_request_stream_note_final_response_headers_advances_to_in_body() {
	mut s := new_h3_request_stream_state()
	s.note_frame_kind(true, false)!
	s.note_final_response_headers()
	assert s.phase() == .in_body
}

fn test_h3_request_stream_note_final_response_headers_is_idempotent() {
	mut s := new_h3_request_stream_state()
	s.note_frame_kind(true, false)!
	s.note_final_response_headers()
	s.note_final_response_headers()
	assert s.phase() == .in_body
}

// The full RFC 9110 §15.2 sequence: multiple 1xx blocks, then the final
// response, then trailers.
fn test_h3_request_stream_a_headers_block_after_the_final_response_is_trailers() {
	mut s := new_h3_request_stream_state()
	s.note_frame_kind(true, false)! // 1xx #1
	s.note_frame_kind(true, false)! // 1xx #2
	s.note_frame_kind(true, false)! // final response candidate
	s.note_final_response_headers() // h3_conn.v determines this one was final
	assert s.phase() == .in_body
	s.note_frame_kind(true, false)! // trailers
	assert s.phase() == .trailers_received
}

fn test_h3_request_stream_accepts_headers_then_data_then_trailers() {
	mut s := new_h3_request_stream_state()
	s.note_frame_kind(true, false)! // response headers candidate
	s.note_final_response_headers() // h3_conn.v: not 1xx, this is the final response
	assert s.phase() == .in_body
	s.note_frame_kind(false, true)! // DATA
	assert s.phase() == .in_body
	s.note_frame_kind(false, true)! // more DATA
	assert s.phase() == .in_body
	s.note_frame_kind(true, false)! // trailers
	assert s.phase() == .trailers_received
}

fn test_h3_request_stream_rejects_non_data_non_headers_mid_body() {
	mut s := new_h3_request_stream_state()
	s.note_frame_kind(true, false)!
	s.note_final_response_headers()
	// A frame that is neither DATA nor HEADERS (e.g. a decoded PUSH_PROMISE,
	// represented here as frame_is_headers=false, frame_is_data=false).
	if _ := s.note_frame_kind(false, false) {
		assert false, 'a non-DATA, non-HEADERS frame mid-body must be rejected'
	} else {
		assert err.code() == int(H3ErrorCode.frame_unexpected)
	}
}

fn test_h3_request_stream_rejects_any_frame_after_trailers() {
	mut s := new_h3_request_stream_state()
	s.note_frame_kind(true, false)!
	s.note_final_response_headers()
	s.note_frame_kind(true, false)! // trailers
	assert s.phase() == .trailers_received
	if _ := s.note_frame_kind(false, true) {
		assert false, 'no frame is legal after trailers'
	} else {
		assert err.code() == int(H3ErrorCode.frame_unexpected)
	}
	if _ := s.note_frame_kind(true, false) {
		assert false, 'a second trailers block is not legal either'
	} else {
		assert err.code() == int(H3ErrorCode.frame_unexpected)
	}
}

fn test_h3_request_stream_note_fin_reaches_done_and_rejects_further_frames() {
	mut s := new_h3_request_stream_state()
	s.note_frame_kind(true, false)!
	s.note_fin()
	assert s.phase() == .done
	if _ := s.note_frame_kind(false, true) {
		assert false, 'no frame is legal once done'
	} else {
		assert err.code() == int(H3ErrorCode.frame_unexpected)
	}
	// Idempotent.
	s.note_fin()
	assert s.phase() == .done
}

fn test_h3_request_stream_note_fin_directly_from_in_body_skips_trailers() {
	// A response with no trailers: HEADERS -> DATA* -> FIN, no second
	// HEADERS block at all -- perfectly legal per §4.1 ("optionally, one
	// HEADERS frame containing the trailer section, if present").
	mut s := new_h3_request_stream_state()
	s.note_frame_kind(true, false)!
	s.note_final_response_headers()
	s.note_frame_kind(false, true)!
	s.note_fin()
	assert s.phase() == .done
}

fn test_is_h3_frame_valid_on_stream_table1_data_and_headers() {
	data := H3Frame(DataFrame{})
	headers := H3Frame(HeadersFrame{})
	assert !is_h3_frame_valid_on_stream(data, .control)
	assert is_h3_frame_valid_on_stream(data, .request)
	assert is_h3_frame_valid_on_stream(data, .push)
	assert !is_h3_frame_valid_on_stream(headers, .control)
	assert is_h3_frame_valid_on_stream(headers, .request)
	assert is_h3_frame_valid_on_stream(headers, .push)
}

fn test_is_h3_frame_valid_on_stream_table1_control_only_frames() {
	control_only := [
		H3Frame(CancelPushFrame{}),
		H3Frame(SettingsFrame{}),
		H3Frame(GoawayFrame{}),
		H3Frame(MaxPushIdFrame{}),
	]
	for f in control_only {
		assert is_h3_frame_valid_on_stream(f, .control)
		assert !is_h3_frame_valid_on_stream(f, .request)
		assert !is_h3_frame_valid_on_stream(f, .push)
	}
}

fn test_is_h3_frame_valid_on_stream_table1_push_promise() {
	pp := H3Frame(PushPromiseFrame{})
	assert !is_h3_frame_valid_on_stream(pp, .control)
	assert is_h3_frame_valid_on_stream(pp, .request)
	assert !is_h3_frame_valid_on_stream(pp, .push)
}

fn test_is_h3_frame_valid_on_stream_reserved_row_is_universal() {
	raw := H3Frame(H3RawFrame{
		frame_type: 0x21
	})
	assert is_h3_frame_valid_on_stream(raw, .control)
	assert is_h3_frame_valid_on_stream(raw, .request)
	assert is_h3_frame_valid_on_stream(raw, .push)
}

fn test_h3_control_stream_state_accepts_settings_first() {
	mut s := new_h3_control_stream_state()
	s.note_frame(H3Frame(SettingsFrame{}))!
	// A subsequent non-SETTINGS frame is fine.
	s.note_frame(H3Frame(GoawayFrame{}))!
}

fn test_h3_control_stream_state_rejects_non_settings_first_frame() {
	mut s := new_h3_control_stream_state()
	if _ := s.note_frame(H3Frame(GoawayFrame{})) {
		assert false, 'expected an error when the first frame is not SETTINGS'
	} else {
		assert err.code() == int(H3ErrorCode.missing_settings)
	}
}

fn test_h3_control_stream_state_rejects_grease_as_first_frame() {
	mut s := new_h3_control_stream_state()
	raw := H3Frame(H3RawFrame{
		frame_type: 0x21
	})
	if _ := s.note_frame(raw) {
		assert false, 'expected an error when the first frame is grease, not SETTINGS'
	} else {
		assert err.code() == int(H3ErrorCode.missing_settings)
	}
}

fn test_h3_control_stream_state_rejects_second_settings_frame() {
	mut s := new_h3_control_stream_state()
	s.note_frame(H3Frame(SettingsFrame{}))!
	if _ := s.note_frame(H3Frame(SettingsFrame{})) {
		assert false, 'expected an error for a second SETTINGS frame'
	} else {
		assert err.code() == int(H3ErrorCode.frame_unexpected)
	}
}

fn test_h3_control_stream_state_rejects_second_settings_frame_after_other_frames() {
	mut s := new_h3_control_stream_state()
	s.note_frame(H3Frame(SettingsFrame{}))!
	s.note_frame(H3Frame(GoawayFrame{}))!
	s.note_frame(H3Frame(CancelPushFrame{}))!
	if _ := s.note_frame(H3Frame(SettingsFrame{})) {
		assert false, 'expected an error for a second SETTINGS frame after other traffic'
	} else {
		assert err.code() == int(H3ErrorCode.frame_unexpected)
	}
}

const data_frame_payload = [u8(1), 2, 3, 4, 5]

fn test_data_frame_roundtrip() {
	encoded := encode_data_frame(data_frame_payload)!
	frame := decode_h3_frame_payload(h3_frame_data, encoded[2..])!
	match frame {
		DataFrame {
			assert frame.data == data_frame_payload
		}
		else {
			assert false, 'expected DataFrame'
		}
	}
	assert encoded[0] == u8(h3_frame_data)
	assert encoded[1] == u8(5) // length, 1-byte varint
}

fn test_headers_frame_roundtrip() {
	blob := [u8(0xaa), 0xbb, 0xcc]
	encoded := encode_headers_frame(blob)!
	frame := decode_h3_frame_payload(h3_frame_headers, encoded[2..])!
	match frame {
		HeadersFrame {
			assert frame.encoded_field_section == blob
		}
		else {
			assert false, 'expected HeadersFrame'
		}
	}
}

fn test_cancel_push_frame_roundtrip() {
	encoded := encode_cancel_push_frame(42)!
	frame := decode_h3_frame_payload(h3_frame_cancel_push, encoded[2..])!
	match frame {
		CancelPushFrame {
			assert frame.push_id == 42
		}
		else {
			assert false, 'expected CancelPushFrame'
		}
	}
}

fn test_cancel_push_frame_rejects_trailing_bytes() {
	payload := [u8(42), 0xff] // push ID followed by one stray byte
	if _ := decode_h3_frame_payload(h3_frame_cancel_push, payload) {
		assert false, 'expected an error for trailing bytes'
	} else {
		assert err.code() == int(H3ErrorCode.frame_error)
	}
}

fn test_goaway_frame_roundtrip() {
	encoded := encode_goaway_frame(1234)!
	frame := decode_h3_frame_payload(h3_frame_goaway, encoded[2..])!
	match frame {
		GoawayFrame {
			assert frame.id == 1234
		}
		else {
			assert false, 'expected GoawayFrame'
		}
	}
}

fn test_goaway_id_is_valid_client_initiated_bidi_stream_id() {
	assert goaway_id_is_valid_client_initiated_bidi_stream_id(0)
	assert goaway_id_is_valid_client_initiated_bidi_stream_id(4)
	assert goaway_id_is_valid_client_initiated_bidi_stream_id(8)
	// 1: client unidirectional; 2: server-initiated bidi; 3: server
	// unidirectional -- none of these are legal in a server-to-client
	// GOAWAY's stream-ID variant.
	assert !goaway_id_is_valid_client_initiated_bidi_stream_id(1)
	assert !goaway_id_is_valid_client_initiated_bidi_stream_id(2)
	assert !goaway_id_is_valid_client_initiated_bidi_stream_id(3)
	assert !goaway_id_is_valid_client_initiated_bidi_stream_id(5)
	assert !goaway_id_is_valid_client_initiated_bidi_stream_id(6)
	assert !goaway_id_is_valid_client_initiated_bidi_stream_id(7)
}

fn test_max_push_id_frame_roundtrip() {
	encoded := encode_max_push_id_frame(99)!
	frame := decode_h3_frame_payload(h3_frame_max_push_id, encoded[2..])!
	match frame {
		MaxPushIdFrame {
			assert frame.push_id == 99
		}
		else {
			assert false, 'expected MaxPushIdFrame'
		}
	}
}

fn test_push_promise_frame_decode_only() {
	// No encoder exists (v1 client role never sends PUSH_PROMISE, §7.2.5) --
	// build the payload by hand to exercise the decode path a client still
	// needs when RECEIVING one from a server.
	mut payload := encode_varint(77)! // push id
	field_section := [u8(0xde), 0xad, 0xbe, 0xef]
	payload << field_section
	frame := decode_h3_frame_payload(h3_frame_push_promise, payload)!
	match frame {
		PushPromiseFrame {
			assert frame.push_id == 77
			assert frame.encoded_field_section == field_section
		}
		else {
			assert false, 'expected PushPromiseFrame'
		}
	}
}

fn test_settings_frame_roundtrip_and_preserves_order() {
	settings := [
		H3Setting{
			identifier: 0x06
			value:      16384
		},
		H3Setting{
			identifier: 0x21 // grease -- must round-trip, not be dropped
			value:      0
		},
	]
	encoded := encode_settings_frame(settings)!
	frame := decode_h3_frame_payload(h3_frame_settings, encoded[2..])!
	match frame {
		SettingsFrame {
			assert frame.settings.len == 2
			assert frame.settings[0].identifier == 0x06
			assert frame.settings[0].value == 16384
			assert frame.settings[1].identifier == 0x21
		}
		else {
			assert false, 'expected SettingsFrame'
		}
	}
}

fn test_settings_frame_rejects_duplicate_identifier() {
	// Setting 0x06 appears twice with the two-byte varints for 100 and 200.
	payload := [u8(0x06), 0x40, 0x64, 0x06, 0x40, 0xc8]
	if _ := decode_h3_frame_payload(h3_frame_settings, payload) {
		assert false, 'expected an error for a duplicate identifier'
	} else {
		assert err.code() == int(H3ErrorCode.settings_error)
	}
}

fn test_settings_frame_rejects_reserved_h2_carryover_identifiers() {
	reserved_ids := [u64(0x00), 0x02, 0x03, 0x04, 0x05]!
	mut payload := [u8(0), 1] // one-byte identifier and value
	for id in reserved_ids {
		payload[0] = u8(id)
		if _ := decode_h3_frame_payload(h3_frame_settings, payload) {
			assert false, 'expected an error for reserved identifier 0x${id.hex()}'
		} else {
			assert err.code() == int(H3ErrorCode.settings_error)
		}
	}
}

fn test_settings_frame_accepts_unknown_non_reserved_identifier() {
	// 0x01/0x07 are QPACK's own identifiers (RFC 9204), not reserved by
	// RFC 9114 -- must be accepted (ignored, not rejected) at this layer.
	payload := [u8(0x01), 0x50, 0x00] // identifier 1, two-byte varint for 4096
	frame := decode_h3_frame_payload(h3_frame_settings, payload)!
	match frame {
		SettingsFrame {
			assert frame.settings.len == 1
			assert frame.settings[0].identifier == 0x01
		}
		else {
			assert false, 'expected SettingsFrame'
		}
	}
}

fn test_settings_frame_rejects_truncated_payload() {
	payload := [u8(0x06)] // value varint omitted entirely
	if _ := decode_h3_frame_payload(h3_frame_settings, payload) {
		assert false, 'expected an error for a truncated SETTINGS payload'
	} else {
		assert err.code() == int(H3ErrorCode.frame_error)
	}
}

fn test_settings_frame_empty_payload_is_valid() {
	// §7.2.4: "zero or more parameters" -- an empty SETTINGS frame is legal.
	frame := decode_h3_frame_payload(h3_frame_settings, [])!
	match frame {
		SettingsFrame {
			assert frame.settings.len == 0
		}
		else {
			assert false, 'expected SettingsFrame'
		}
	}
}

fn test_decode_rejects_reserved_h2_carryover_frame_types() {
	reserved := [u64(0x02), 0x06, 0x08, 0x09]!
	for t in reserved {
		if _ := decode_h3_frame_payload(t, []) {
			assert false, 'expected an error for reserved frame type 0x${t.hex()}'
		} else {
			assert err.code() == int(H3ErrorCode.frame_unexpected)
		}
	}
}

fn test_decode_grease_frame_type_is_ignored_not_rejected() {
	frame := decode_h3_frame_payload(0x21, data_frame_payload[..3])!
	match frame {
		H3RawFrame {
			assert frame.frame_type == 0x21
			assert frame.payload == data_frame_payload[..3]
		}
		else {
			assert false, 'expected H3RawFrame'
		}
	}
}

fn test_decode_genuinely_unknown_frame_type_is_ignored_not_rejected() {
	// 0x0a/0x0b/0x0c sit in the gap between the H2-carryover reserved set
	// and MAX_PUSH_ID (0x0d) -- not defined, not grease, not H2-reserved.
	payload := [u8(9), 9]
	frame := decode_h3_frame_payload(0x0a, payload)!
	match frame {
		H3RawFrame {
			assert frame.frame_type == 0x0a
			assert frame.payload == payload
		}
		else {
			assert false, 'expected H3RawFrame'
		}
	}
}

fn test_encode_h3_frame_envelope_refuses_reserved_frame_type() {
	if _ := encode_h3_frame_envelope(0x06, []) {
		assert false, 'expected an error encoding a reserved frame type'
	}
}

fn test_encode_h3_frame_envelope_length_prefix_matches_payload() {
	payload := []u8{len: 100, init: 0x42}
	encoded := encode_h3_frame_envelope(h3_frame_data, payload)!
	length, n := decode_varint(encoded[1..])!
	assert length == 100
	assert encoded.len == 1 + n + 100
}

// --- H3FrameDecoder: incremental / resumable parsing ---

fn test_h3_frame_decoder_returns_no_frame_on_empty_buffer() {
	mut d := new_h3_frame_decoder()
	result := d.next()!
	assert result.has_frame == false
}

fn test_h3_frame_decoder_waits_for_full_frame_byte_by_byte() {
	full := encode_data_frame(data_frame_payload)!
	mut d := new_h3_frame_decoder()
	for i := 0; i < full.len - 1; i++ {
		d.push(full[i..i + 1])
		result := d.next()!
		assert result.has_frame == false, 'expected no frame with ${i + 1}/${full.len} bytes fed'
	}
	d.push(full[full.len - 1..])
	result := d.next()!
	assert result.has_frame
	assert result.consumed == full.len
	match result.frame {
		DataFrame {
			assert result.frame.data == data_frame_payload
		}
		else {
			assert false, 'expected DataFrame'
		}
	}
}

fn test_h3_frame_decoder_handles_multiple_frames_in_one_push() {
	mut combined := encode_data_frame(data_frame_payload[..1])!
	combined << encode_cancel_push_frame(5)!
	combined << encode_max_push_id_frame(9)!

	mut d := new_h3_frame_decoder()
	d.push(combined)

	r1 := d.next()!
	assert r1.has_frame
	match r1.frame {
		DataFrame {
			assert r1.frame.data == data_frame_payload[..1]
		}
		else {
			assert false, 'expected DataFrame first'
		}
	}

	r2 := d.next()!
	assert r2.has_frame
	match r2.frame {
		CancelPushFrame {
			assert r2.frame.push_id == 5
		}
		else {
			assert false, 'expected CancelPushFrame second'
		}
	}

	r3 := d.next()!
	assert r3.has_frame
	match r3.frame {
		MaxPushIdFrame {
			assert r3.frame.push_id == 9
		}
		else {
			assert false, 'expected MaxPushIdFrame third'
		}
	}

	r4 := d.next()!
	assert r4.has_frame == false
	assert d.pending_len() == 0
}

fn test_h3_frame_decoder_huge_declared_length_with_insufficient_bytes_does_not_panic() {
	// Regression test for the u64-vs-int overflow this file's own review
	// caught before first compile: a declared Length near the varint max
	// (2^62-1) with only a few real bytes buffered must report "not ready
	// yet", never panic or misreport readiness via a truncated `int` cast.
	buf := [u8(h3_frame_data), 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 1, 2, 3]
	mut d := new_h3_frame_decoder()
	d.push(buf)
	result := d.next()!
	assert result.has_frame == false
	assert d.pending_len() == buf.len
}

fn test_h3_frame_decoder_returns_error_for_reserved_frame_type_and_stops_consuming() {
	buf := [u8(0x06), 0] // reserved (PING carryover), zero-length payload
	mut d := new_h3_frame_decoder()
	d.push(buf)
	if _ := d.next() {
		assert false, 'expected an error for a reserved frame type'
	} else {
		assert err.code() == int(H3ErrorCode.frame_unexpected)
	}
}

fn test_h3_frame_decoder_settings_split_across_pushes_mid_payload() {
	settings := [
		H3Setting{
			identifier: 0x06
			value:      42
		},
	]
	full := encode_settings_frame(settings)!
	mut d := new_h3_frame_decoder()
	// Feed the envelope (type+length) but stop partway through the payload.
	split_point := full.len - 1
	d.push(full[..split_point])
	mid_result := d.next()!
	assert mid_result.has_frame == false

	d.push(full[split_point..])
	final_result := d.next()!
	assert final_result.has_frame
	match final_result.frame {
		SettingsFrame {
			assert final_result.frame.settings.len == 1
			assert final_result.frame.settings[0].value == 42
		}
		else {
			assert false, 'expected SettingsFrame'
		}
	}
}

// request_reader_stream is HEADERS, a grease frame, DATA 'abc', an unknown
// type with an 8-byte type varint and no payload, an empty DATA frame,
// and DATA 'de'.
fn request_reader_stream() ![]u8 {
	mut s := encode_headers_frame([u8(0), 0, 0xd9])!
	s << encode_varint(u64(0x21))!
	s << encode_varint(u64(5))!
	s << [u8(9), 9, 9, 9, 9]
	s << encode_data_frame('abc'.bytes())!
	s << [u8(0xc0), 0, 0, 0, 0, 0, 0x12, 0x34] // type 0x1234 as an 8-byte varint
	s << encode_varint(u64(0))!
	s << encode_data_frame([]u8{})!
	s << encode_data_frame('de'.bytes())!
	return s
}

// read_request_stream feeds `stream` to a reader `step` bytes at a time and
// returns (HEADERS count, DATA frame starts, DATA bytes, largest held).
fn read_request_stream(stream []u8, step int) !(int, int, []u8, int) {
	mut r := new_h3_request_stream_reader()
	mut headers := 0
	mut starts := 0
	mut data := []u8{}
	mut most := 0
	mut i := 0
	for i < stream.len {
		end := if i + step < stream.len { i + step } else { stream.len }
		r.push(stream[i..end])
		i = end
		if r.pending_len() > most {
			most = r.pending_len()
		}
		for {
			item := r.next()!
			if !item.has_item {
				break
			}
			if item.is_data {
				if item.data_start {
					starts++
				}
				data << item.data
			} else if item.frame is HeadersFrame {
				headers++
			}
		}
	}
	assert r.at_frame_boundary()
	return headers, starts, data, most
}

fn test_h3_request_stream_reader_gives_the_same_frames_for_every_split() {
	stream := request_reader_stream()!
	for step in [stream.len, 1, 2, 3, 7] {
		headers, starts, data, most := read_request_stream(stream, step)!
		assert headers == 1, 'step ${step}'
		assert starts == 3, 'step ${step}'
		assert data == 'abcde'.bytes(), 'step ${step}'
		if step == 1 {
			// One byte at a time, only a frame header or the HEADERS payload is held.
			assert most <= 9, 'held ${most} bytes'
		}
	}
}

fn test_h3_request_stream_reader_refuses_control_frame_types_at_once() {
	for frame_type in [h3_frame_settings, h3_frame_goaway, h3_frame_cancel_push, h3_frame_max_push_id,
		u64(0x02), u64(0x06), u64(0x08), u64(0x09)] {
		mut r := new_h3_request_stream_reader()
		r.push(encode_varint(frame_type)!)
		r.push(encode_varint(u64(1000))!)
		if _ := r.next() {
			assert false, 'type 0x${frame_type.hex()} was accepted'
		} else {
			assert err.code() == int(H3ErrorCode.frame_unexpected), 'type 0x${frame_type.hex()}'
		}
	}
}

// The bound is one megabyte, HTTP/2's bound on a received header block;
// the test writes the number, so a changed constant fails it.
fn test_h3_request_stream_reader_bounds_headers_and_push_promise() {
	limit := u64(1024 * 1024)
	for frame_type in [h3_frame_headers, h3_frame_push_promise] {
		mut r := new_h3_request_stream_reader()
		r.push(encode_varint(frame_type)!)
		r.push(encode_varint(limit + 1)!)
		if _ := r.next() {
			assert false, 'type 0x${frame_type.hex()} above the limit was accepted'
		} else {
			assert err.code() == int(H3ErrorCode.excessive_load)
		}
		mut ok := new_h3_request_stream_reader()
		ok.push(encode_varint(frame_type)!)
		ok.push(encode_varint(limit)!)
		item := ok.next()!
		assert !item.has_item, 'a frame at the limit waits for its payload'
	}
}
