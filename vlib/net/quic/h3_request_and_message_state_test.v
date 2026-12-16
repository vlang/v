module quic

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
