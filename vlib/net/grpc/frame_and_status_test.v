module grpc

fn test_roundtrip() {
	payload := 'hello proto'.bytes()
	framed := encode_frame(payload, false)
	assert framed.len == frame_header_len + payload.len
	assert framed[0] == 0
	frame, n := decode_frame(framed)!
	assert n == framed.len
	assert !frame.compressed
	assert frame.payload == payload
}

fn test_compressed_flag() {
	framed := encode_frame([u8(1), 2, 3], true)
	assert framed[0] == 1
	frame, _ := decode_frame(framed)!
	assert frame.compressed
}

fn test_empty_payload() {
	framed := encode_frame([]u8{}, false)
	assert framed.len == frame_header_len
	frame, n := decode_frame(framed)!
	assert n == frame_header_len
	assert frame.payload.len == 0
}

fn test_incomplete_data() {
	framed := encode_frame('abcdef'.bytes(), false)
	// short header, then short payload: both signal incomplete via n == 0
	for cut in [0, 3, frame_header_len, framed.len - 1] {
		_, n := decode_frame(framed[..cut])!
		assert n == 0, 'cut at ${cut} should be incomplete'
	}
}

fn test_invalid_flag() {
	mut framed := encode_frame([u8(1)], false)
	framed[0] = 2
	if _, _ := decode_frame(framed) {
		assert false, 'flag 2 must error'
	}
}

fn test_length_limit() {
	mut data := []u8{len: frame_header_len}
	data[1] = 0xff // 0xff000000 > max_frame_len
	if _, _ := decode_frame(data) {
		assert false, 'oversized length must error'
	}
}

fn test_stream_of_frames() {
	mut stream := []u8{}
	stream << encode_frame('one'.bytes(), false)
	stream << encode_frame('two'.bytes(), true)
	stream << encode_frame([]u8{}, false)
	frames := decode_frames(stream)!
	assert frames.len == 3
	assert frames[0].payload == 'one'.bytes()
	assert frames[1].compressed
	assert frames[2].payload.len == 0
}

fn test_truncated_stream() {
	mut stream := encode_frame('one'.bytes(), false)
	stream << encode_frame('two'.bytes(), false)[..4]
	if _ := decode_frames(stream) {
		assert false, 'truncated tail must error'
	}
}

fn test_code_from_int() {
	assert code_from_int(0)! == .ok
	assert code_from_int(12)! == .unimplemented
	assert code_from_int(16)! == .unauthenticated
	for bad in [-1, 17, 255] {
		if _ := code_from_int(bad) {
			assert false, 'code ${bad} must error'
		}
	}
}

fn test_status_ok() {
	assert Status{}.is_ok()
	assert !Status{
		code:    .internal
		message: 'boom'
	}.is_ok()
}

fn test_status_error_msg() {
	assert (StatusError{
		status: Status{
			code:    .not_found
			message: 'gone'
		}
	}).msg() == 'grpc: not_found: gone'
	// empty message: no trailing separator
	assert (StatusError{
		status: Status{
			code: .not_found
		}
	}).msg() == 'grpc: not_found'
}

fn test_percent_encode() {
	assert percent_encode('hello world') == 'hello world'
	assert percent_encode('a%b') == 'a%25b' // literal percent escaped
	assert percent_encode('\n') == '%0A' // control byte, uppercase hex
	assert percent_encode('é') == '%C3%A9' // non-ASCII utf-8 bytes
}

fn test_percent_decode() {
	assert percent_decode('A') == 'A'
	assert percent_decode('%41') == 'A'
	assert percent_decode('%0a') == '\n' // lowercase hex accepted
	assert percent_decode('%C3%A9') == 'é'
	// malformed escapes pass through untouched (spec: lenient decode)
	assert percent_decode('100%') == '100%' // trailing percent
	assert percent_decode('%2') == '%2' // truncated escape
	assert percent_decode('%GG') == '%GG' // non-hex digits
}

fn test_percent_roundtrip() {
	inputs := ['', 'hello world', 'a%b%%c', 'tab\tnl\n', 'café ☃ résumé', '100% sure', '\x00\x01\x1f\x7f\x80\xfe\xff']
	for s in inputs {
		assert percent_decode(percent_encode(s)) == s
	}
}
