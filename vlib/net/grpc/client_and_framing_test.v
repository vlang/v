module grpc

import time
import net.http

fn test_encode_grpc_timeout_picks_finest_fitting_unit() {
	assert encode_grpc_timeout(0) == '0n'
	assert encode_grpc_timeout(-5) == '0n' // non-positive clamps to 0n
	assert encode_grpc_timeout(50 * time.nanosecond) == '50n'
	assert encode_grpc_timeout(5 * time.millisecond) == '5000000n' // 5e6 ns, still 8 digits
	assert encode_grpc_timeout(5 * time.second) == '5000000u' // ns overflows 8 digits -> micros
	assert encode_grpc_timeout(2 * time.minute) == '120000m' // -> millis
	assert encode_grpc_timeout(30 * time.hour) == '108000S' // -> seconds
}

fn test_call_options_compose_over_config() {
	mut cfg := CallConfig{}
	for o in [timeout(3 * time.second), header('a', '1'), metadata({
		'b': ['2']
		'c': ['3']
	})] {
		o(mut cfg)
	}
	assert cfg.timeout == 3 * time.second
	assert cfg.metadata == {
		'a': ['1']
		'b': ['2']
		'c': ['3']
	}
}

fn test_repeated_header_accumulates() {
	mut cfg := CallConfig{}
	for o in [header('k', 'first'), header('k', 'second')] {
		o(mut cfg)
	}
	// header() appends, so a repeated key keeps every value (multi-valued metadata)
	assert cfg.metadata['k'] == ['first', 'second']
}

fn test_response_metadata_drops_control_headers() {
	mut h := http.new_header()
	for k, v in {
		'content-type': 'application/grpc+proto'
		'grpc-status':  '0'
		'grpc-message': 'ok'
		'x-ratelimit':  '42'
		'x-trace-id':   'abc'
	} {
		h.add_custom(k, v) or { panic(err) }
	}
	m := response_metadata(h)
	assert 'grpc-status' !in m
	assert 'grpc-message' !in m
	assert 'content-type' !in m
	assert m['x-ratelimit'] == ['42']
	assert m['x-trace-id'] == ['abc']
}

// A response may spell the same field with different capitalization, and the
// HTTP parser preserves each spelling rather than folding them. Metadata keys
// are documented as case-insensitive, so one field must come back as one
// lowercase key holding every value in wire order -- the same contract
// request_metadata got in #29285.
fn test_response_metadata_merges_capitalization_variants() {
	mut h := http.new_header()
	h.add(.content_type, 'application/grpc+proto')
	for k, v in {
		'X-Trace': 'first'
		'x-trace': 'second'
		'X-TRACE': 'third'
	} {
		h.add_custom(k, v) or { panic(err) }
	}
	m := response_metadata(h)
	assert m['x-trace'] == ['first', 'second', 'third']
	// no capitalized spelling may survive as its own key, and the three headers
	// must not leave three separate entries behind
	assert 'X-Trace' !in m
	assert 'X-TRACE' !in m
	assert m.len == 1
}

fn test_transport_error_maps_deadline_vs_unavailable() {
	// the deadline_hit flag decides the code, not the error text
	assert transport_error(error('read timed out'), true).status.code == .deadline_exceeded
	assert transport_error(error('connection refused'), false).status.code == .unavailable
	assert transport_error(error('connection refused'), true).status.code == .deadline_exceeded
}

// grpc_hdr builds a response header set from plain string pairs, standing in
// for what the HTTP/2 layer hands back with trailers folded into the headers.
fn grpc_hdr(pairs map[string]string) http.Header {
	mut h := http.new_header()
	for k, v in pairs {
		h.add_custom(k, v) or { panic(err) }
	}
	return h
}

const grpc_ok_hdr = {
	'content-type': 'application/grpc+proto'
	'grpc-status':  '0'
}

// expect_status asserts that parse_unary_response rejects this response with a
// StatusError of the expected code, whose message contains msg_part.
fn expect_status(status_code int, h http.Header, body []u8, want Code, msg_part string) {
	if _ := parse_unary_response(status_code, h, body) {
		assert false, 'expected StatusError ${want}'
	} else {
		if err is StatusError {
			assert err.status.code == want, 'got ${err.status.code}: ${err.status.message}'
			assert err.status.message.contains(msg_part), err.status.message
		} else {
			assert false, 'not a StatusError: ${err.msg()}'
		}
	}
}

fn test_client_ok_response() ! {
	payload := 'response bytes'.bytes()
	body := encode_frame(payload, false)
	got := parse_unary_response(200, grpc_hdr(grpc_ok_hdr), body)!
	assert got == payload
}

fn test_client_error_status_with_percent_message() {
	h := grpc_hdr({
		'content-type': 'application/grpc+proto'
		'grpc-status':  '3'
		'grpc-message': 'bad%20arg%3A%20id'
	})
	expect_status(200, h, [], .invalid_argument, 'bad arg: id')
}

fn test_client_missing_grpc_status() {
	h := grpc_hdr({
		'content-type': 'application/grpc+proto'
	})
	expect_status(200, h, [], .unknown, 'missing grpc-status')
}

// a non-numeric grpc-status must not read as 0 (which would mean OK)
fn test_client_malformed_grpc_status() {
	h := grpc_hdr({
		'content-type': 'application/grpc+proto'
		'grpc-status':  'abc'
	})
	expect_status(200, h, [], .unknown, 'malformed')
}

fn test_client_out_of_range_grpc_status() {
	h := grpc_hdr({
		'content-type': 'application/grpc+proto'
		'grpc-status':  '99'
	})
	expect_status(200, h, [], .unknown, 'invalid status code')
}

fn test_client_http_error_mapping() {
	expect_status(404, grpc_hdr({}), [], .unimplemented, 'HTTP 404')
	expect_status(503, grpc_hdr({}), [], .unavailable, 'HTTP 503')
	expect_status(418, grpc_hdr({}), [], .unknown, 'HTTP 418')
}

fn test_client_explicit_grpc_status_overrides_http_mapping() {
	h := grpc_hdr({
		'content-type': 'application/grpc+proto'
		'grpc-status':  '7'
		'grpc-message': 'permission%20denied'
	})
	for http_status in [401, 404, 503] {
		expect_status(http_status, h, [], .permission_denied, 'permission denied')
	}
	assert parse_unary_response(503, grpc_hdr(grpc_ok_hdr), encode_frame('ok'.bytes(), false))! == 'ok'.bytes()
}

fn test_client_malformed_grpc_status_does_not_use_http_mapping() {
	for grpc_status in ['', 'abc', '99'] {
		h := grpc_hdr({
			'content-type': 'application/grpc+proto'
			'grpc-status':  grpc_status
		})
		expect_status(503, h, [], .unknown, '')
	}
}

fn test_client_wrong_content_type() {
	h := grpc_hdr({
		'content-type': 'text/html'
		'grpc-status':  '0'
	})
	expect_status(200, h, [], .unknown, 'content-type')
}

fn test_client_multiple_frames_rejected() {
	mut body := encode_frame('a'.bytes(), false)
	body << encode_frame('b'.bytes(), false)
	expect_status(200, grpc_hdr(grpc_ok_hdr), body, .internal, 'expected 1')
}

fn test_client_compressed_frame_rejected() {
	body := encode_frame('a'.bytes(), true)
	expect_status(200, grpc_hdr(grpc_ok_hdr), body, .unimplemented, 'compressed')
}

fn test_client_percent_decodes_grpc_message() {
	assert percent_decode('plain') == 'plain'
	assert percent_decode('a%20b%3a%3b') == 'a b:;'
	assert percent_decode('bad%zz%2') == 'bad%zz%2'
	assert percent_decode('%F0%9F%9A%80') == '🚀'
}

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
