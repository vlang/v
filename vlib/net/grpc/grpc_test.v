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
	payload := fixture_bytes('response bytes')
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

fn fixture_bytes(text string) []u8 {
	// Borrow only while the string is alive. Frame encoding and decoding copy payloads.
	return unsafe { text.str.vbytes(text.len) }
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
	ok := fixture_bytes('ok')
	assert parse_unary_response(503, grpc_hdr(grpc_ok_hdr), encode_frame(ok, false))! == ok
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
	mut body := encode_frame(fixture_bytes('a'), false)
	body << encode_frame(fixture_bytes('b'), false)
	expect_status(200, grpc_hdr(grpc_ok_hdr), body, .internal, 'expected 1')
}

fn test_client_compressed_frame_rejected() {
	body := encode_frame(fixture_bytes('a'), true)
	expect_status(200, grpc_hdr(grpc_ok_hdr), body, .unimplemented, 'compressed')
}

fn test_client_percent_decodes_grpc_message() {
	assert percent_decode('plain') == 'plain'
	assert percent_decode('a%20b%3a%3b') == 'a b:;'
	assert percent_decode('bad%zz%2') == 'bad%zz%2'
	assert percent_decode('%F0%9F%9A%80') == '🚀'
}

fn test_roundtrip() {
	payload := fixture_bytes('hello proto')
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
	framed := encode_frame(fixture_bytes('abcdef'), false)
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
	one := fixture_bytes('one')
	two := fixture_bytes('two')
	mut stream := []u8{cap: 3 * frame_header_len + one.len + two.len}
	stream << encode_frame(one, false)
	stream << encode_frame(two, true)
	stream << encode_frame([]u8{}, false)
	frames := decode_frames(stream)!
	assert frames.len == 3
	assert frames[0].payload == one
	assert frames[1].compressed
	assert frames[2].payload.len == 0
}

fn test_truncated_stream() {
	mut stream := encode_frame(fixture_bytes('one'), false)
	stream << encode_frame(fixture_bytes('two'), false)[..4]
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

// FakeService is a hand-rolled Connect Service: it echoes the body back for one
// path, mirrors request metadata for another, and fails in the various shapes a
// handler can fail in.
struct FakeService {
mut:
	last_codec Codec
}

fn (mut s FakeService) call(path string, codec Codec, body []u8, mut ctx ServerContext) !([]u8, bool) {
	s.last_codec = codec
	match path {
		'/t.Echo/Do' {
			return body, true
		}
		'/t.Echo/Meta' {
			// echo a request header into a response header + trailer, so
			// tests can exercise the ServerContext round-trip without a socket
			ctx.set_header('x-out', ctx.header('x-in'))
			ctx.set_trailer('x-tr', ctx.header('x-in'))
			return body, true
		}
		'/t.Echo/Detail' {
			return StatusError{
				status: Status{
					code:    .failed_precondition
					message: 'needs detail'
					details: [
						ErrorDetail{
							type_name: 'test.Detail'
							value:     [u8(1), 2, 3]
						},
					]
				}
			}
		}
		'/t.Echo/Boom' {
			return StatusError{
				status: Status{
					code:    .not_found
					message: 'nope'
				}
			}
		}
		'/t.Echo/Stop' {
			return StatusError{
				status: Status{
					code: .cancelled
				}
			}
		}
		'/t.Echo/Fail' {
			// a plain (non-StatusError) failure, e.g. a body that failed to decode
			return error('handler blew up')
		}
		else {
			return []u8{}, false
		}
	}
}

fn connect_post(mut s ConnectServer, path string, ct string, body string) http.Response {
	mut h := http.new_header()
	if ct != '' {
		h.add(.content_type, ct)
	}
	return s.handle(http.Request{
		method: .post
		url:    path
		data:   body
		header: h
	})
}

fn new_connect_test_server() ConnectServer {
	mut s := ConnectServer{}
	s.mount(FakeService{})
	return s
}

fn test_connect_proto_roundtrip() {
	mut s := new_connect_test_server()
	resp := connect_post(mut s, '/t.Echo/Do', 'application/proto', 'payload')
	assert resp.status_code == 200
	assert resp.body == 'payload'
	assert resp.header.get(.content_type) or { '' } == 'application/proto'
}

fn test_connect_json_codec_selected() {
	mut s := new_connect_test_server()
	resp := connect_post(mut s, '/t.Echo/Do', 'application/json; charset=utf-8', '{"a":1}')
	assert resp.status_code == 200
	assert resp.header.get(.content_type) or { '' } == 'application/json'
}

fn test_connect_status_error_mapping() {
	mut s := new_connect_test_server()
	resp := connect_post(mut s, '/t.Echo/Boom', 'application/proto', '')
	assert resp.status_code == 404
	assert resp.body.contains('"code":"not_found"')
	assert resp.body.contains('"message":"nope"')
	assert resp.header.get(.content_type) or { '' } == 'application/json'
}

fn test_connect_canceled_spelling_and_499() {
	mut s := new_connect_test_server()
	resp := connect_post(mut s, '/t.Echo/Stop', 'application/proto', '')
	assert resp.status_code == 499
	assert resp.body.contains('"code":"canceled"')
}

fn test_connect_unknown_procedure() {
	mut s := new_connect_test_server()
	resp := connect_post(mut s, '/t.Other/Nope', 'application/proto', '')
	// Connect maps a routing miss to HTTP 404 with the unimplemented code
	assert resp.status_code == 404
	assert resp.body.contains('unimplemented')
}

fn test_connect_non_post_rejected() {
	mut s := new_connect_test_server()
	resp := s.handle(http.Request{
		method: .get
		url:    '/t.Echo/Do'
	})
	assert resp.status_code == 405
}

fn test_connect_unsupported_codec() {
	mut s := new_connect_test_server()
	resp := connect_post(mut s, '/t.Echo/Do', 'text/xml', '<x/>')
	assert resp.status_code == 415
}

fn test_connect_compression_refused() {
	mut s := new_connect_test_server()
	mut h := http.new_header()
	h.add(.content_type, 'application/proto')
	h.add(.content_encoding, 'gzip')
	resp := s.handle(http.Request{
		method: .post
		url:    '/t.Echo/Do'
		data:   'x'
		header: h
	})
	assert resp.status_code == 501
	assert resp.body.contains('compression')
}

fn test_connect_non_status_error_becomes_internal() {
	mut s := new_connect_test_server()
	resp := connect_post(mut s, '/t.Echo/Fail', 'application/proto', '')
	assert resp.status_code == 500
	assert resp.body.contains('"code":"internal"')
	assert resp.body.contains('handler blew up')
}

fn test_connect_missing_content_type_rejected() {
	mut s := new_connect_test_server()
	resp := connect_post(mut s, '/t.Echo/Do', '', 'x')
	assert resp.status_code == 415
}

fn test_connect_identity_encoding_allowed() {
	mut s := new_connect_test_server()
	mut h := http.new_header()
	h.add(.content_type, 'application/proto')
	h.add(.content_encoding, 'identity')
	resp := s.handle(http.Request{
		method: .post
		url:    '/t.Echo/Do'
		data:   'ok'
		header: h
	})
	assert resp.status_code == 200
	assert resp.body == 'ok'
}

fn test_connect_query_string_stripped_from_path() {
	mut s := new_connect_test_server()
	resp := connect_post(mut s, '/t.Echo/Do?trace=1', 'application/proto', 'q')
	assert resp.status_code == 200
	assert resp.body == 'q'
}

// test_connect_error_code_table pins the full Connect error-code table
// (connectrpc.com/docs/protocol#error-codes) to both the HTTP status and the
// wire code name, for every gRPC code — the interop only exercises one, so
// these guard the other 16 without a socket.
fn test_connect_error_code_table() {
	cases := [
		Code.cancelled,
		.unknown,
		.invalid_argument,
		.deadline_exceeded,
		.not_found,
		.already_exists,
		.permission_denied,
		.resource_exhausted,
		.failed_precondition,
		.aborted,
		.out_of_range,
		.unimplemented,
		.internal,
		.unavailable,
		.data_loss,
		.unauthenticated,
	]
	want_status := {
		Code.cancelled:           499
		Code.unknown:             500
		Code.invalid_argument:    400
		Code.deadline_exceeded:   504
		Code.not_found:           404
		Code.already_exists:      409
		Code.permission_denied:   403
		Code.resource_exhausted:  429
		Code.failed_precondition: 400
		Code.aborted:             409
		Code.out_of_range:        400
		Code.unimplemented:       501
		Code.internal:            500
		Code.unavailable:         503
		Code.data_loss:           500
		Code.unauthenticated:     401
	}
	for c in cases {
		resp := connect_error_response(c, 'x', ServerContext{})
		assert resp.status_code == want_status[c], '${c}: got HTTP ${resp.status_code}'
		// cancelled is the one code whose wire name diverges from the enum
		// (US spelling)
		name := if c == .cancelled { 'canceled' } else { c.str() }
		assert resp.body.contains('"code":"${name}"'), '${c}: body ${resp.body}'
	}
}

fn test_connect_response_metadata_roundtrip() {
	mut s := new_connect_test_server()
	mut h := http.new_header()
	h.add(.content_type, 'application/proto')
	h.add_custom('x-in', 'hello') or {}
	resp := s.handle(http.Request{
		method: .post
		url:    '/t.Echo/Meta'
		data:   'body'
		header: h
	})
	assert resp.status_code == 200
	// leading metadata is a plain response header
	assert resp.header.get_custom('x-out', exact: true) or { '' } == 'hello'
	// trailing metadata rides as a Trailer--prefixed response header
	assert resp.header.get_custom('trailer-x-tr', exact: true) or { '' } == 'hello'
}

fn test_connect_request_metadata_preserves_mixed_case_value_order() {
	req := http.parse_request_str('POST /t.Echo/Meta HTTP/1.1\r\nContent-Type: application/proto\r\nX-In: first\r\nx-in: second\r\nX-In: third\r\nX-IN: fourth\r\nContent-Length: 4\r\n\r\nbody')!
	metadata := request_metadata(req.header)
	assert metadata['x-in'] == ['first', 'second', 'third', 'fourth']
	assert 'X-In' !in metadata
	assert 'X-IN' !in metadata
	mut s := new_connect_test_server()
	resp := s.handle(req)
	assert resp.status_code == 200
	assert (resp.header.get_custom('x-out') or { '' }) == 'first'
}

fn test_connect_error_details_serialized() {
	mut s := new_connect_test_server()
	resp := connect_post(mut s, '/t.Echo/Detail', 'application/proto', '')
	assert resp.status_code == 400
	assert resp.body.contains('"code":"failed_precondition"')
	assert resp.body.contains('"type":"test.Detail"')
	// base64 of [1, 2, 3] is AQID
	assert resp.body.contains('"value":"AQID"')
}

// EchoSvc is a hand-rolled GrpcService so the server can be driven without
// generated stubs: /echo.Echo/Ok echoes every request message back and stamps
// leading + trailing metadata; /echo.Echo/Fan turns one request into three
// responses (server-streaming shape); /echo.Echo/Boom fails with a unicode
// message; anything else is a routing miss.
struct EchoSvc {}

fn (mut e EchoSvc) grpc_call(path string, reqs [][]u8, mut ctx ServerContext) !([][]u8, bool) {
	match path {
		'/echo.Echo/Ok' {
			ctx.set_header('x-lead', 'L')
			ctx.set_trailer('x-trail', 'T')
			return reqs, true
		}
		'/echo.Echo/Fan' {
			return [reqs[0], reqs[0], reqs[0]], true
		}
		'/echo.Echo/Boom' {
			return StatusError{
				status: Status{
					code:    .invalid_argument
					message: 'nope 🚀'
				}
			}
		}
		'/echo.Echo/Deadline' {
			// hand the grpc-timeout header back as a response header, so the
			// test can assert what the client actually put on the wire
			ctx.set_header('x-seen-timeout', ctx.header('grpc-timeout'))
			ctx.set_header('x-seen-te', ctx.header('te'))
			return [reqs[0]], true
		}
		else {
			return [][]u8{}, false
		}
	}
}

const grpc_x_body = encode_frame(fixture_bytes('x'), false).bytestr()

fn grpc_framed_request(path string, body string) http.Request {
	mut h := http.new_header()
	h.add(.content_type, 'application/grpc+proto')
	return http.Request{
		method: .post
		url:    path
		header: h
		data:   body
	}
}

fn grpc_request(path string, payload []u8) http.Request {
	return grpc_framed_request(path, encode_frame(payload, false).bytestr())
}

fn grpc_request_multi(path string, payloads [][]u8) http.Request {
	mut size := frame_header_len * payloads.len
	for p in payloads {
		size += p.len
	}
	mut body := []u8{cap: size}
	for p in payloads {
		body << encode_frame(p, false)
	}
	return grpc_framed_request(path, body.bytestr())
}

fn new_grpc_test_server() GrpcServer {
	mut s := GrpcServer{}
	s.mount(EchoSvc{})
	return s
}

fn test_grpc_ok_frames_reply_and_sets_status_trailer() {
	mut s := new_grpc_test_server()
	msg := fixture_bytes('hello world')
	resp := s.handle(grpc_request('/echo.Echo/Ok', msg))

	assert resp.status_code == 200
	ct := resp.header.get(.content_type) or { '' }
	assert ct.starts_with('application/grpc')
	// body is exactly one uncompressed frame carrying the echoed payload
	frames := decode_frames(fixture_bytes(resp.body)) or { panic(err) }
	assert frames.len == 1
	assert !frames[0].compressed
	assert frames[0].payload == msg
	// grpc-status: 0 rides in the trailers
	assert (resp.trailers.get_custom('grpc-status') or { '' }) == '0'
}

fn test_grpc_metadata_leading_vs_trailing() {
	mut s := new_grpc_test_server()
	resp := s.handle(grpc_framed_request('/echo.Echo/Ok', grpc_x_body))
	// set_header -> leading response header; set_trailer -> real h2 trailer
	assert (resp.header.get_custom('x-lead') or { '' }) == 'L'
	assert (resp.trailers.get_custom('x-trail') or { '' }) == 'T'
}

fn test_grpc_server_streaming_fans_out_frames() {
	mut s := new_grpc_test_server()
	msg := fixture_bytes('tick')
	resp := s.handle(grpc_request('/echo.Echo/Fan', msg))
	assert resp.status_code == 200
	// one request -> three response frames, then grpc-status: 0
	frames := decode_frames(fixture_bytes(resp.body)) or { panic(err) }
	assert frames.len == 3
	for f in frames {
		assert f.payload == msg
	}
	assert (resp.trailers.get_custom('grpc-status') or { '' }) == '0'
}

fn test_grpc_client_streaming_reads_every_request_frame() {
	mut s := new_grpc_test_server()
	payloads := [fixture_bytes('a'), fixture_bytes('bb'), fixture_bytes('ccc')]
	resp := s.handle(grpc_request_multi('/echo.Echo/Ok', payloads))
	// server saw all three request messages (Ok echoes them straight back)
	frames := decode_frames(fixture_bytes(resp.body)) or { panic(err) }
	assert frames.len == 3
	assert frames[0].payload == fixture_bytes('a')
	assert frames[2].payload == fixture_bytes('ccc')
}

fn test_grpc_error_is_trailers_only_with_encoded_message() {
	mut s := new_grpc_test_server()
	resp := s.handle(grpc_framed_request('/echo.Echo/Boom', grpc_x_body))

	assert resp.status_code == 200 // gRPC failures are still HTTP 200
	assert resp.body == '' // no body -> Trailers-Only fold
	assert (resp.trailers.get_custom('grpc-status') or { '' }) == '3' // invalid_argument
	// unicode message round-trips through percent-encoding
	enc := resp.trailers.get_custom('grpc-message') or { '' }
	assert percent_decode(enc) == 'nope 🚀'
}

fn test_grpc_unknown_procedure_is_unimplemented() {
	mut s := new_grpc_test_server()
	resp := s.handle(grpc_framed_request('/echo.Echo/Missing', grpc_x_body))
	assert resp.status_code == 200
	assert (resp.trailers.get_custom('grpc-status') or { '' }) == '12' // unimplemented
}

fn test_grpc_rejects_non_grpc_content_type() {
	mut s := new_grpc_test_server()
	mut h := http.new_header()
	h.add(.content_type, 'application/json')
	req := http.Request{
		method: .post
		url:    '/echo.Echo/Ok'
		header: h
		data:   grpc_x_body
	}
	resp := s.handle(req)
	assert (resp.trailers.get_custom('grpc-status') or { '' }) == '13' // internal
}

fn test_grpc_rejects_non_post_method() {
	mut s := new_grpc_test_server()
	mut h := http.new_header()
	h.add(.content_type, 'application/grpc+proto')
	resp := s.handle(http.Request{
		method: .get
		url:    '/echo.Echo/Ok'
		header: h
	})
	assert (resp.trailers.get_custom('grpc-status') or { '' }) == '13' // internal
}

// a compressed request frame is a protocol-level rejection, not a crash
fn test_grpc_rejects_compressed_request() {
	mut s := new_grpc_test_server()
	mut h := http.new_header()
	h.add(.content_type, 'application/grpc+proto')
	h.add_custom('grpc-encoding', 'gzip')!
	resp := s.handle(http.Request{
		method: .post
		url:    '/echo.Echo/Ok'
		header: h
		data:   encode_frame(fixture_bytes('x'), true).bytestr()
	})
	assert (resp.trailers.get_custom('grpc-status') or { '' }) == '12' // unimplemented
	assert (resp.trailers.get_custom('grpc-message') or { '' }).contains('compressed')
	assert (resp.header.get_custom('grpc-accept-encoding') or { '' }) == 'identity'
}

// a truncated frame means the body ended mid-message: a decode failure, which
// the server reports as internal rather than routing it anywhere
fn test_grpc_rejects_truncated_request() {
	mut s := new_grpc_test_server()
	mut h := http.new_header()
	h.add(.content_type, 'application/grpc+proto')
	resp := s.handle(http.Request{
		method: .post
		url:    '/echo.Echo/Ok'
		header: h
		data:   'abc'
	})
	assert (resp.trailers.get_custom('grpc-status') or { '' }) == '13' // internal
}

// test_grpc_timeout_header_reaches_the_handler pins the two request headers
// gRPC requires of every call: `te: trailers`, and `grpc-timeout` when the
// caller set a deadline. Neither is observable without a socket to observe, so
// the handler echoes them back into the response headers instead.
fn test_grpc_timeout_header_reaches_the_handler() {
	mut s := new_grpc_test_server()
	mut h := http.new_header()
	h.add(.content_type, 'application/grpc+proto')
	h.add_custom('te', 'trailers') or {}
	h.add_custom('grpc-timeout', '150000000u') or {} // 150ms, per encode_grpc_timeout
	resp := s.handle(http.Request{
		method: .post
		url:    '/echo.Echo/Deadline'
		header: h
		data:   grpc_x_body
	})
	assert resp.status_code == 200
	assert (resp.header.get_custom('x-seen-timeout') or { '' }) == '150000000u'
	assert (resp.header.get_custom('x-seen-te') or { '' }) == 'trailers'
}
