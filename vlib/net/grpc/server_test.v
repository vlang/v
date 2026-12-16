module grpc

import net.http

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

fn grpc_request_multi(path string, payloads [][]u8) http.Request {
	mut h := http.new_header()
	h.add(.content_type, 'application/grpc+proto')
	mut body := []u8{}
	for p in payloads {
		body << encode_frame(p, false)
	}
	return http.Request{
		method: .post
		url:    path
		header: h
		data:   body.bytestr()
	}
}

fn grpc_request(path string, payload []u8) http.Request {
	return grpc_request_multi(path, [payload])
}

fn new_grpc_test_server() GrpcServer {
	mut s := GrpcServer{}
	s.mount(EchoSvc{})
	return s
}

fn test_grpc_ok_frames_reply_and_sets_status_trailer() {
	mut s := new_grpc_test_server()
	msg := 'hello world'.bytes()
	resp := s.handle(grpc_request('/echo.Echo/Ok', msg))

	assert resp.status_code == 200
	ct := resp.header.get(.content_type) or { '' }
	assert ct.starts_with('application/grpc')
	// body is exactly one uncompressed frame carrying the echoed payload
	frames := decode_frames(resp.body.bytes()) or { panic(err) }
	assert frames.len == 1
	assert !frames[0].compressed
	assert frames[0].payload == msg
	// grpc-status: 0 rides in the trailers
	assert (resp.trailers.get_custom('grpc-status') or { '' }) == '0'
}

fn test_grpc_metadata_leading_vs_trailing() {
	mut s := new_grpc_test_server()
	resp := s.handle(grpc_request('/echo.Echo/Ok', 'x'.bytes()))
	// set_header -> leading response header; set_trailer -> real h2 trailer
	assert (resp.header.get_custom('x-lead') or { '' }) == 'L'
	assert (resp.trailers.get_custom('x-trail') or { '' }) == 'T'
}

fn test_grpc_server_streaming_fans_out_frames() {
	mut s := new_grpc_test_server()
	msg := 'tick'.bytes()
	resp := s.handle(grpc_request('/echo.Echo/Fan', msg))
	assert resp.status_code == 200
	// one request -> three response frames, then grpc-status: 0
	frames := decode_frames(resp.body.bytes()) or { panic(err) }
	assert frames.len == 3
	for f in frames {
		assert f.payload == msg
	}
	assert (resp.trailers.get_custom('grpc-status') or { '' }) == '0'
}

fn test_grpc_client_streaming_reads_every_request_frame() {
	mut s := new_grpc_test_server()
	payloads := ['a'.bytes(), 'bb'.bytes(), 'ccc'.bytes()]
	resp := s.handle(grpc_request_multi('/echo.Echo/Ok', payloads))
	// server saw all three request messages (Ok echoes them straight back)
	frames := decode_frames(resp.body.bytes()) or { panic(err) }
	assert frames.len == 3
	assert frames[0].payload == 'a'.bytes()
	assert frames[2].payload == 'ccc'.bytes()
}

fn test_grpc_error_is_trailers_only_with_encoded_message() {
	mut s := new_grpc_test_server()
	resp := s.handle(grpc_request('/echo.Echo/Boom', 'x'.bytes()))

	assert resp.status_code == 200 // gRPC failures are still HTTP 200
	assert resp.body == '' // no body -> Trailers-Only fold
	assert (resp.trailers.get_custom('grpc-status') or { '' }) == '3' // invalid_argument
	// unicode message round-trips through percent-encoding
	enc := resp.trailers.get_custom('grpc-message') or { '' }
	assert percent_decode(enc) == 'nope 🚀'
}

fn test_grpc_unknown_procedure_is_unimplemented() {
	mut s := new_grpc_test_server()
	resp := s.handle(grpc_request('/echo.Echo/Missing', 'x'.bytes()))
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
		data:   encode_frame('x'.bytes(), false).bytestr()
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
	resp := s.handle(http.Request{
		method: .post
		url:    '/echo.Echo/Ok'
		header: h
		data:   encode_frame('x'.bytes(), true).bytestr()
	})
	assert (resp.trailers.get_custom('grpc-status') or { '' }) == '12' // unimplemented
	assert (resp.trailers.get_custom('grpc-message') or { '' }).contains('compressed')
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
		data:   encode_frame('x'.bytes(), false).bytestr()
	})
	assert resp.status_code == 200
	assert (resp.header.get_custom('x-seen-timeout') or { '' }) == '150000000u'
	assert (resp.header.get_custom('x-seen-te') or { '' }) == 'trailers'
}
