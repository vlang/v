module fasthttp

import strings

fn frame_fixture_bytes(request string) []u8 {
	// Borrow the string only for read-only checks while the source is in scope.
	return unsafe { request.str.vbytes(request.len) }
}

// Split-point fuzzing for the exact-length request framing layer: feed every
// growing prefix of a request and assert the framer says "incomplete" (-1) until
// the exact final byte, then reports exactly the message length. This is the
// contract the pipelining read loop relies on.

fn assert_frames_at(req []u8, expected_total int) {
	// Every strict prefix must be incomplete.
	for n in 1 .. req.len {
		got := frame_request_length_lim_idx(req[..n], 0, 0)
		assert got == -1, 'prefix of ${n}/${req.len} bytes should be incomplete, got ${got}'
	}
	// The full buffer must report exactly `expected_total`.
	full := frame_request_length_lim_idx(req, 0, 0)
	assert full == expected_total, 'full buffer should frame at ${expected_total}, got ${full}'
}

fn test_frame_simple_get() {
	req := frame_fixture_bytes('GET / HTTP/1.1\r\nHost: localhost\r\n\r\n')
	assert_frames_at(req, req.len)
}

fn test_frame_get_no_headers() {
	req := frame_fixture_bytes('GET / HTTP/1.1\r\n\r\n')
	assert_frames_at(req, req.len)
}

fn test_frame_post_with_content_length() {
	body := 'name=fasthttp&x=1'
	raw := 'POST /submit HTTP/1.1\r\nHost: localhost\r\nContent-Length: ${body.len}\r\n\r\n${body}'
	assert_frames_at(frame_fixture_bytes(raw), raw.len)
}

fn test_frame_body_larger_than_declared_still_frames_at_declared_end() {
	// Two pipelined POSTs: the first must frame exactly at the end of its declared
	// body, NOT swallow the second request's bytes.
	first := 'POST /a HTTP/1.1\r\nContent-Length: 3\r\n\r\nabc'
	second := 'GET /b HTTP/1.1\r\n\r\n'
	raw := first + second
	combined := frame_fixture_bytes(raw)
	first_len := first.len
	got := frame_request_length_lim_idx(combined, 0, 0)
	assert got == first_len, 'first pipelined request should frame at ${first_len}, got ${got}'
	// The remainder must frame as the second complete request.
	rest := combined[got..]
	got2 := frame_request_length_lim_idx(rest, 0, 0)
	assert got2 == second.len, 'second pipelined request should frame at ${second.len}, got ${got2}'
}

fn test_frame_pipelined_three_gets() {
	one := 'GET /1 HTTP/1.1\r\nHost: h\r\n\r\n'
	raw := one + one + one
	buf := frame_fixture_bytes(raw)
	mut pos := 0
	mut count := 0
	for pos < buf.len {
		n := frame_request_length_lim_idx(buf[pos..], 0, 0)
		assert n > 0, 'expected a complete request at offset ${pos}, got ${n}'
		assert n == one.len
		pos += n
		count++
	}
	assert count == 3
	assert pos == buf.len
}

fn test_frame_chunked_body() {
	// "Wikipedia" in chunks, terminated by a zero chunk.
	raw := 'POST /c HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n4\r\nWiki\r\n5\r\npedia\r\n0\r\n\r\n'
	assert_frames_at(frame_fixture_bytes(raw), raw.len)
}

fn test_frame_incomplete_returns_neg1() {
	// Header block not terminated yet.
	assert frame_request_length_lim_idx(frame_fixture_bytes('GET / HTTP/1.1\r\nHost: '), 0, 0) == -1
	// Content-Length declared but body not fully arrived.
	partial := frame_fixture_bytes('POST /a HTTP/1.1\r\nContent-Length: 10\r\n\r\nshort')
	assert frame_request_length_lim_idx(partial, 0, 0) == -1
}

fn test_frame_header_limit_431() {
	req := frame_fixture_bytes('GET / HTTP/1.1\r\nHost: localhost\r\n\r\n')
	// A tiny max_header must trip the 431 sentinel.
	assert frame_request_length_lim_idx(req, 8, 0) == frame_err_header
	mut got_code := 0
	frame_request_length_lim(req, 8, 0) or { got_code = err.code() }
	assert got_code == 431
}

fn test_frame_body_limit_413() {
	body := '0123456789'
	raw := 'POST /a HTTP/1.1\r\nContent-Length: ${body.len}\r\n\r\n${body}'
	req := frame_fixture_bytes(raw)
	// max_body smaller than the declared Content-Length trips 413 before buffering.
	assert frame_request_length_lim_idx(req, 0, 3) == frame_err_body
	mut got_code := 0
	frame_request_length_lim(req, 0, 3) or { got_code = err.code() }
	assert got_code == 413
}

fn test_frame_expected_total_hint() {
	body := 'hello world'
	raw := 'POST /a HTTP/1.1\r\nContent-Length: ${body.len}\r\n\r\n${body}'
	req := frame_fixture_bytes(raw)
	assert frame_expected_total(req) == req.len
	// Even with only the head present, the hint knows the final size.
	head_only := req[..req.len - body.len]
	assert frame_expected_total(head_only) == head_only.len + body.len
	// Chunked / bodyless requests are not pre-sizable.
	assert frame_expected_total(frame_fixture_bytes('GET / HTTP/1.1\r\n\r\n')) == -1
}

fn test_frame_head_len() {
	head := 'GET /x HTTP/1.1\r\nHost: h\r\n\r\n'
	req := head + 'BODYBYTES'
	assert frame_head_len(frame_fixture_bytes(req)) == head.len
	assert frame_head_len(frame_fixture_bytes('GET / HTTP/1.1\r\nHost: ')) == -1
}

fn test_frame_public_result_wrappers() {
	incomplete := 'GET / HTTP/1.1\r\nHost:'
	raw := incomplete + ' h\r\n\r\n'
	req := frame_fixture_bytes(raw)
	assert frame_request_length(req)! == req.len
	assert frame_request_length(req[..incomplete.len])! == -1
}

fn test_frame_content_length_overflow_rejected() {
	// A Content-Length beyond the active int width must be rejected (400), not
	// wrapped to a negative length that frames the request as body-less.
	raw := 'POST /a HTTP/1.1\r\nContent-Length: ' + max_int.str() + '0\r\n\r\n'
	req := frame_fixture_bytes(raw)
	assert frame_request_length_lim_idx(req, 0, 0) == frame_err_malformed
	mut code := 0
	frame_request_length_lim(req, 0, 0) or { code = err.code() }
	assert code == 400
}

fn test_frame_chunked_size_overflow_rejected() {
	// A hexadecimal size beyond the active int width must be rejected.
	req := 'POST /c HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n' + i64(max_int).hex() + '0\r\nx'
	assert frame_request_length_lim_idx(frame_fixture_bytes(req), 0, 0) == frame_err_malformed
}

fn test_frame_content_length_offset_overflow_rejected() {
	// The numeral itself fits, but adding the nonzero head offset does not.
	req := 'POST /a HTTP/1.1\r\nContent-Length: ' + max_int.str() + '\r\n\r\n'
	assert frame_request_length_lim_idx(frame_fixture_bytes(req), 0, 0) == frame_err_malformed
}

fn test_frame_chunk_offset_overflow_rejected() {
	// No enormous body is required: the declared size plus data_start overflows.
	req := 'POST /c HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n' + i64(max_int).hex() + '\r\n'
	assert frame_request_length_lim_idx(frame_fixture_bytes(req), 0, 0) == frame_err_malformed
}

fn test_frame_conflicting_content_lengths_rejected() {
	conflicting := frame_fixture_bytes('POST / HTTP/1.1\r\nContent-Length: 4\r\nContent-Length: 0\r\n\r\n')
	assert frame_request_length_lim_idx(conflicting, 0, 0) == frame_err_malformed
	identical := frame_fixture_bytes('POST / HTTP/1.1\r\nContent-Length: 4\r\nContent-Length: 4\r\n\r\ntest')
	assert frame_request_length_lim_idx(identical, 0, 0) == identical.len
}

fn test_frame_content_length_accepts_tab_ows_and_waits_for_body() {
	head := 'POST / HTTP/1.1\r\nContent-Length:\t5\r\n\r\n'
	raw := head + 'abcde'
	complete := frame_fixture_bytes(raw)
	partial := complete[..head.len + 3]
	assert frame_request_length_lim_idx(partial, 0, 0) == -1
	assert frame_request_length_lim_idx(complete, 0, 0) == complete.len
}

fn test_frame_malformed_content_length_rejected() {
	req := frame_fixture_bytes('POST / HTTP/1.1\r\nContent-Length: nope\r\n\r\n')
	assert frame_request_length_lim_idx(req, 0, 0) == frame_err_malformed
}

fn test_frame_transfer_encoding_uses_exact_final_token() {
	for raw in [
		'POST / HTTP/1.1\r\nTransfer-Encoding: xchunked\r\n\r\n',
		'POST / HTTP/1.1\r\nTransfer-Encoding: chunked, gzip\r\n\r\n',
		'POST / HTTP/1.1\r\nTransfer-Encoding: gzip\r\n\r\n',
	] {
		assert frame_request_length_lim_idx(frame_fixture_bytes(raw), 0, 0) == frame_err_malformed
	}
	valid := frame_fixture_bytes('POST / HTTP/1.1\r\nTransfer-Encoding: gzip, chunked\r\n\r\n0\r\n\r\n')
	assert frame_request_length_lim_idx(valid, 0, 0) == valid.len
}

fn test_frame_transfer_encoding_with_content_length_rejected() {
	req := frame_fixture_bytes('POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\nContent-Length: 5\r\n\r\n0\r\n\r\n')
	assert frame_request_length_lim_idx(req, 0, 0) == frame_err_malformed
	assert frame_expected_total(req) == -1
}

fn test_frame_empty_chunk_size_rejected() {
	req := frame_fixture_bytes('POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n\r\n0\r\n\r\n')
	assert frame_request_length_lim_idx(req, 0, 0) == frame_err_malformed
}

fn test_frame_chunk_data_requires_crlf() {
	req := frame_fixture_bytes('POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n4\r\nWikiXX0\r\n\r\n')
	assert frame_request_length_lim_idx(req, 0, 0) == frame_err_malformed
}

fn test_frame_chunk_body_limit_ignores_pipelined_suffix() {
	first := 'POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n1\r\nx\r\n0\r\n\r\n'
	second := 'GET /next HTTP/1.1\r\n\r\n'
	combined := first + second
	assert frame_request_length_lim_idx(frame_fixture_bytes(combined), 0, 1) == first.len
}

fn test_frame_head_limit_covers_request_line_and_final_blank_line() {
	unterminated := frame_fixture_bytes('GET /a-very-long-target-without-a-line-ending HTTP/1.1')
	assert frame_request_length_lim_idx(unterminated, 16, 0) == frame_err_header
	req := frame_fixture_bytes('GET / HTTP/1.1\r\nHost: h\r\n\r\n')
	assert frame_request_length_lim_idx(req, req.len - 1, 0) == frame_err_header
	assert frame_request_length_lim_idx(req, req.len, 0) == req.len
}

fn test_frame_chunked_with_trailers() {
	// A trailing header line after the terminating zero chunk must still frame.
	raw := 'POST /c HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n4\r\nWiki\r\n0\r\nX-Trailer: v\r\n\r\n'
	assert_frames_at(frame_fixture_bytes(raw), raw.len)
}

fn test_frame_bare_lf_content_length() {
	// Headers terminated with bare LF (no CR): Content-Length must be measured
	// correctly so the body is framed at its true end, not one byte short.
	body := 'abcdef'
	req := 'POST /a HTTP/1.1\nContent-Length: ${body.len}\n\n' + body
	assert frame_request_length_lim_idx(frame_fixture_bytes(req), 0, 0) == req.len
}

fn test_frame_content_length_trailing_ows() {
	// Trailing whitespace around a Content-Length value must be tolerated.
	body := 'hello'
	req := 'POST /a HTTP/1.1\r\nContent-Length: ${body.len}  \r\n\r\n${body}'
	assert frame_request_length_lim_idx(frame_fixture_bytes(req), 0, 0) == req.len
}

fn assert_request_field(req &HttpRequest, field Slice, expected string) {
	assert req.buffer[field.start..field.start + field.len] == frame_fixture_bytes(expected)
}

fn test_parse_http1_request_line_valid_request() {
	buffer := frame_fixture_bytes('GET /path/to/resource HTTP/1.1\r\n')
	mut req := HttpRequest{
		buffer: buffer
	}

	parse_http1_request_line(mut req) or { panic(err) }

	assert_request_field(req, req.method, 'GET')
	assert_request_field(req, req.path, '/path/to/resource')
	assert_request_field(req, req.version, 'HTTP/1.1')
}

fn test_parse_http1_request_line_invalid_request() {
	buffer := frame_fixture_bytes('INVALID REQUEST LINE')
	mut req := HttpRequest{
		buffer: buffer
	}

	mut has_error := false
	parse_http1_request_line(mut req) or {
		has_error = true
		assert err.msg() == 'Invalid HTTP request line: Missing CR'
	}
	assert has_error, 'Expected error for invalid request line'
}

fn test_decode_http_request_valid_request() {
	buffer := frame_fixture_bytes('POST /api/resource HTTP/1.0\r\n')
	req := decode_http_request(buffer) or { panic(err) }

	assert_request_field(req, req.method, 'POST')
	assert_request_field(req, req.path, '/api/resource')
	assert_request_field(req, req.version, 'HTTP/1.0')
}

fn test_decode_http_request_invalid_request() {
	buffer := frame_fixture_bytes('INVALID REQUEST LINE')

	mut has_error := false
	decode_http_request(buffer) or {
		has_error = true
		assert err.msg() == 'Invalid HTTP request line: Missing CR'
	}
	assert has_error, 'Expected error for invalid request'
}

fn test_decode_http_request_with_headers_and_body() {
	raw := 'POST /submit HTTP/1.1\r\n' + 'Host: localhost\r\n' + 'Content-Type: application/json\r\n' + 'Content-Length: 18\r\n' + '\r\n' + '{"status": "ok"}'

	buffer := frame_fixture_bytes(raw)
	req := decode_http_request(buffer) or { panic(err) }

	assert_request_field(req, req.method, 'POST')
	assert_request_field(req, req.path, '/submit')

	// Verify Header Fields block
	// Should contain everything between the first \r\n and the \r\n\r\n
	assert_request_field(req, req.header_fields, 'Host: localhost\r\nContent-Type: application/json\r\nContent-Length: 18')

	// Verify Body
	assert_request_field(req, req.body, '{"status": "ok"}')
}

fn test_decode_http_request_no_body() {
	// A GET request usually ends with \r\n\r\n and no body
	buffer := frame_fixture_bytes('GET /index.html HTTP/1.1\r\nUser-Agent: V\r\n\r\n')
	req := decode_http_request(buffer) or { panic(err) }

	assert_request_field(req, req.header_fields, 'User-Agent: V')
	assert req.body.len == 0
}

fn test_decode_http_request_uses_framer_offsets_for_bare_lf_headers() {
	buffer := frame_fixture_bytes('POST /mixed HTTP/1.1\r\nHost: example.com\nContent-Length: 4\n\ntest')
	req := decode_http_request(buffer) or { panic(err) }

	assert_request_field(req, req.header_fields, 'Host: example.com\nContent-Length: 4')
	assert_request_field(req, req.body, 'test')
}

fn test_decode_http_request_malformed_no_double_crlf() {
	// Request that never finishes headers
	buffer := frame_fixture_bytes('GET / HTTP/1.1\r\nHost: example.com\r\n')
	req := decode_http_request(buffer) or { panic(err) }

	// Based on our implementation, if no \r\n\r\n is found,
	// body should be empty and headers go to the end.
	assert req.body.len == 0
	assert req.header_fields.to_string(req.buffer) == 'Host: example.com'
}

fn test_has_complete_body_without_body() {
	buffer := 'GET / HTTP/1.1\r\nHost: example.com\r\n\r\n'
	assert has_complete_body(buffer.str, buffer.len)
}

fn test_has_complete_body_with_incomplete_content_length() {
	buffer := 'POST /upload HTTP/1.1\r\nHost: example.com\r\nContent-Length: 5\r\n\r\n123'
	assert !has_complete_body(buffer.str, buffer.len)
}

fn test_has_complete_body_with_complete_content_length() {
	buffer := 'POST /upload HTTP/1.1\r\nHost: example.com\r\nContent-Length: 5\r\n\r\n12345'
	assert has_complete_body(buffer.str, buffer.len)
}

fn test_has_complete_body_with_incomplete_chunked_body() {
	buffer :=
		'POST /upload HTTP/1.1\r\nHost: example.com\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nhello\r\n'
	assert !has_complete_body(buffer.str, buffer.len)
}

fn test_has_complete_body_with_complete_chunked_body() {
	buffer :=
		'POST /upload HTTP/1.1\r\nHost: example.com\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nhello\r\n0\r\n\r\n'
	assert has_complete_body(buffer.str, buffer.len)
}

fn test_has_complete_body_with_incomplete_chunk_data_containing_terminator_bytes() {
	buffer :=
		'POST /upload HTTP/1.1\r\nHost: example.com\r\nTransfer-Encoding: chunked\r\n\r\n20\r\nabc\r\n0\r\n\r\n'
	assert !has_complete_body(buffer.str, buffer.len)
}

fn test_has_complete_body_with_complete_chunk_data_containing_terminator_bytes() {
	buffer :=
		'POST /upload HTTP/1.1\r\nHost: example.com\r\nTransfer-Encoding: chunked\r\n\r\nd\r\nabc\r\n0\r\n\r\ndef\r\n0\r\n\r\n'
	assert has_complete_body(buffer.str, buffer.len)
}

// An empty host must keep the historical wildcard bind, so existing servers
// that never set a host stay reachable on every interface.
fn test_empty_host_binds_wildcard() {
	a6 := resolve_bind_addr('', .ip6, 8081) or {
		assert false, 'ip6 wildcard failed: ${err}'
		return
	}
	assert a6.family() == .ip6
	assert a6.str() == '[::]:8081'

	a4 := resolve_bind_addr('', .ip, 8082) or {
		assert false, 'ip wildcard failed: ${err}'
		return
	}
	assert a4.family() == .ip
	assert a4.str() == '0.0.0.0:8082'
}

// An IPv4 literal must bind that address only, even with the default
// family: .ip6 (the exact configuration from vlang/v issue #28119).
fn test_ipv4_literal_overrides_default_ip6_family() {
	a := resolve_bind_addr('127.0.0.1', .ip6, 8083) or {
		assert false, 'ipv4 literal failed: ${err}'
		return
	}
	assert a.family() == .ip
	assert a.str() == '127.0.0.1:8083'
	assert a.port()! == 8083
}

fn test_ipv4_literal_with_matching_family() {
	a := resolve_bind_addr('127.0.0.1', .ip, 8084) or {
		assert false, 'ipv4 literal failed: ${err}'
		return
	}
	assert a.family() == .ip
	assert a.str() == '127.0.0.1:8084'
}

// A bare IPv6 literal must be bracketed internally so the whole address is
// kept and it binds loopback IPv6 only.
fn test_ipv6_literal_binds_that_address() {
	a := resolve_bind_addr('::1', .ip6, 8085) or {
		assert false, 'ipv6 literal failed: ${err}'
		return
	}
	assert a.family() == .ip6
	assert a.str() == '[::1]:8085'
	assert a.port()! == 8085
}

fn test_unresolvable_host_errors() {
	if _ := resolve_bind_addr('definitely.not.a.real.host.invalid', .ip, 8086) {
		assert false, 'expected an error for an unresolvable host'
	}
}

// The startup "listening on ..." host must be a valid URL host component: the
// wildcard reflects the family that is actually bound, and IPv6 literals are
// bracketed.
fn test_listen_host_display() {
	assert listen_host_display('', .ip) == '0.0.0.0'
	assert listen_host_display('', .ip6) == '[::]'
	assert listen_host_display('127.0.0.1', .ip) == '127.0.0.1'
	assert listen_host_display('localhost', .ip6) == 'localhost'
	assert listen_host_display('::1', .ip6) == '[::1]'
	assert listen_host_display('[::1]', .ip6) == '[::1]'
}

fn unresolvable_host_handler(_ HttpRequest) !HttpResponse {
	return HttpResponse{
		content: 'HTTP/1.1 200 OK\r\nContent-Length: 0\r\n\r\n'.bytes()
	}
}

// run() must surface a bind-address resolution failure as an error instead of
// returning successfully with no listener (regression guard for the Linux path,
// which previously converted the failure to a bare success return).
fn test_run_errors_on_unresolvable_host() {
	mut server := new_server(ServerConfig{
		family:  .ip
		host:    'definitely.not.a.real.host.invalid'
		port:    0
		handler: unresolvable_host_handler
	}) or {
		assert false, 'new_server failed: ${err}'
		return
	}
	server.run() or {
		// Expected: resolution fails before any listener/worker is created.
		assert err.msg().len > 0
		return
	}
	assert false, 'run() should have returned an error for an unresolvable host'
}

fn test_parse_http1_request_line_edge_forms() ! {
	// Request line shorter than the minimum length.
	mut short_req := HttpRequest{
		buffer: frame_fixture_bytes('GET /')
	}
	if _ := parse_http1_request_line(mut short_req) {
		return error('expected too-short request line to fail')
	} else {
		assert err.msg() == 'Too short'
	}

	mut no_method := HttpRequest{
		buffer: frame_fixture_bytes('   / HTTP/1.1\r\n')
	}
	if _ := parse_http1_request_line(mut no_method) {
		return error('expected missing method to fail')
	} else {
		assert err.msg() == 'Invalid method'
	}

	mut no_path := HttpRequest{
		buffer: frame_fixture_bytes('GET          \r\n')
	}
	if _ := parse_http1_request_line(mut no_path) {
		return error('expected missing path to fail')
	} else {
		assert err.msg() == 'Missing path'
	}

	mut no_version := HttpRequest{
		buffer: frame_fixture_bytes('GET /          \r\n')
	}
	if _ := parse_http1_request_line(mut no_version) {
		return error('expected missing HTTP version to fail')
	} else {
		assert err.msg() == 'Missing HTTP version'
	}

	// HTTP/0.9-style request line with only method and path.
	mut path_only := HttpRequest{
		buffer: frame_fixture_bytes('GET /only/path\r\n')
	}
	next_pos := parse_http1_request_line(mut path_only)!
	assert next_pos == path_only.buffer.len
	assert_request_field(path_only, path_only.method, 'GET')
	assert_request_field(path_only, path_only.path, '/only/path')
	assert path_only.version.len == 0

	// Bare LF line ending is accepted without a preceding CR.
	mut lf_only := HttpRequest{
		buffer: frame_fixture_bytes('GET /lf HTTP/1.1\n')
	}
	assert parse_http1_request_line(mut lf_only)! == lf_only.buffer.len
	assert_request_field(lf_only, lf_only.path, '/lf')
	assert_request_field(lf_only, lf_only.version, 'HTTP/1.1')
}

fn test_chunked_hex_digit_value_uppercase_and_invalid() {
	assert chunked_hex_digit_value(`0`) == 0
	assert chunked_hex_digit_value(`9`) == 9
	assert chunked_hex_digit_value(`a`) == 10
	assert chunked_hex_digit_value(`f`) == 15
	assert chunked_hex_digit_value(`A`) == 10
	assert chunked_hex_digit_value(`F`) == 15
	assert chunked_hex_digit_value(`G`) == -1
	assert chunked_hex_digit_value(`g`) == -1
	assert chunked_hex_digit_value(`:`) == -1
}

fn test_frame_chunked_extensions_and_malformed_lines() {
	valid := frame_fixture_bytes('POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n4;foo=bar\r\nWiki\r\n0\r\n\r\n')
	assert frame_request_length_lim_idx(valid, 0, 0) == valid.len

	invalid := [
		// Size line starts with LF or uses bare LF without CR.
		'POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n\n',
		'POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n4\nWiki\r\n0\r\n\r\n',
		// Invalid hex size, missing digits, and control byte in extension.
		'POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\ng\r\nx\r\n0\r\n\r\n',
		'POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n;foo\r\nx\r\n0\r\n\r\n',
		'POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n4;foo\x01bar\r\nWiki\r\n0\r\n\r\n',
		// Trailer errors: bare LF, invalid header syntax.
		'POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n4\r\nWiki\r\n0\r\nX: y\n\r\n',
		'POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n4\r\nWiki\r\n0\r\nBad Trailer: v\r\n\r\n',
	]!
	for req in invalid {
		assert frame_request_length_lim_idx(frame_fixture_bytes(req), 0, 0) == frame_err_malformed, req
	}
}

fn test_frame_chunked_header_and_body_limits() {
	head := 'POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n'
	head_len := frame_head_len(frame_fixture_bytes(head))
	assert head_len > 0

	size_padding := strings.repeat(`x`, head_len)
	// A chunk size line longer than max_header hits the 431 sentinel.
	long_size := head + '4;' + size_padding + '\r\nWiki\r\n0\r\n\r\n'
	assert frame_request_length_lim_idx(frame_fixture_bytes(long_size), head_len, 0) == frame_err_header

	// A truncated chunk size line at the header cap hits 431, not -1.
	truncated := head + size_padding
	assert frame_request_length_lim_idx(frame_fixture_bytes(truncated), head_len, 0) == frame_err_header

	trailer_padding := strings.repeat(`y`, head_len)
	// A trailer line over max_header hits 431 as well.
	long_trailer := head + '0\r\nX: ' + trailer_padding + '\r\n\r\n'
	assert frame_request_length_lim_idx(frame_fixture_bytes(long_trailer), head_len, 0) == frame_err_header

	// An incomplete trailer line at the header cap also hits 431.
	truncated_trailer := head + '0\r\n' + trailer_padding
	assert frame_request_length_lim_idx(frame_fixture_bytes(truncated_trailer), head_len, 0) == frame_err_header

	// Chunk body over max_body reports 413 through the Result wrapper.
	chunked := frame_fixture_bytes('POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nhello\r\n0\r\n\r\n')
	assert frame_request_length_lim_idx(chunked, 0, 4) == frame_err_body
	mut code := 0
	frame_request_length_lim(chunked, 0, 4) or { code = err.code() }
	assert code == 413
}

fn test_request_head_validation_edge_cases() {
	malformed := [
		'GET / HTTP/1.1\r\nBad Header: x\r\n\r\n',
		'GET / HTTP/1.1\r\n: value\r\n\r\n',
		'GET / HTTP/1.1\r\nHost: bad\x01value\r\n\r\n',
		'GET / HTTP/1.1\r\nNoColon\r\n\r\n',
		'GET / HTTP/1.1\r\nHost: x\r\nContent-Length:   \r\n\r\n',
		'GET / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: \r\n\r\n',
		'GET / HTTP/1.1\r\nTransfer-Encoding: ,chunked\r\n\r\n0\r\n\r\n',
		'GET / HTTP/1.1\r\nTransfer-Encoding: gzip,\r\n\r\n0\r\n\r\n',
		'GET / HTTP/1.1\r\nTransfer-Encoding: chunked;foo=bar\r\n\r\n0\r\n\r\n',
		'GET / HTTP/1.1\r\nTransfer-Encoding: gzip ;\r\n\r\n0\r\n\r\n',
		'GET / HTTP/1.1\r\nTransfer-Encoding: gzip ; foo\x01bar, chunked\r\n\r\n0\r\n\r\n',
		'GET / HTTP/1.1\r\nTransfer-Encoding: gzip, chunked, gzip\r\n\r\n0\r\n\r\n',
	]!
	for req in malformed {
		assert frame_request_length_lim_idx(frame_fixture_bytes(req), 0, 0) == frame_err_malformed, req
	}

	// Parameters on non-chunked transfer codings are allowed when non-empty.
	params := frame_fixture_bytes('POST / HTTP/1.1\r\nTransfer-Encoding: gzip ; foo=bar, chunked\r\n\r\n0\r\n\r\n')
	assert frame_request_length_lim_idx(params, 0, 0) == params.len

	// A trailing CR waiting for the final LF is incomplete, or 431 at the cap.
	partial_cr := frame_fixture_bytes('GET / HTTP/1.1\r\nHost: h\r')
	assert frame_request_length_lim_idx(partial_cr, 0, 0) == -1
	assert frame_request_length_lim_idx(partial_cr, partial_cr.len, 0) == frame_err_header

	partial_header := frame_fixture_bytes('GET / HTTP/1.1\r\nHost: h')
	assert frame_request_length_lim_idx(partial_header, 0, 0) == -1
	assert frame_request_length_lim_idx(partial_header, partial_header.len, 0) == frame_err_header

	// Empty and header-incomplete inputs do not report a complete request.
	assert frame_request_length_lim_idx([]u8{}, 0, 0) == -1
	assert frame_expected_total([]u8{}) == -1
	assert frame_expected_total(frame_fixture_bytes('GET / HTTP/1.1\r\nHost:')) == -1

	// A huge Content-Length is not pre-sized by the hint.
	overflow := 'POST / HTTP/1.1\r\nContent-Length: ${max_int}\r\n\r\n'
	assert frame_expected_total(frame_fixture_bytes(overflow)) == -1
}

fn test_decode_http_request_malformed_framing_and_headerless() ! {
	bad := frame_fixture_bytes('GET / HTTP/1.1\r\nBad Header: x\r\n\r\n')
	if _ := decode_http_request(bad) {
		return error('expected malformed header framing to fail')
	} else {
		assert err.code() == 400
		assert err.msg() == 'malformed request framing'
	}

	// A request line with no header block is still decodable for callers that
	// only need method/path/version.
	headerless := decode_http_request(frame_fixture_bytes('GET / HTTP/1.1\r\n'))!
	assert_request_field(headerless, headerless.method, 'GET')
	assert_request_field(headerless, headerless.path, '/')
	assert_request_field(headerless, headerless.version, 'HTTP/1.1')
	assert headerless.header_fields.len == 0
	assert headerless.body.len == 0
}
