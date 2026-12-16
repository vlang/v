module veb

import io
import net.http
import strings

fn test_request_head_byte_limit_maps_to_431() {
	assert request_read_error_response(http.RequestHeaderLimitError{}).status_code == 431
}

struct BodyFragmentReader {
	bytes       []u8
	step        int = 2
	zero_at_end bool
mut:
	pos                    int
	max_read_buffer_length int
}

fn (mut source BodyFragmentReader) read(mut buf []u8) !int {
	if buf.len > source.max_read_buffer_length {
		source.max_read_buffer_length = buf.len
	}
	if source.pos == source.bytes.len {
		if source.zero_at_end { return 0 }
		return io.Eof{}
	}
	mut count := source.step
	if count > buf.len { count = buf.len }
	if count > source.bytes.len - source.pos { count = source.bytes.len - source.pos }
	for i in 0 .. count { buf[i] = source.bytes[source.pos + i] }
	source.pos += count
	return count
}

fn parse_limited_body(framing string, body string, limit int, zero_at_end bool) !string {
	mut source := BodyFragmentReader{
		bytes:       ('PUT /upload HTTP/1.1\r\nHost: localhost\r\n' + framing + '\r\n\r\n' + body).bytes()
		zero_at_end: zero_at_end
	}
	mut reader := io.new_buffered_reader(reader: source, cap: 7)
	return read_request_from_buffered_reader(mut reader, limit)!.data
}

fn test_content_length_requires_complete_decimal_and_int_range() {
	for value in ['', '-1', '+1', '1x', '0x10', '1, 1', '9223372036854775808', '18446744073709551616'] {
		if _ := parse_limited_body('Content-Length: ' + value, '', 3, false) {
			assert false, 'accepted invalid Content-Length ' + value
		} else {
			assert request_read_error_response(err).status_code == 400
		}
	}
	assert parse_request_content_length('0003')! == 3
	assert parse_request_content_length(max_int.str())! == max_int
}

fn test_request_body_reads_use_a_bounded_temporary_buffer() {
	body_text := 'abcde'.repeat(request_body_read_buffer_size)
	mut source := BodyFragmentReader{
		bytes: body_text.bytes()
		step:  request_body_read_buffer_size / 2
	}
	mut body := strings.new_builder(0)
	mut read_buffer := []u8{}
	read_request_body_bytes(mut source, body_text.len, mut body, mut read_buffer)!
	assert body.str() == body_text
	assert source.max_read_buffer_length <= request_body_read_buffer_size

	mut incomplete_source := BodyFragmentReader{
		bytes: 'short'.bytes()
		step:  2
	}
	mut incomplete_body := strings.new_builder(0)
	mut incomplete_buffer := []u8{}
	read_request_body_bytes(mut incomplete_source, 1024 * 1024, mut incomplete_body,
		mut incomplete_buffer) or {
		assert err.msg() == 'unexpected end of request body'
		assert incomplete_source.max_read_buffer_length == request_body_read_buffer_size
		assert incomplete_body.len == 0
		return
	}
	assert false, 'accepted a truncated body'
}

fn test_content_length_limit_before_body_read_and_exact_fragmented_boundary() {
	assert parse_limited_body('Content-Length: 3', 'abc', 3, false)! == 'abc'
	assert parse_limited_body('Content-Length: 3', 'abc', 0, false)! == 'abc'
	if _ := parse_limited_body('Content-Length: 4', '', 3, false) {
		assert false
	} else {
		assert err is RequestBodyLimitError
		assert request_read_error_response(err).status_code == 413
		assert (request_read_error_response(err).header.get(.connection) or { '' }) == 'close'
	}
}

fn test_chunked_body_cumulative_limit_and_fragmented_trailers() {
	chunks := '2;tag=ok\r\nab\r\n1\r\nc\r\n0\r\nX-Test: yes\r\n\r\n'
	assert parse_limited_body('Transfer-Encoding: chunked', chunks, 3, false)! == 'abc'
	assert parse_limited_body('Transfer-Encoding: chunked', chunks, 0, false)! == 'abc'
	if _ := parse_limited_body('Transfer-Encoding: chunked', '2\r\nab\r\n2\r\n', 3, false) {
		assert false
	} else {
		assert err is RequestBodyLimitError
		assert request_read_error_response(err).status_code == 413
	}
}

fn test_chunk_size_rejects_prefixes_junk_and_overflow() {
	for value in ['+1', '-1', '1x', '0x1', '10000000000000000', '8000000000000000'] {
		if _ := parse_limited_body('Transfer-Encoding: chunked', value + '\r\n', 0, false) {
			assert false, 'accepted invalid chunk ' + value
		} else {
			assert request_read_error_response(err).status_code == 400
		}
	}
}

fn test_truncated_and_zero_progress_body_read_returns_error() {
	for zero_at_end in [false, true] {
		for fixture in ['Content-Length: 3\n:a', 'Transfer-Encoding: chunked\n:2\r\na',
			'Transfer-Encoding: chunked\n:1\r\na\r', 'Transfer-Encoding: chunked\n:1\r\naXX'] {
			parts := fixture.split('\n:')
			if _ := parse_limited_body(parts[0], parts[1], 3, zero_at_end) {
				assert false, 'accepted truncated/malformed body'
			} else {
				assert request_read_error_response(err).status_code == 400
			}
		}
	}
}

fn test_conflicting_lengths_cannot_hide_an_oversized_body() {
	for framing in ['Content-Length: 1\r\nContent-Length: 4', 'Content-Length: 1\r\nContent-Length: 4x',
		'Content-Length: 1\r\nTransfer-Encoding: chunked', 'Content-Length: 1\r\nTransfer-Encoding: gzip',
		'Content-Length: 1\r\nTransfer-Encoding: gzip\r\nTransfer-Encoding: chunked',
		'Transfer-Encoding: gzip\r\nContent-Length: 0',
		'Transfer-Encoding: gzip\r\nTransfer-Encoding: chunked\r\nContent-Length: 1'] {
		if _ := parse_limited_body(framing, 'a', 3, false) {
			assert false, 'accepted ambiguous request framing'
		} else {
			assert request_read_error_response(err).status_code == 400
		}
	}
	assert parse_limited_body('Content-Length: 3\r\nContent-Length: 3', 'abc', 3, false)! == 'abc'
}

// Reject oversized bodies with 413 before calling the handler.
struct LimitBodyApp {
	Middleware[LimitBodyContext]
}

struct LimitBodyContext {
	Context
}

@['/upload'; post]
fn (app &LimitBodyApp) upload(mut ctx LimitBodyContext) Result {
	return ctx.text('stored ${ctx.req.data.len} bytes')
}

@['/ping'; post]
fn (app &LimitBodyApp) ping(mut ctx LimitBodyContext) Result {
	return ctx.text('pong')
}

// limited_request posts one body through an app whose `/upload` route allows
// ten bytes.
fn limited_request(url string, body string) &Context {
	return request_with_limit(10, url, body)
}

// request_with_limit posts one body through an app whose `/upload` route allows
// `max_bytes` bytes.
fn request_with_limit(max_bytes int, url string, body string) &Context {
	mut app := LimitBodyApp{}
	app.route_use('/upload', body_limit[LimitBodyContext](max_bytes))
	return render_request[LimitBodyApp, LimitBodyContext](mut app, http.Request{
		method: .post
		url:    url
		data:   body
		header: http.new_header_from_map({
			http.CommonHeader.host:           'localhost'
			http.CommonHeader.content_type:   'text/plain'
			http.CommonHeader.content_length: '${body.len}'
		})
	}) or { panic(err) }
}

fn test_a_body_within_the_limit_reaches_the_handler() {
	ctx := limited_request('/upload', '12345')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'stored 5 bytes'
}

fn test_a_body_at_exactly_the_limit_reaches_the_handler() {
	ctx := limited_request('/upload', '1234567890')
	assert ctx.res.status_code == int(http.Status.ok)
}

fn test_a_body_past_the_limit_is_refused_with_413() {
	ctx := limited_request('/upload', '12345678901')
	assert ctx.res.status_code == int(http.Status.request_entity_too_large)
	assert ctx.res.body.contains('exceeds the limit of 10 bytes')
}

fn test_a_route_without_the_limit_is_unaffected() {
	// The same oversized body on an unprotected route answers normally: the
	// limit is per route, not global.
	ctx := limited_request('/ping', '12345678901')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'pong'
}

fn test_a_limit_of_zero_refuses_any_non_empty_body() {
	empty := request_with_limit(0, '/upload', '')
	assert empty.res.status_code == int(http.Status.ok)
	assert empty.res.body == 'stored 0 bytes'
	one_byte := request_with_limit(0, '/upload', '1')
	assert one_byte.res.status_code == int(http.Status.request_entity_too_large)
	assert one_byte.res.body == 'request body of 1 bytes exceeds the limit of 0 bytes'
}

fn test_http1_request_head_byte_limit_maps_to_431() {
	assert request_head_error_response(http.RequestHeaderLimitError{}).bytestr() == http_431_response.bytestr()
	assert request_head_error_response(http.HeaderLimitError{}).bytestr() == http_431_response.bytestr()
}

fn test_malformed_request_line_maps_to_400_with_body() {
	// An empty request target or a doubled space before the HTTP version is a
	// client error, so the raw response is a framed 400, never an empty 500.
	// See https://github.com/vlang/v/issues/32333.
	for head in ['GET  HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n',
		'GET /  HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n'] {
		http.parse_request_head_str(head) or {
			resp := http.parse_response(request_head_error_response(err).bytestr()) or {
				panic(err)
			}
			assert resp.status_code == int(http.Status.bad_request)
			assert resp.body == '400 Bad Request'
			assert resp.header.get(.content_length) or { '' } == resp.body.len.str()
			assert resp.header.get(.connection) or { '' } == 'close'
			continue
		}
		assert false, 'accepted malformed request head: ' + head
	}
}

fn test_listening_process_ids_from_lsof_output() {
	assert listening_process_ids_from_lsof_output('42\n123\n') == [42, 123]
	assert listening_process_ids_from_lsof_output('42\ninvalid\n0\n-1\n') == [42]
}
