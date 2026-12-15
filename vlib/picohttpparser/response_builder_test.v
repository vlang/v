module picohttpparser

// Coverage for the response writer in response.c.v, which builds a response
// into a caller-supplied buffer. `end()` is not exercised here because it calls
// C.send on `fd`; see response_sigpipe_test.c.v for that path.

fn response_at(ptr &u8) Response {
	return Response{
		buf_start: ptr
		buf:       ptr
	}
}

fn response_with_date(ptr &u8, date_ptr &u8) Response {
	return Response{
		buf_start: ptr
		buf:       ptr
		date:      date_ptr
	}
}

fn written(mut r Response) string {
	n := int(i64(r.buf) - i64(r.buf_start))
	return unsafe { tos(r.buf_start, n) }
}

fn written_len(mut r Response) int {
	return int(i64(r.buf) - i64(r.buf_start))
}

pub fn test_response_writes_a_full_response() {
	mut buf := [512]u8{}
	mut r := response_at(unsafe { &buf[0] })
	r.http_ok()
	r.header('Content-Type', 'text/plain')
	r.body('hello')
	r.http_404()
	r.http_405()
	r.http_500()
	r.raw('RAW')

	assert written(mut r) == 'HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nContent-Length: 5\r\n\r\nhello' +
		'HTTP/1.1 404 Not Found\r\nContent-Length: 0\r\n\r\n' +
		'HTTP/1.1 405 Method Not Allowed\r\nContent-Length: 0\r\n\r\n' +
		'HTTP/1.1 500 Internal Server Error\r\nContent-Length: 0\r\n\r\n' + 'RAW', 'written: ${written(mut r)}'
	assert written_len(mut r) == 228, 'len ${written_len(mut r)}'
}

pub fn test_response_chains_and_writes_default_headers() {
	mut buf := [256]u8{}
	mut date := [40]u8{}
	for i in 0 .. 29 {
		date[i] = `7`
	}
	mut r := response_with_date(unsafe { &buf[0] }, unsafe { &date[0] })
	r.http_ok().header_server().content_type('application/json').html()
	r.header_date()

	assert written(mut r) == 'HTTP/1.1 200 OK\r\nServer: V\r\nContent-Type: application/json\r\nContent-Type: text/html\r\nDate: 77777777777777777777777777777\r\n', 'written: ${written(mut r)}'
	assert written_len(mut r) == 122, 'len ${written_len(mut r)}'
}

pub fn test_response_body_writes_the_content_length() {
	mut buf := [128]u8{}
	mut r := response_at(unsafe { &buf[0] })
	r.http_ok()
	r.body('1234567890')
	assert written(mut r) == 'HTTP/1.1 200 OK\r\nContent-Length: 10\r\n\r\n1234567890', 'written: ${written(mut r)}'

	// NOTE: body() appends to the same buffer, so a second call continues the
	// response and writes a fresh Content-Length for the new body.
	r.body('')
	assert written(mut r).ends_with('Content-Length: 0\r\n\r\n'), 'written: ${written(mut r)}'
}

pub fn test_response_content_type_helpers() {
	mut buf := [128]u8{}

	mut r1 := response_at(unsafe { &buf[0] })
	r1.html()
	assert written(mut r1) == 'Content-Type: text/html\r\n', 'written: ${written(mut r1)}'

	mut r2 := response_at(unsafe { &buf[0] })
	r2.plain()
	assert written(mut r2) == 'Content-Type: text/plain\r\n', 'written: ${written(mut r2)}'

	mut r3 := response_at(unsafe { &buf[0] })
	r3.json()
	assert written(mut r3) == 'Content-Type: application/json\r\n', 'written: ${written(mut r3)}'

	mut r4 := response_at(unsafe { &buf[0] })
	r4.content_type('image/png')
	assert written(mut r4) == 'Content-Type: image/png\r\n', 'written: ${written(mut r4)}'
}

pub fn test_response_header_with_empty_parts() {
	mut buf := [128]u8{}
	mut r := response_at(unsafe { &buf[0] })
	r.header('', '')
	r.header('X', '')
	r.header('', 'v')
	assert written(mut r) == ': \r\nX: \r\n: v\r\n', 'written: ${written(mut r)}'
}

pub fn test_response_status_helpers() {
	mut buf := [128]u8{}

	mut r := response_at(unsafe { &buf[0] })
	r.http_404()
	assert written(mut r) == 'HTTP/1.1 404 Not Found\r\nContent-Length: 0\r\n\r\n', 'written: ${written(mut r)}'
	assert written_len(mut r) == 45, 'len ${written_len(mut r)}'

	mut r2 := response_at(unsafe { &buf[0] })
	r2.http_405()
	assert written(mut r2) == 'HTTP/1.1 405 Method Not Allowed\r\nContent-Length: 0\r\n\r\n', 'written: ${written(mut r2)}'

	mut r3 := response_at(unsafe { &buf[0] })
	r3.http_500()
	assert written(mut r3) == 'HTTP/1.1 500 Internal Server Error\r\nContent-Length: 0\r\n\r\n', 'written: ${written(mut r3)}'
}

// Direct coverage for `Response.write_string`, the cursor primitive every other
// writer in `response.c.v` is built on. `response_builder_test.v` asserts the
// strings the helpers produce, which exercises `write_string` without asserting
// what it does to `buf` and `buf_start`; that is what this file pins down.

fn writer(buf &[128]u8) Response {
	return Response{
		buf_start: unsafe { &buf[0] }
		buf:       unsafe { &buf[0] }
	}
}

fn offset(mut r Response) int {
	return int(i64(r.buf) - i64(r.buf_start))
}

fn raw_bytes(mut r Response, n int) []u8 {
	mut out := []u8{cap: n}
	for i in 0 .. n {
		out << unsafe { *(r.buf_start + i) }
	}
	return out
}

fn test_write_string_appends_where_the_cursor_is() {
	mut heap_buf := [128]u8{}
	mut r := writer(&heap_buf)
	r.write_string('ab')
	r.write_string('cd')
	assert offset(mut r) == 4
	assert raw_bytes(mut r, 4) == [u8(`a`), `b`, `c`, `d`]
}

fn test_write_string_of_an_empty_string_copies_nothing() {
	mut heap_buf := [128]u8{}
	mut r := writer(&heap_buf)
	r.write_string('')
	assert offset(mut r) == 0
	// The buffer is untouched, so it still holds its zero fill.
	assert raw_bytes(mut r, 8) == [u8(0), 0, 0, 0, 0, 0, 0, 0]
}

fn test_write_string_does_not_move_buf_start() {
	mut heap_buf := [128]u8{}
	mut r := writer(&heap_buf)
	start := unsafe { &heap_buf[0] }
	r.write_string('GET / HTTP/1.1\r\n')
	assert offset(mut r) == 16
	assert unsafe { r.buf_start } == start
	// Every subsequent write still lands after the first one.
	r.write_string('Host: x\r\n')
	assert raw_bytes(mut r, 3) == [u8(`G`), `E`, `T`]
	assert offset(mut r) == 25
}

fn test_write_string_copies_bytes_not_just_printable_characters() {
	mut heap_buf := [128]u8{}
	mut r := writer(&heap_buf)
	// A backslash and a NUL are ordinary bytes as far as vmemcpy is concerned,
	// so the payload is built from bytes to get the NUL in at all.
	payload := [u8(`a`), `\\`, 0, `b`].bytestr()
	r.write_string(payload)
	assert offset(mut r) == 4
	bs := raw_bytes(mut r, 4)
	assert bs[0] == `a`
	assert bs[1] == `\\`
	assert bs[2] == 0
	assert bs[3] == `b`
	// NOTE: reading the buffer back through `tos` stops at the NUL, so the
	// string form is shorter than the offset. That is why the byte form is
	// asserted here.
	r.write_string('Z')
	assert offset(mut r) == 5
}

fn test_write_string_is_what_raw_writes() {
	mut heap_buf := [128]u8{}
	mut r := writer(&heap_buf)
	r.raw('HTTP/1.1 200 OK\r\n')
	assert offset(mut r) == 17
	// The cursor is now past the status line, and the bytes are the raw ones.
	// Index 8 is the space after the version, index 9 the first digit of 200.
	assert unsafe { *(r.buf_start + 8) } == ` `
	assert unsafe { *(r.buf_start + 9) } == `2`
	r.write_string('Tail')
	assert offset(mut r) == 21
	// The new write landed at the cursor, i.e. right after the raw response.
	assert unsafe { *(r.buf_start + 17) } == `T`
	assert unsafe { *(r.buf_start + 20) } == `l`
}
