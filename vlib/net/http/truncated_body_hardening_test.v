// A Content-Length body cut short by EOF, a read error or a zero-progress read
// must be rejected as a framing error instead of being delivered to the handler
// as a complete, NUL-padded body, and the connection must not be reused.
module http

import io
import net
import sync.stdatomic
import time

const short_body_atimeout = 500 * time.millisecond

struct ShortBodyTestReader {
	text        string
	fail_at_eof bool
	zero_at_eof bool
mut:
	position int
}

fn (mut source ShortBodyTestReader) read(mut buffer []u8) !int {
	if source.position >= source.text.len {
		if source.zero_at_eof {
			return 0
		}
		if source.fail_at_eof {
			return error('simulated read error')
		}
		return io.Eof{}
	}
	n := copy(mut buffer, source.text.bytes()[source.position..])
	source.position += n
	return n
}

fn parse_request_with_short_body_reader(raw string, fail_at_eof bool, zero_at_eof bool) !Request {
	mut reader := io.new_buffered_reader(
		reader: &ShortBodyTestReader{
			text:        raw
			fail_at_eof: fail_at_eof
			zero_at_eof: zero_at_eof
		}
	)
	return parse_request_with_body_limit(mut reader, 0)
}

fn test_truncated_content_length_body_is_rejected() {
	head := 'POST / HTTP/1.1\r\nContent-Length: 8\r\n\r\n'
	for mode in ['eof', 'read_error', 'zero_progress'] {
		if _ := parse_request_with_short_body_reader(head + 'abc', mode == 'read_error',
			mode == 'zero_progress') {
			assert false, '${mode}: accepted a truncated Content-Length body'
		} else {
			assert err is RequestFramingError, '${mode}: unexpected error: ${err}'
		}
	}
	complete := parse_request_with_short_body_reader(head + 'abcdefgh', false, false)!
	assert complete.data == 'abcdefgh'
}

struct ShortBodyCountingHandler {
mut:
	handled u64
}

fn (mut h ShortBodyCountingHandler) handle(req Request) Response {
	stdatomic.add_u64(&h.handled, 1)
	return Response{
		status_code: 200
		body:        'handled body=${req.data}'
	}
}

fn short_body_read_until_close(mut conn net.TcpConn) string {
	mut received := []u8{}
	mut buffer := []u8{len: 4096}
	for {
		n := conn.read(mut buffer) or { break }
		if n <= 0 {
			break
		}
		received << buffer[..n]
	}
	return received.bytestr()
}

fn short_body_exchange(payload string, handler Handler) !string {
	mut server := &Server{
		accept_timeout:       short_body_atimeout
		handler:              handler
		addr:                 ''
		show_startup_message: false
	}
	t := spawn server.listen_and_serve()
	server.wait_till_running() or { return error('server did not start: ${err}') }
	defer {
		server.close()
		t.wait()
	}
	mut conn := net.dial_tcp(server.addr)!
	defer {
		conn.close() or {}
	}
	conn.set_read_timeout(5 * time.second)
	conn.write(payload.bytes())!
	// Signal EOF mid-body so the server sees the short body immediately.
	net.shutdown(conn.sock.handle, how: .write)
	return short_body_read_until_close(mut conn)
}

fn test_truncated_request_body_is_not_delivered_and_connection_is_not_reused() {
	handler := &ShortBodyCountingHandler{}
	response := short_body_exchange('POST /echo HTTP/1.1\r\nHost: test\r\nContent-Length: 10\r\n\r\nabc',
		handler)!
	assert response.starts_with('HTTP/1.1 400 Bad Request'), response
	assert response.contains('Connection: close'), response
	assert response.split('HTTP/1.1 ').len == 2, response
	assert stdatomic.load_u64(&handler.handled) == 0
}
