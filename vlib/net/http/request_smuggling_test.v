// Tests for request body framing on the HTTP/1 server: chunked requests are
// decoded, and ambiguous or malformed framing is rejected with 400 without
// serving a smuggled follow-up request.
module http

import net
import time

const smuggling_atimeout = 500 * time.millisecond

@[params]
struct SmugglingExchangeConfig {
	half_close bool
}

struct SmugglingEchoHandler {}

fn (mut h SmugglingEchoHandler) handle(req Request) Response {
	return Response{
		status_code: 200
		body:        'handled ${req.method} ${req.url} body=${req.data}'
	}
}

// read_until_close drains a connection until the server closes it.
fn read_until_close(mut conn net.TcpConn) string {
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

// smuggling_exchange starts a server, sends one raw payload and returns
// everything the server wrote back before closing the connection.
fn smuggling_exchange(payload string, config SmugglingExchangeConfig) !string {
	mut server := &Server{
		accept_timeout:       smuggling_atimeout
		handler:              SmugglingEchoHandler{}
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
	if config.half_close {
		// Signal EOF to the server while still reading its response.
		net.shutdown(conn.sock.handle, how: .write)
	}
	return read_until_close(mut conn)
}

fn test_valid_chunked_request_body_is_decoded() {
	response := smuggling_exchange('POST /echo HTTP/1.1\r\nHost: test\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n' +
		'4\r\nWiki\r\n5\r\npedia\r\n0\r\n\r\n')!
	assert response.starts_with('HTTP/1.1 200'), response
	assert response.contains('body=Wikipedia'), response
}

fn test_chunk_extension_is_ignored() {
	response := smuggling_exchange('POST /echo HTTP/1.1\r\nHost: test\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n' +
		'5;name=value;other="quoted"\r\nhello\r\n0\r\nX-Trailer: yes\r\n\r\n')!
	assert response.starts_with('HTTP/1.1 200'), response
	assert response.contains('body=hello'), response
}

fn test_content_length_request_is_unchanged() {
	response := smuggling_exchange('POST /echo HTTP/1.1\r\nHost: test\r\nContent-Length: 5\r\nConnection: close\r\n\r\nhello')!
	assert response.starts_with('HTTP/1.1 200'), response
	assert response.contains('body=hello'), response
}

fn test_transfer_encoding_and_content_length_reject_smuggled_request() {
	response := smuggling_exchange('POST /one HTTP/1.1\r\nHost: test\r\nContent-Length: 0\r\nTransfer-Encoding: chunked\r\n\r\n' +
		'GET /smuggled HTTP/1.1\r\nHost: test\r\n\r\n')!
	assert response.starts_with('HTTP/1.1 400'), response
	// Exactly one response: the smuggled request must never be parsed.
	assert response.split('HTTP/1.1 ').len == 2, response
	assert !response.contains('/smuggled'), response
}

fn test_transfer_encoding_must_be_a_single_chunked_coding() {
	for value in ['gzip', 'chunked, gzip', 'gzip, chunked', 'chunked, chunked',
		'chunked\r\nTransfer-Encoding: chunked'] {
		response := smuggling_exchange('POST /echo HTTP/1.1\r\nHost: test\r\nTransfer-Encoding: ${value}\r\n\r\n0\r\n\r\n')!
		assert response.starts_with('HTTP/1.1 400'), '${value}: ${response}'
	}
}

fn test_invalid_chunk_size_is_rejected() {
	for size in ['zz', 'ffffffffffffffffffffff', ' 4', '4 ', '4;name=x\ry'] {
		response := smuggling_exchange('POST /echo HTTP/1.1\r\nHost: test\r\nTransfer-Encoding: chunked\r\n\r\n${size}\r\ndata\r\n0\r\n\r\n')!
		assert response.starts_with('HTTP/1.1 400'), '${size}: ${response}'
	}
}

fn test_truncated_chunked_body_is_rejected() {
	// The declared chunk is longer than what the peer sends before closing.
	response := smuggling_exchange('POST /echo HTTP/1.1\r\nHost: test\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nab',
		half_close: true
	)!
	assert response.starts_with('HTTP/1.1 400'), response
}

fn test_missing_chunk_crlf_is_rejected() {
	response := smuggling_exchange('POST /echo HTTP/1.1\r\nHost: test\r\nTransfer-Encoding: chunked\r\n\r\n3\r\nabcX',
		half_close: true
	)!
	assert response.starts_with('HTTP/1.1 400'), response
}

fn test_transfer_encoding_on_http_10_is_rejected() {
	// RFC 9112 6.1: HTTP/1.0 has no Transfer-Encoding, so its framing is faulty.
	response := smuggling_exchange('POST /echo HTTP/1.0\r\nHost: test\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\n')!
	assert response.starts_with('HTTP/1.1 400'), response
}

fn test_chunk_above_body_limit_is_rejected() {
	// 0x900000 is 9 MiB, above the server's default 8 MiB body limit.
	response := smuggling_exchange('POST /echo HTTP/1.1\r\nHost: test\r\nTransfer-Encoding: chunked\r\n\r\n900000\r\n')!
	assert response.starts_with('HTTP/1.1 413'), response
}
