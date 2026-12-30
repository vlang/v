module picoev

import net
import pico_http_parser
import time

struct RequestResult {
mut:
	calls   int
	headers int
	body    string
	failure string
}

fn capture_request(data voidptr, req pico_http_parser.Request, mut _ pico_http_parser.Response) {
	mut result := &RequestResult(data)
	result.calls++
	result.headers = req.num_headers
	result.body = req.body.clone()
}

fn capture_failure(data voidptr, _ pico_http_parser.Request, mut _ pico_http_parser.Response, err IError) {
	mut result := &RequestResult(data)
	result.failure = err.msg()
}

// Drive each read event synchronously so a would-block return separates the
// request fragments without racing a background server thread.
fn test_request_fragments_survive_read_events() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer {
		listener.close() or {}
	}
	port := listener.addr()!.port()!
	mut client := net.dial_tcp('127.0.0.1:${port}')!
	defer {
		client.close() or {}
	}
	mut server := listener.accept()!
	defer {
		server.close() or {}
	}
	fd := server.sock.handle
	assert fd >= 0 && fd < max_fds
	setup_sock(fd)!
	server.set_read_timeout(3 * time.second)
	mut result := &RequestResult{}
	size := 128
	mut buf := []u8{len: (fd + 1) * size + 1}
	mut out := []u8{len: (fd + 1) * size + 1}
	mut pv := &Picoev{
		cb:             capture_request
		error_callback: capture_failure
		user_data:      result
		max_headers:    2
		max_read:       size
		max_write:      size
		buf:            buf.data
		out:            out.data
	}
	mut buffered := 0
	for part in ['POST / H', 'TTP/1.1\r\nHost: test\r\nCon', 'tent-length: 5\r\n\r\n', 'hel'] {
		assert client.write_string(part)! == part.len
		buffered += part.len
		server.wait_for_read()!
		raw_callback(fd, picoev_read, pv)
		assert result.failure == ''
		assert result.calls == 0
		assert pv.idx[fd] == buffered
	}
	client.write_string('lo')!
	server.wait_for_read()!
	raw_callback(fd, picoev_read, pv)
	assert result.calls == 1
	assert result.headers == 2
	assert result.body == 'hello'
	assert pv.idx[fd] == 0

	client.write_string('GET / HTTP/1.1\r\nA: a\r\nB: b\r\nC: c\r\n\r\n')!
	server.wait_for_read()!
	raw_callback(fd, picoev_read, pv)
	assert result.failure == 'error parsing request: too many headers!'
	assert result.calls == 1
	assert pv.idx[fd] == 0
}

fn test_request_size_and_body_boundaries() ! {
	head := 'POST / HTTP/1.1\r\nContent-Length: 3\r\n\r\n'
	mut exact := pico_http_parser.Request{}
	assert request_complete(mut exact, head + 'abc', head.len + 3)!
	assert exact.body == 'abc'
	mut extra := pico_http_parser.Request{}
	assert request_complete(mut extra, head + 'abcxyz', head.len + 6)!
	assert extra.body == 'abc'
	for partial in ['GET / HTTP/1.1\r\nX: abc', head + 'ab'] {
		mut req := pico_http_parser.Request{}
		request_complete(mut req, partial, partial.len) or {
			assert err.msg() == 'RequestIsTooLongError'
			continue
		}
		assert false, 'accepted incomplete request at capacity'
	}
}
