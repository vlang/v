import io
import net
import net.http
import time

enum RetryTransport {
	direct
	proxy
	pooled
	reused
}

fn retry_test_exchange(mut conn net.TcpConn, disconnect bool, proxy bool, warmup bool) !http.Request {
	defer { conn.close() or {} }
	conn.set_read_timeout(3 * time.second)
	conn.set_write_timeout(3 * time.second)
	mut reader := io.new_buffered_reader(reader: conn)
	if proxy {
		line := reader.read_line()!
		for reader.read_line()! != '' {
		}
		if line == 'GET /stop HTTP/1.1' {
			return http.Request{ url: '/stop' }
		}
		assert line.starts_with('CONNECT ')
		conn.write_string('HTTP/1.1 200 Connection Established\r\n\r\n')!
	}
	mut req := http.parse_request(mut reader)!
	if warmup {
		assert req.url == '/warmup'
		conn.write_string('HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok')!
		req = http.parse_request(mut reader)!
	}
	if req.url == '/stop' {
		return req
	}
	if disconnect {
		if req.method == .head {
			conn.write_string('HTTP/1.')!
		} else {
			conn.write_string('HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\no')!
		}
	} else {
		body := if req.method == .head { '' } else { 'ok' }
		conn.write_string('HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\n${body}')!
	}
	return req
}

fn retry_test_server(mut listener net.TcpListener, disconnect bool, transport RetryTransport, method http.Method, data string) !int {
	defer { listener.close() or {} }
	mut count := 0
	for {
		mut conn := listener.accept()!
		req := retry_test_exchange(mut conn, disconnect && count == 0, transport == .proxy,
			transport == .reused && count == 0)!
		if req.url == '/stop' {
			return count
		}
		assert req.method == method
		assert req.data == data
		count++
	}
	return count
}

fn check_http_retry(method http.Method, transport RetryTransport, budget int, disconnect bool, expected_count int, expected_success bool) ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	listener.set_accept_timeout(3 * time.second)
	addr := '127.0.0.1:${listener.addr()!.port()!}'
	proxy := if transport == .proxy {
		http.new_http_proxy('http://${addr}')!
	} else {
		unsafe { nil }
	}
	data := if method in [.post, .patch, .put] { 'payload' } else { '' }
	server := spawn retry_test_server(mut listener, disconnect, transport, method, data)
	if transport == .reused {
		warmup := http.get('http://${addr}/warmup')!
		assert warmup.status_code == 200
	}
	mut request_failed := false
	res := http.fetch(
		url:                      'http://${addr}/probe'
		method:                   method
		data:                     data
		proxy:                    proxy
		disable_connection_reuse: transport == .direct
		max_retries:              budget
		read_timeout:             3 * time.second
		write_timeout:            3 * time.second
	) or {
		request_failed = true
		http.Response{}
	}

	// Stop only after the client returns so every replay is counted.
	mut stop := net.dial_tcp(addr) or {
		server.wait()!
		return err
	}
	stop.set_write_timeout(3 * time.second)
	stop.write_string('GET /stop HTTP/1.1\r\nHost: localhost\r\n\r\n')!
	stop.close()!
	actual_count := server.wait()!
	assert actual_count == expected_count, '${method} (${transport})'
	assert request_failed != expected_success, '${method} (${transport})'
	if expected_success {
		assert res.status_code == 200
		assert res.body == if method == .head { '' } else { 'ok' }
	}
}

fn test_idempotent_methods_retry_after_response_disconnect() ! {
	for method in [http.Method.get, .head, .options, .trace] {
		check_http_retry(method, .direct, 5, true, 2, true)!
	}
	check_http_retry(.put, .proxy, 5, true, 2, true)!
	check_http_retry(.delete, .pooled, 5, true, 2, true)!
}

fn test_non_idempotent_methods_are_not_replayed_after_sending() ! {
	check_http_retry(.post, .direct, 5, true, 1, false)!
	check_http_retry(.patch, .proxy, 5, true, 1, false)!
	check_http_retry(.connect, .direct, 5, true, 1, false)!
	check_http_retry(.post, .pooled, 5, true, 1, false)!
}

fn test_zero_retry_budget_still_sends_initial_request() ! {
	check_http_retry(.get, .reused, 0, true, 1, false)!
	check_http_retry(.get, .direct, 0, true, 1, false)!
	check_http_retry(.get, .proxy, 0, false, 1, true)!
}

fn serve_redirect_response(mut conn net.TcpConn, status http.Status) {
	defer { conn.close() or {} }
	conn.set_read_timeout(5 * time.second)
	mut request := ''
	mut buf := []u8{len: 4096}
	for !request.contains('\r\n\r\n') {
		n := conn.read(mut buf) or { return }
		if n <= 0 { return }
		request += buf[..n].bytestr()
	}
	path := request.split(' ')[1]
	mut body := 'redirect body'
	mut code := int(status)
	mut location := ''
	if path == '/terminal' {
		code = 200
		body = 'terminal body'
	} else if path == '/empty' {
		location = 'Location: \r\n'
	} else if path == '/redirect' {
		location = 'Location: /terminal\r\n'
	}
	response := 'HTTP/1.1 ${code} Status\r\nContent-Length: ${body.len}\r\nConnection: close\r\n${location}\r\n${body}'
	conn.write(response.bytes()) or { panic(err) }
}

fn serve_redirect_fixture(mut listener net.TcpListener, status http.Status) {
	for _ in 0 .. 5 {
		mut conn := listener.accept() or { return }
		serve_redirect_response(mut conn, status)
	}
}

fn reject_unexpected_redirect(_req &http.Request, _n int, _url string) ! {
	return error('redirect callback called')
}

fn check_redirect_without_location_status(status http.Status) ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	listener.set_accept_timeout(5 * time.second)
	port := listener.addr()!.port()!
	t := spawn serve_redirect_fixture(mut listener, status)
	defer {
		listener.close() or {}
		t.wait()
	}
	for path in ['/missing', '/empty'] {
		req := http.Request{
			url:         'http://127.0.0.1:${port}${path}'
			on_redirect: reject_unexpected_redirect
		}
		res := req.do()!
		assert res.status() == status
		assert res.body == 'redirect body'
	}
	req := http.Request{
		url:         'http://127.0.0.1:${port}/redirect'
		on_redirect: reject_unexpected_redirect
	}
	if _ := req.do() {
		assert false, 'a real redirect must invoke the callback'
	} else {
		assert err.msg() == 'redirect callback called'
	}
	res := http.get('http://127.0.0.1:${port}/redirect')!
	assert res.status() == .ok
	assert res.body == 'terminal body'
}

fn test_redirect_without_location() ! {
	for status in [http.Status.moved_permanently, .found, .see_other, .temporary_redirect,
		.permanent_redirect] {
		check_redirect_without_location_status(status)!
	}
}
