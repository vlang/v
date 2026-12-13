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
		assert http.get('http://${addr}/warmup')!.status_code == 200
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
	assert server.wait()! == expected_count, '${method} (${transport})'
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
