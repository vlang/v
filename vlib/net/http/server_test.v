// vtest retry: 5
import log
import net
import net.http
import io
import time

const atimeout = 500 * time.millisecond

fn testsuite_begin() {
	log.info(@FN)
}

fn testsuite_end() {
	log.info(@FN)
}

fn test_server_stop() {
	log.warn('${@FN} started')
	defer {
		log.warn('${@FN} finished')
	}
	mut server := &http.Server{
		// Keep the idle accept poll longer than the 100ms call budget below.
		accept_timeout: 125 * time.millisecond
		addr:           '127.0.0.1:0'
		worker_num:     1
	}
	t := spawn server.listen_and_serve()
	server.wait_till_running(max_retries: 1000, retry_period_ms: 1)!
	mut watch := time.new_stopwatch()
	server.stop()
	assert server.status() == .stopped
	assert watch.elapsed() < 100 * time.millisecond
	t.wait()
	assert watch.elapsed() < 999 * time.millisecond
	assert server.status() == .closed
}

fn test_server_close() {
	log.warn('${@FN} started')
	defer {
		log.warn('${@FN} finished')
	}
	mut server := &http.Server{
		worker_num:           1
		accept_timeout:       atimeout
		handler:              MyHttpHandler{}
		show_startup_message: false
	}
	t := spawn server.listen_and_serve()
	server.wait_till_running(max_retries: 1000, retry_period_ms: 1)!
	mut watch := time.new_stopwatch()
	server.close()
	assert server.status() == .closed
	assert watch.elapsed() < 100 * time.millisecond
	t.wait()
	assert watch.elapsed() < 999 * time.millisecond
}

fn test_server_custom_listener() {
	log.warn('${@FN} started')
	defer {
		log.warn('${@FN} finished')
	}
	listener := net.listen_tcp(.ip6, ':0')!
	address := listener.addr()!.str()
	mut server := &http.Server{
		worker_num:           1
		accept_timeout:       atimeout
		listener:             listener
		show_startup_message: false
	}
	t := spawn server.listen_and_serve()
	server.wait_till_running(max_retries: 1000, retry_period_ms: 1)!
	assert server.addr == address
	mut watch := time.new_stopwatch()
	server.close()
	assert server.status() == .closed
	assert watch.elapsed() < 100 * time.millisecond
	t.wait()
	assert watch.elapsed() < 999 * time.millisecond
}

struct MyHttpHandler {
mut:
	counter    int
	oks        int
	not_founds int
	redirects  int
}

fn (mut handler MyHttpHandler) handle(req http.Request) http.Response {
	handler.counter++
	// eprintln('${time.now()} | counter: ${handler.counter} | ${req.method} ${req.url}\n${req.header}\n${req.data} - 200 OK\n')
	// Note: the response must not echo `req.header` wholesale — the request's
	// `Content-Length` (0 for GETs) would override the server's correct one,
	// yielding a malformed response whose declared length disagrees with its
	// body.
	mut r := http.Response{
		body: req.data + ', ${req.url}'
	}
	match req.url.all_before('?') {
		'/endpoint', '/another/endpoint' {
			r.set_status(.ok)
			handler.oks++
		}
		'/redirect_to_big' {
			r.header = http.new_header(key: .location, value: '/big')
			r.status_msg = 'Moved permanently'
			r.status_code = 301
			handler.redirects++
		}
		'/big' {
			r.body = 'xyz def '.repeat(5_000)
			r.set_status(.ok)
			handler.oks++
		}
		else {
			r.set_status(.not_found)
			handler.not_founds++
		}
	}

	r.set_version(req.version)
	return r
}

fn test_server_custom_handler() {
	log.warn('${@FN} started')
	defer {
		log.warn('${@FN} finished')
	}
	mut server := &http.Server{
		worker_num:     2
		accept_timeout: atimeout
		handler:        MyHttpHandler{}
		addr:           '127.0.0.1:0'
	}
	t := start_test_server(mut server)!
	x := http.fetch(url: 'http://${server.addr}/endpoint?abc=xyz', data: 'my data')!
	assert x.body == 'my data, /endpoint?abc=xyz'
	assert x.status_code == 200
	assert x.status_msg == 'OK'
	assert x.http_version == '1.1'
	y := http.fetch(url: 'http://${server.addr}/another/endpoint', data: 'abcde')!
	assert y.body == 'abcde, /another/endpoint'
	assert y.status_code == 200
	assert y.status_msg == 'OK'
	assert y.status() == .ok
	assert y.http_version == '1.1'

	http.fetch(url: 'http://${server.addr}/something/else')!

	big_url := 'http://${server.addr}/redirect_to_big'
	mut progress_calls := &ProgressCalls{}
	z := http.fetch(
		url:         big_url
		user_ptr:    progress_calls
		on_redirect: fn (req &http.Request, nredirects int, new_url string) ! {
			mut progress_calls := unsafe { &ProgressCalls(req.user_ptr) }
			eprintln('>>>>>>>> on_redirect, req.url: ${req.url} | new_url: ${new_url} | nredirects: ${nredirects}')
			progress_calls.redirected_to << new_url
		}
		on_progress: fn (req &http.Request, chunk []u8, read_so_far u64) ! {
			mut progress_calls := unsafe { &ProgressCalls(req.user_ptr) }
			eprintln('>>>>>>>> on_progress, req.url: ${req.url} | got chunk.len: ${chunk.len:5}, read_so_far: ${read_so_far:8}, chunk: ${chunk#[0..30].bytestr()}')
			progress_calls.chunks << chunk.clone()
			progress_calls.reads << read_so_far
		}
		on_finish:   fn (req &http.Request, final_size u64) ! {
			mut progress_calls := unsafe { &ProgressCalls(req.user_ptr) }
			eprintln('>>>>>>>> on_finish, req.url: ${req.url}, final_size: ${final_size}')
			progress_calls.finished_was_called = true
			progress_calls.final_size = final_size
		}
	)!
	assert z.status_code == 200
	assert z.body.starts_with('xyz')
	assert z.body.len > 10000
	assert progress_calls.final_size > 40_000
	assert progress_calls.finished_was_called
	assert progress_calls.chunks.len > 1
	assert progress_calls.reads.len > 1
	assert progress_calls.chunks[0].bytestr().starts_with('HTTP/1.1 301 Moved permanently')
	assert progress_calls.chunks[1].bytestr().starts_with('HTTP/1.1 200 OK')
	assert progress_calls.chunks.last().bytestr().contains('xyz def')
	assert progress_calls.redirected_to == ['http://${server.addr}/big']

	server.close()
	t.wait()

	if mut server.handler is MyHttpHandler {
		assert server.handler.counter == 5
		assert server.handler.oks == 3
		assert server.handler.not_founds == 1
		assert server.handler.redirects == 1
	} else {
		assert false, 'expected MyHttpHandler, got ${typeof(server.handler).name}'
	}
}

struct ProgressCalls {
mut:
	chunks              [][]u8
	reads               []u64
	finished_was_called bool
	redirected_to       []string
	final_size          u64
}

//

struct MyCountingHandler {
mut:
	counter int
}

fn (mut handler MyCountingHandler) handle(req http.Request) http.Response {
	handler.counter++
	mut r := http.Response{
		body:   req.data + ', ${req.url}, counter: ${handler.counter}'
		header: req.header
	}
	match req.url.all_before('?') {
		'/count' {
			r.set_status(.ok)
		}
		else {
			r.set_status(.not_found)
		}
	}

	r.set_version(req.version)
	return r
}

fn test_my_counting_handler_on_random_port() {
	log.warn('${@FN} started')
	defer {
		log.warn('${@FN} finished')
	}
	mut server := &http.Server{
		worker_num:           1
		pool_channel_slots:   1
		show_startup_message: false
		addr:                 ''
		accept_timeout:       atimeout
		handler:              MyCountingHandler{}
		on_running:           fn (mut server http.Server) {
			spawn fn (mut server http.Server) {
				log.warn('server started')
				url := 'http://${server.addr}/count'
				log.info('fetching from url: ${url}')
				for _ in 0 .. 5 {
					x := http.fetch(url: url, data: 'my data') or { panic(err) }
					log.info(x.body)
				}
				server.close()
				log.warn('server closed')
			}(mut server)
		}
	}
	server.listen_and_serve()
	if mut server.handler is MyCountingHandler {
		dump(server.handler.counter)
		assert server.handler.counter == 5
	}
	assert true
}

//

struct MyCustomHttpHostHandler {}

fn (mut handler MyCustomHttpHostHandler) handle(req http.Request) http.Response {
	dump(req.header)
	return http.Response{
		body: 'Host was: ${req.header.get(.host) or { '-' }}'
	}
}

fn test_host_header_sent_to_server() {
	log.warn('${@FN} started')
	defer { log.warn('${@FN} finished') }
	mut server := &http.Server{
		worker_num:         1
		pool_channel_slots: 1
		handler:            MyCustomHttpHostHandler{}
		addr:               '127.0.0.1:0'
		accept_timeout:     atimeout
	}
	t := start_test_server(mut server)!
	defer {
		server.close()
		t.wait()
	}
	dump(server.addr)
	x := http.get('http://${server.addr}/')!
	dump(x)
	assert x.status_code == 200
	assert x.status_msg == 'OK'
	assert x.body == 'Host was: ${server.addr}'
}

//

struct InvalidResponseHandler {}

fn (mut handler InvalidResponseHandler) handle(req http.Request) http.Response {
	return http.Response{
		header: http.new_header_from_map({
			http.CommonHeader.content_type: 'text/plain'
		})
	}
}

struct InvalidStatusCodeHandler {}

fn (mut handler InvalidStatusCodeHandler) handle(req http.Request) http.Response {
	return http.Response{
		body:        'broken status'
		status_code: 42
	}
}

fn start_test_server(mut server http.Server) !thread {
	ready := chan bool{}
	cancel := chan bool{cap: 1}
	server.on_running = fn [ready, cancel] (mut srv http.Server) {
		select {
			ready <- true {
			}
			_ := <-cancel {
				srv.stop()
			}
		}
	}
	t := spawn server.listen_and_serve()
	select {
		_ := <-ready {
		}
		time.second {
			// A late startup must stop from on_running before we join the thread.
			cancel <- true
			t.wait()
			return error('HTTP test server did not start')
		}
	}
	return t
}

fn test_server_normalizes_invalid_handler_response() {
	log.warn('${@FN} started')
	defer { log.warn('${@FN} finished') }
	mut server := &http.Server{
		worker_num:           1
		pool_channel_slots:   1
		accept_timeout:       atimeout
		handler:              InvalidResponseHandler{}
		addr:                 '127.0.0.1:0'
		show_startup_message: false
	}
	t := start_test_server(mut server)!

	mut conn := net.dial_tcp(server.addr)!
	defer { conn.close() or {} }
	conn.set_read_timeout(5 * time.second)
	conn.set_write_timeout(5 * time.second)

	request := 'GET / HTTP/1.1\r\nHost: ${server.addr}\r\nConnection: close\r\n\r\n'
	conn.write_string(request)!
	response := read_http_response(mut conn)!
	lines := response.split('\r\n')
	assert lines[0] == 'HTTP/1.1 200 OK'
	lower_response := response.to_lower_ascii()
	assert lower_response.contains('content-type: text/plain')
	assert lower_response.contains('content-length: 0')

	server.close()
	t.wait()
}

fn test_server_coerces_invalid_status_code_to_internal_server_error() {
	log.warn('${@FN} started')
	defer { log.warn('${@FN} finished') }
	mut server := &http.Server{
		worker_num:           1
		pool_channel_slots:   1
		accept_timeout:       atimeout
		handler:              InvalidStatusCodeHandler{}
		addr:                 '127.0.0.1:0'
		show_startup_message: false
	}
	t := start_test_server(mut server)!

	mut conn := net.dial_tcp(server.addr)!
	defer { conn.close() or {} }
	conn.set_read_timeout(5 * time.second)
	conn.set_write_timeout(5 * time.second)

	request := 'GET / HTTP/1.1\r\nHost: ${server.addr}\r\nConnection: close\r\n\r\n'
	conn.write_string(request)!
	response := read_http_response(mut conn)!
	lines := response.split('\r\n')
	assert lines[0] == 'HTTP/1.1 500 Internal Server Error'
	assert response.ends_with('broken status')

	server.close()
	t.wait()
}

//

struct RedirectMethodHandler {}

fn (mut handler RedirectMethodHandler) handle(req http.Request) http.Response {
	mut r := http.Response{}
	match req.url {
		'/redirect-301' {
			r.header = http.new_header(key: .location, value: '/expect-get')
			r.set_status(.moved_permanently)
		}
		'/redirect-302' {
			r.header = http.new_header(key: .location, value: '/expect-get')
			r.set_status(.found)
		}
		'/redirect-303' {
			r.header = http.new_header(key: .location, value: '/expect-get')
			r.set_status(.see_other)
		}
		'/redirect-307' {
			r.header = http.new_header(key: .location, value: '/expect-post')
			r.set_status(.temporary_redirect)
		}
		'/redirect-308' {
			r.header = http.new_header(key: .location, value: '/expect-post')
			r.set_status(.permanent_redirect)
		}
		'/expect-get' {
			if req.method == .get && req.data == '' {
				r.body = 'redirected-as-get'
				r.set_status(.ok)
			} else {
				r.body = 'expected GET without a body, got ${req.method} `${req.data}`'
				r.set_status(.method_not_allowed)
			}
		}
		'/expect-post' {
			if req.method == .post && req.data == 'payload' {
				r.body = 'preserved-post'
				r.set_status(.ok)
			} else {
				r.body = 'expected POST with payload, got ${req.method} `${req.data}`'
				r.set_status(.method_not_allowed)
			}
		}
		else {
			r.set_status(.not_found)
		}
	}

	r.set_version(req.version)
	return r
}

fn test_redirects_change_post_to_get_only_when_required() {
	log.warn('${@FN} started')
	defer { log.warn('${@FN} finished') }
	mut server := &http.Server{
		worker_num:           2
		accept_timeout:       atimeout
		handler:              RedirectMethodHandler{}
		addr:                 '127.0.0.1:0'
		show_startup_message: false
	}
	t := start_test_server(mut server)!

	for path in ['/redirect-301', '/redirect-302', '/redirect-303'] {
		resp := http.post('http://${server.addr}${path}', 'payload')!
		assert resp.status() == .ok
		assert resp.body == 'redirected-as-get'
	}

	for path in ['/redirect-307', '/redirect-308'] {
		resp := http.post('http://${server.addr}${path}', 'payload')!
		assert resp.status() == .ok
		assert resp.body == 'preserved-post'
	}

	server.close()
	t.wait()
}

//

struct KeepAliveHandler {
mut:
	request_count int
}

fn (mut handler KeepAliveHandler) handle(req http.Request) http.Response {
	handler.request_count++
	mut r := http.Response{
		body: 'request #${handler.request_count}: ${req.url}'
	}
	r.set_status(.ok)
	r.set_version(req.version)
	// Echo back the Connection header from the request if present
	if conn := req.header.get(.connection) {
		r.header.set(.connection, conn)
	}
	return r
}

fn test_server_keep_alive() {
	log.warn('${@FN} started')
	defer { log.warn('${@FN} finished') }
	mut server := &http.Server{
		worker_num:           1
		pool_channel_slots:   1
		accept_timeout:       atimeout
		handler:              KeepAliveHandler{}
		addr:                 '127.0.0.1:0'
		show_startup_message: false
	}
	t := start_test_server(mut server)!

	// Test keep-alive by sending multiple requests over a single TCP connection
	mut conn := net.dial_tcp(server.addr)!
	defer { conn.close() or {} }
	conn.set_read_timeout(5 * time.second)
	conn.set_write_timeout(5 * time.second)
	mut buf := []u8{len: 1024}

	// Send first request with Connection: keep-alive
	request1 := 'GET /test1 HTTP/1.1\r\nHost: ${server.addr}\r\nConnection: keep-alive\r\n\r\n'
	conn.write_string(request1)!
	mut resp1 := read_http_response_with_buffer(mut conn, mut buf)!
	log.info('Response 1: ${resp1}')
	assert resp1.contains('request #1')
	assert resp1.to_lower_ascii().contains('connection: keep-alive')

	// Send second request on the same connection
	request2 := 'GET /test2 HTTP/1.1\r\nHost: ${server.addr}\r\nConnection: keep-alive\r\n\r\n'
	conn.write_string(request2)!
	mut resp2 := read_http_response_with_buffer(mut conn, mut buf)!
	log.info('Response 2: ${resp2}')
	assert resp2.contains('request #2')
	assert resp2.to_lower_ascii().contains('connection: keep-alive')

	// Send third request with Connection: close to end the connection
	request3 := 'GET /test3 HTTP/1.1\r\nHost: ${server.addr}\r\nConnection: close\r\n\r\n'
	conn.write_string(request3)!
	mut resp3 := read_http_response_with_buffer(mut conn, mut buf)!
	log.info('Response 3: ${resp3}')
	assert resp3.contains('request #3')
	assert resp3.to_lower_ascii().contains('connection: close')

	server.close()
	t.wait()

	// Verify all 3 requests were handled
	if mut server.handler is KeepAliveHandler {
		assert server.handler.request_count == 3
	} else {
		assert false, 'expected KeepAliveHandler, got ${typeof(server.handler).name}'
	}
}

fn test_server_keep_alive_many_requests() {
	log.warn('${@FN} started')
	defer { log.warn('${@FN} finished') }
	total_requests := 64
	mut server := &http.Server{
		worker_num:              1
		pool_channel_slots:      1
		accept_timeout:          atimeout
		handler:                 KeepAliveHandler{}
		addr:                    '127.0.0.1:0'
		show_startup_message:    false
		max_keep_alive_requests: 0
	}
	t := start_test_server(mut server)!

	mut conn := net.dial_tcp(server.addr)!
	defer { conn.close() or {} }
	conn.set_read_timeout(5 * time.second)
	conn.set_write_timeout(5 * time.second)
	mut buf := []u8{len: 1024}

	for i in 0 .. total_requests {
		path := if i % 2 == 0 { '/left' } else { '/right' }
		request := 'GET ${path}?n=${i} HTTP/1.1\r\nHost: ${server.addr}\r\nConnection: keep-alive\r\n\r\n'
		conn.write_string(request)!
		resp := read_http_response_with_buffer(mut conn, mut buf)!
		assert resp.contains('request #${i + 1}')
		assert resp.contains(path)
		assert resp.to_lower_ascii().contains('connection: keep-alive')
	}

	request_done := 'GET /done HTTP/1.1\r\nHost: ${server.addr}\r\nConnection: close\r\n\r\n'
	conn.write_string(request_done)!
	resp_done := read_http_response_with_buffer(mut conn, mut buf)!
	assert resp_done.contains('request #${total_requests + 1}')
	assert resp_done.contains('/done')
	assert resp_done.to_lower_ascii().contains('connection: close')

	server.close()
	t.wait()
	if mut server.handler is KeepAliveHandler {
		assert server.handler.request_count == total_requests + 1
	} else {
		assert false, 'expected KeepAliveHandler, got ${typeof(server.handler).name}'
	}
}

const keep_alive_header_timeout = 60 * time.millisecond

fn test_server_max_keep_alive_requests() {
	log.warn('${@FN} started')
	defer { log.warn('${@FN} finished') }
	mut server := &http.Server{
		worker_num:              1
		pool_channel_slots:      1
		accept_timeout:          atimeout
		read_header_timeout:     keep_alive_header_timeout
		handler:                 DelayedRequestHeadDeadlineHandler{}
		addr:                    '127.0.0.1:0'
		show_startup_message:    false
		max_keep_alive_requests: 3 // Limit to 3 requests per connection
	}
	t := start_test_server(mut server)!

	// Test that connection closes after max_keep_alive_requests
	mut conn := net.dial_tcp(server.addr)!
	defer { conn.close() or {} }
	conn.set_read_timeout(5 * time.second)
	conn.set_write_timeout(5 * time.second)
	mut buf := []u8{len: 1024}

	// Send first request
	request1 := 'GET /test1 HTTP/1.1\r\nHost: ${server.addr}\r\nConnection: keep-alive\r\n\r\n'
	conn.write_string(request1)!
	mut resp1 := read_http_response_with_buffer(mut conn, mut buf)!
	log.info('Response 1: ${resp1}')
	assert resp1.contains('request #1')
	assert resp1.to_lower_ascii().contains('connection: keep-alive')

	// Send second request
	request2 := 'GET /test2 HTTP/1.1\r\nHost: ${server.addr}\r\nConnection: keep-alive\r\n\r\n'
	conn.write_string(request2)!
	mut resp2 := read_http_response_with_buffer(mut conn, mut buf)!
	log.info('Response 2: ${resp2}')
	assert resp2.contains('request #2')
	assert resp2.to_lower_ascii().contains('connection: keep-alive')

	// Send third request - should get Connection: close since max is reached
	request3 := 'GET /test3 HTTP/1.1\r\nHost: ${server.addr}\r\nConnection: keep-alive\r\n\r\n'
	conn.write_string(request3)!
	mut resp3 := read_http_response_with_buffer(mut conn, mut buf)!
	log.info('Response 3: ${resp3}')
	assert resp3.contains('request #3')
	assert resp3.to_lower_ascii().contains('connection: close'), 'Expected connection: close after max requests reached'

	server.close()
	t.wait()

	if mut server.handler is DelayedRequestHeadDeadlineHandler {
		assert server.handler.request_count == 3
	} else {
		assert false, 'expected DelayedRequestHeadDeadlineHandler, got ${typeof(server.handler).name}'
	}
}

struct DelayedRequestHeadDeadlineHandler {
mut:
	request_count int
}

fn (mut handler DelayedRequestHeadDeadlineHandler) handle(req http.Request) http.Response {
	handler.request_count++
	if handler.request_count == 1 {
		// The next request needs a fresh deadline after the first one expires.
		time.sleep(keep_alive_header_timeout + 10 * time.millisecond)
	}
	return http.Response{
		body: 'request #${handler.request_count}: ${req.url}'
	}
}

struct RequestBodyEchoHandler {}

fn (mut handler RequestBodyEchoHandler) handle(req http.Request) http.Response {
	return http.Response{
		body: req.data
	}
}

fn test_server_rejects_oversized_http1_body_before_handler() {
	mut server := &http.Server{
		accept_timeout:              atimeout
		read_timeout:                5 * time.second
		worker_num:                  1
		pool_channel_slots:          1
		max_http1_request_body_size: 4
		handler:                     RequestBodyEchoHandler{}
		addr:                        '127.0.0.1:0'
		show_startup_message:        false
	}
	t := start_test_server(mut server)!

	mut allowed_conn := net.dial_tcp(server.addr)!
	allowed_conn.set_read_timeout(5 * time.second)
	allowed_conn.write_string('POST / HTTP/1.1\r\nHost: localhost\r\nContent-Length: 4\r\nConnection: close\r\n\r\ntest')!
	allowed_response := read_http_response(mut allowed_conn)!
	assert allowed_response.starts_with('HTTP/1.1 200 OK\r\n')
	assert allowed_response.ends_with('test')
	allowed_conn.close() or {}

	mut oversized_conn := net.dial_tcp(server.addr)!
	oversized_conn.set_read_timeout(5 * time.second)
	oversized_conn.write_string('POST / HTTP/1.1\r\nHost: localhost\r\nContent-Length: 5\r\n\r\n')!
	oversized_response := read_http_response(mut oversized_conn)!
	assert oversized_response.starts_with('HTTP/1.1 413 Request Entity Too Large\r\n')
	lower_response := oversized_response.to_lower_ascii()
	assert lower_response.contains('content-length: 0\r\n')
	assert lower_response.contains('connection: close\r\n')
	mut extra := []u8{len: 1}
	if n := oversized_conn.read(mut extra) {
		assert n == 0, 'server kept an oversized request connection open'
	} else {
		assert err is io.Eof
	}
	oversized_conn.close() or {}

	mut malformed_conn := net.dial_tcp(server.addr)!
	malformed_conn.set_read_timeout(5 * time.second)
	malformed_conn.write_string('POST / HTTP/1.1\r\nHost: localhost\r\nContent-Length: -1\r\n\r\n')!
	malformed_response := read_http_response(mut malformed_conn)!
	assert malformed_response.starts_with('HTTP/1.1 400 Bad Request\r\n')
	assert malformed_response.to_lower_ascii().contains('connection: close\r\n')
	malformed_conn.close() or {}

	server.close()
	t.wait()
}

struct RequestHeadLimitHandler {}

fn (mut _ RequestHeadLimitHandler) handle(_ http.Request) http.Response {
	return http.Response{
		status_code: 200
		body:        'ok'
	}
}

fn drip_request_head(mut conn net.TcpConn, stop chan bool) {
	// Keep sending for twice the waiting client's one-second timeout.
	for _ in 0 .. 125 {
		select {
			_ := <-stop {
				return
			}
			16 * time.millisecond {
			}
		}
		conn.write_string('a') or { return }
	}
}

fn test_server_bounds_http1_request_head_size_and_duration() {
	mut server := &http.Server{
		accept_timeout:       atimeout
		read_timeout:         5 * time.second
		read_header_timeout:  100 * time.millisecond
		worker_num:           1
		pool_channel_slots:   1
		handler:              RequestHeadLimitHandler{}
		addr:                 '127.0.0.1:0'
		show_startup_message: false
	}
	t := start_test_server(mut server)!
	defer {
		server.close()
		t.wait()
	}

	mut oversized_conn := net.dial_tcp(server.addr)!
	oversized_conn.set_read_timeout(2 * time.second)
	oversized_conn.write_string('GET /' + 'a'.repeat(http.default_max_http1_request_head_size) + ' HTTP/1.1\r\n\r\n')!
	oversized_response := read_http_response(mut oversized_conn)!
	assert oversized_response.starts_with('HTTP/1.1 431 Request Header Fields Too Large\r\n')
	oversized_conn.close() or {}

	mut slow := net.dial_tcp(server.addr)!
	defer { slow.close() or {} }
	slow.write_string('GET / HTTP/1.1\r\nX-Slow: ')!
	stop := chan bool{cap: 1}
	drip := spawn drip_request_head(mut slow, stop)
	defer {
		stop <- true
		drip.wait()
	}
	// Both connections use one worker. The complete request can only get a
	// response once the server has stopped reading the slow header.
	mut legitimate_conn := net.dial_tcp(server.addr)!
	defer { legitimate_conn.close() or {} }
	legitimate_conn.set_read_timeout(1 * time.second)
	legitimate_conn.write_string('GET / HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n')!
	legitimate_response := read_http_response(mut legitimate_conn)!
	assert legitimate_response.starts_with('HTTP/1.1 200 OK\r\n')
	assert legitimate_response.ends_with('ok')
}

fn read_http_response(mut conn net.TcpConn) !string {
	mut buf := []u8{len: 1024}
	return read_http_response_with_buffer(mut conn, mut buf)
}

fn read_http_response_with_buffer(mut conn net.TcpConn, mut buf []u8) !string {
	mut response := []u8{}
	mut content_length := -1
	mut headers_end := -1

	for {
		n := conn.read(mut buf) or { break }
		if n <= 0 {
			break
		}
		response << buf[..n]

		// Check if we have received all headers
		response_str := response.bytestr()
		if headers_end == -1 {
			headers_end = response_str.index('\r\n\r\n') or { -1 }
			if headers_end != -1 {
				// Parse Content-Length from headers
				headers := response_str[..headers_end]
				for line in headers.split('\r\n') {
					if line.to_lower_ascii().starts_with('content-length:') {
						content_length = line.all_after(':').trim_space().int()
						break
					}
				}
			}
		}

		// Check if we have received the full response
		if headers_end != -1 && content_length >= 0 {
			body_start := headers_end + 4
			body_received := response.len - body_start
			if body_received >= content_length {
				return response_str
			}
		}
	}

	return response.bytestr()
}
