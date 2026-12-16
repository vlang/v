module http

import net
import time
import compress.gzip
import net.urllib
import os

fn assert_restart_test_server_bound(server &Server) {
	assert server.status() == .running
	assert server.addr.starts_with('127.0.0.1:')
	assert !server.addr.ends_with(':0')
	assert server.listener.addr() or { panic(err) }.str() == server.addr
}

fn stop_restart_test_server(mut server Server) {
	assert_restart_test_server_bound(server)
	server.stop()
}

fn close_restart_test_server(mut server Server) {
	assert_restart_test_server_bound(server)
	server.close()
}

fn test_server_can_restart_after_stop() {
	mut server := &Server{
		addr:                 '127.0.0.1:0'
		worker_num:           1
		accept_timeout:       10 * time.millisecond
		show_startup_message: false
		on_running:           stop_restart_test_server
	}
	for _ in 0 .. 3 {
		server.listen_and_serve()
		assert server.status() == .closed
	}
}

fn test_server_can_restart_after_close() {
	mut server := &Server{
		addr:                 '127.0.0.1:0'
		worker_num:           1
		accept_timeout:       10 * time.millisecond
		show_startup_message: false
		on_running:           close_restart_test_server
	}
	for _ in 0 .. 3 {
		server.listen_and_serve()
		assert server.status() == .closed
	}
}

fn test_server_can_restart_after_closing_an_explicit_listener() {
	listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	mut server := &Server{
		listener:             listener
		worker_num:           1
		accept_timeout:       10 * time.millisecond
		show_startup_message: false
		on_running:           close_restart_test_server
	}
	for _ in 0 .. 3 {
		server.listen_and_serve()
		assert server.status() == .closed
	}
}

// shutdown_block_handler holds the only worker inside handle until the test
// releases it, so later connections stay queued in the worker channel.
struct ShutdownBlockHandler {
mut:
	started chan int
	release chan int
}

fn (mut h ShutdownBlockHandler) handle(_ Request) Response {
	h.started <- 1
	select {
		_ := <-h.release {
		}
		// Bound the wait, so a regression fails instead of hanging.
		2 * time.second {
		}
	}
	return Response{
		status_code:  200
		status_msg:   'OK'
		body:         'served'
		http_version: '1.1'
	}
}

fn read_response_headers(mut conn net.TcpConn) !string {
	mut buf := []u8{len: 4096}
	mut out := []u8{}
	for {
		n := conn.read(mut buf)!
		if n <= 0 {
			break
		}
		out << buf[..n]
		if out.bytestr().contains('\r\n\r\n') {
			break
		}
	}
	return out.bytestr()
}

// test_shutdown_closes_queued_connection_without_serving is a regression test
// for teardown that only aborted connections already registered: a connection
// accepted and queued while the worker was busy was picked up after shutdown's
// abort snapshot and served anyway.
fn test_shutdown_closes_queued_connection_without_serving() ! {
	mut handler := ShutdownBlockHandler{
		started: chan int{cap: 8}
		release: chan int{cap: 8}
	}
	mut server := &Server{
		addr:                 '127.0.0.1:0'
		handler:              handler
		worker_num:           1
		accept_timeout:       50 * time.millisecond
		read_timeout:         5 * time.second
		read_header_timeout:  5 * time.second
		show_startup_message: false
	}
	listen_thread := spawn server.listen_and_serve()
	server.wait_till_running()!
	defer {
		server.shutdown()
		listen_thread.wait()
	}
	addr := server.addr
	// The only worker is busy in the handler, so the second connection
	// cannot be served and stays queued in the worker channel.
	mut first := net.dial_tcp(addr)!
	defer {
		first.close() or {}
	}
	first.set_read_timeout(5 * time.second)
	first.write_string('GET /first HTTP/1.1\r\nHost: ${addr}\r\nConnection: keep-alive\r\n\r\n')!
	_ := <-handler.started
	mut queued := net.dial_tcp(addr)!
	defer {
		queued.close() or {}
	}
	queued.set_read_timeout(2 * time.second)
	queued.write_string('GET /queued HTTP/1.1\r\nHost: ${addr}\r\nConnection: close\r\n\r\n')!
	// The accept loop is a tight loop, so the second connection is accepted
	// and queued behind the busy worker long before this. The assertions
	// below hold even if it is still in the listener backlog, but the delay
	// makes the queued path the normal one.
	time.sleep(100 * time.millisecond)
	handler.release <- 1
	server.shutdown()
	assert server.status() == .closed
	assert server.active_conns.len == 0
	mut buf := []u8{len: 4096}
	mut text := ''
	for {
		n := queued.read(mut buf) or { 0 }
		if n <= 0 {
			break
		}
		text += buf[..n].bytestr()
	}
	assert !text.contains('200 OK'), 'queued connection was served: ${text}'
}

// test_shutdown_returns_promptly_with_blocked_enqueue is a regression test for
// shutdown serializing with a blocking channel push: with a full queue and a
// worker parked in a keep-alive read, shutdown must not wait for the accept
// loop, and must not let a queued connection block it in a read.
fn test_shutdown_returns_promptly_with_blocked_enqueue() ! {
	mut handler := ShutdownBlockHandler{
		started: chan int{cap: 8}
		release: chan int{cap: 8}
	}
	mut server := &Server{
		addr:                 '127.0.0.1:0'
		handler:              handler
		worker_num:           1
		pool_channel_slots:   1
		accept_timeout:       50 * time.millisecond
		read_timeout:         5 * time.second
		read_header_timeout:  5 * time.second
		show_startup_message: false
	}
	listen_thread := spawn server.listen_and_serve()
	server.wait_till_running()!
	defer {
		listen_thread.wait()
	}
	addr := server.addr
	// Serve one keep-alive request; the worker then parks reading it again.
	mut first := net.dial_tcp(addr)!
	defer {
		first.close() or {}
	}
	first.set_read_timeout(5 * time.second)
	first.write_string('GET /first HTTP/1.1\r\nHost: ${addr}\r\nConnection: keep-alive\r\n\r\n')!
	_ := <-handler.started
	handler.release <- 1
	read_response_headers(mut first)!
	// Fill the one-slot queue; the worker is still parked in the read.
	mut queued := net.dial_tcp(addr)!
	defer {
		queued.close() or {}
	}
	// The accept loop is a tight loop: the connection is accepted and fills
	// the one-slot queue while the worker is parked in the keep-alive read.
	time.sleep(100 * time.millisecond)
	// A third connection leaves the accept loop waiting for a free slot.
	mut blocked := net.dial_tcp(addr)!
	defer {
		blocked.close() or {}
	}
	time.sleep(100 * time.millisecond)
	watch := time.new_stopwatch()
	server.shutdown()
	elapsed := watch.elapsed()
	assert server.status() == .closed
	assert elapsed < 2 * time.second, 'shutdown took ${elapsed} with a blocked enqueue'
}

// Tests for Request.remote_addr, the address of the peer that sent a request
// (the equivalent of Go's http.Request.RemoteAddr), and for the legacy
// `Remote-Addr` header the V server mirrors it into.

const ratimeout = 500 * time.millisecond

struct RemoteAddrHandler {}

fn (mut h RemoteAddrHandler) handle(req Request) Response {
	return Response{
		status_code: 200
		body:        '${req.remote_addr}|${req.remote_ip()}|${req.header.get_custom('Remote-Addr') or { '<none>' }}'
	}
}

fn start_remote_addr_server() !(&Server, thread) {
	ready := chan bool{cap: 1}
	mut server := &Server{
		worker_num:           1
		accept_timeout:       ratimeout
		handler:              RemoteAddrHandler{}
		addr:                 ''
		show_startup_message: false
		on_running:           fn [ready] (mut server Server) {
			ready <- true
		}
	}
	t := spawn server.listen_and_serve()
	select {
		_ := <-ready {
		}
		time.second {
			server.close()
			return error('remote address test server did not start')
		}
	}
	return server, t
}

// raw_request writes `head` verbatim to a fresh connection to `addr` and
// returns the response body. Going through a raw socket rather than
// http.fetch is what lets a test send header names the client would
// normally never produce.
fn raw_request(addr string, head string) !string {
	mut conn := net.dial_tcp(addr)!
	defer {
		conn.close() or {}
	}
	conn.set_read_timeout(5 * time.second)
	conn.set_write_timeout(5 * time.second)
	conn.write_string(head)!
	mut raw := []u8{}
	for {
		mut tmp := []u8{len: 4096}
		n := conn.read(mut tmp) or { break }
		if n <= 0 {
			break
		}
		raw << tmp[..n]
	}
	text := raw.bytestr()
	return text.all_after('\r\n\r\n')
}

// test_remote_addr_is_the_peer_address checks that a handler sees the client's
// real ip:port, that remote_ip() drops the port, and that the historical
// `Remote-Addr` header still carries the bare ip.
fn test_remote_addr_is_the_peer_address() {
	mut server, t := start_remote_addr_server()!
	defer {
		server.close()
		t.wait()
	}

	body := raw_request(server.addr, 'GET / HTTP/1.1\r\nHost: ${server.addr}\r\nConnection: close\r\n\r\n')!
	parts := body.split('|')
	assert parts.len == 3
	// remote_addr keeps the port, like Go's RemoteAddr.
	assert parts[0].starts_with('127.0.0.1:')
	assert parts[0].all_after('127.0.0.1:').int() > 0
	assert parts[1] == '127.0.0.1'
	assert parts[2] == '127.0.0.1'
}

// test_remote_addr_cannot_be_spoofed_by_a_client_header is the security case:
// header lookups return the first match, so a client that sends its own
// Remote-Addr must not be able to place it ahead of the server's. Both the
// canonical and a lowercase spelling are checked, since header names are
// case-insensitive on the wire.
fn test_remote_addr_cannot_be_spoofed_by_a_client_header() {
	mut server, t := start_remote_addr_server()!
	defer {
		server.close()
		t.wait()
	}

	for spelling in ['Remote-Addr', 'remote-addr', 'REMOTE-ADDR'] {
		body := raw_request(server.addr, 'GET / HTTP/1.1\r\nHost: ${server.addr}\r\n${spelling}: 6.6.6.6\r\nConnection: close\r\n\r\n')!
		parts := body.split('|')
		assert parts.len == 3
		assert parts[0].starts_with('127.0.0.1:'), 'spoofed via ${spelling}: ${parts[0]}'
		assert parts[1] == '127.0.0.1', 'spoofed via ${spelling}: ${parts[1]}'
		assert parts[2] == '127.0.0.1', 'spoofed via ${spelling}: ${parts[2]}'
	}
}

// test_remote_addr_survives_a_full_header_table pins the fallback: the header
// array is a fixed 50 entries, so a request that fills it leaves no room for
// the mirrored `Remote-Addr`. The field must still be set (and adding it must
// not index past the end of the array).
fn test_remote_addr_survives_a_full_header_table() {
	mut server, t := start_remote_addr_server()!
	defer {
		server.close()
		t.wait()
	}

	mut head := 'GET / HTTP/1.1\r\nHost: ${server.addr}\r\nConnection: close\r\n'
	for i in 0 .. max_headers - 2 {
		head += 'X-Filler-${i}: v\r\n'
	}
	head += '\r\n'
	body := raw_request(server.addr, head)!
	parts := body.split('|')
	assert parts.len == 3
	assert parts[0].starts_with('127.0.0.1:')
	assert parts[1] == '127.0.0.1'
}

// test_remote_addr_is_empty_for_client_requests documents that the field is
// server-side only: a request you build to send with the client has none.
fn test_remote_addr_is_empty_for_client_requests() {
	req := Request{
		url: 'http://example.com/'
	}
	assert req.remote_addr == ''
	assert req.remote_ip() == ''
}

fn test_remote_ip_strips_the_port_of_an_ipv6_address() {
	mut req := Request{}
	req.set_remote_addr('[::1]:40000')
	assert req.remote_addr == '[::1]:40000'
	assert req.remote_ip() == '::1'
	assert req.header.get_custom('Remote-Addr')? == '::1'
}

fn test_remote_ip_leaves_an_address_without_a_port_alone() {
	assert strip_addr_port('') == ''
	assert strip_addr_port('127.0.0.1') == '127.0.0.1'
	assert strip_addr_port('127.0.0.1:8080') == '127.0.0.1'
	assert strip_addr_port('::1') == '::1'
	assert strip_addr_port('[::1]:8080') == '::1'
}

// test_remote_ip_keeps_the_ipv6_zone covers scoped (link-local) peers. The RFC
// 4007 zone belongs to the address, not to the port, so dropping the port must
// not take it with it: two peers reached over different interfaces can share an
// address and are told apart only by the zone, which is also what makes the
// address dialable again.
fn test_remote_ip_keeps_the_ipv6_zone() {
	mut req := Request{}
	req.set_remote_addr('[fe80::1%3]:40000')
	assert req.remote_addr == '[fe80::1%3]:40000'
	assert req.remote_ip() == 'fe80::1%3'
	assert req.header.get_custom('Remote-Addr')? == 'fe80::1%3'

	assert strip_addr_port('[fe80::1%3]:8080') == 'fe80::1%3'
	assert strip_addr_port('fe80::1%3') == 'fe80::1%3'
}

// test_set_remote_addr_replaces_every_client_copy covers remove_custom_all's
// contract directly: every casing goes, and no empty placeholder is left for
// get_custom to return ahead of the real value.
fn test_set_remote_addr_replaces_every_client_copy() {
	mut req := Request{}
	req.header.add_custom('Remote-Addr', '6.6.6.6')!
	req.header.add_custom('X-Keep', 'me')!
	req.header.add_custom('remote-addr', '7.7.7.7')!
	req.set_remote_addr('10.0.0.5:1234')
	assert req.header.custom_values('Remote-Addr') == ['10.0.0.5']
	assert req.header.get_custom('Remote-Addr')? == '10.0.0.5'
	assert req.header.get_custom('X-Keep')? == 'me'
}

// test_reset_clears_remote_addr pins reset()'s contract for the new field: it
// runs the @[manualfree] cleanup and then restores defaults, so the address of
// the previous peer must not survive into the reused request.
fn test_reset_clears_remote_addr() {
	mut req := Request{}
	req.set_remote_addr('10.0.0.5:1234')
	assert req.remote_addr == '10.0.0.5:1234'
	assert req.header.get_custom('Remote-Addr')? == '10.0.0.5'

	req.reset()
	assert req.remote_addr == ''
	assert req.remote_ip() == ''
	assert req.header.get_custom('Remote-Addr') == none
}

// test_reset_with_remote_addr_sharing_the_header_buffer covers the aliasing case
// the cleanup has to survive: strip_addr_port returns its argument untouched
// when there is no port, so `remote_addr` and the mirrored `Remote-Addr` header
// value are then the *same* allocation. free() must release it once -- that is
// what the freed_ptrs map is for -- rather than twice. A heap string is required
// here; a literal would make string.free() a no-op and prove nothing.
fn test_reset_with_remote_addr_sharing_the_header_buffer() {
	heap_addr := '10.0.0' + '.5'
	mut req := Request{}
	req.set_remote_addr(heap_addr)
	assert req.remote_addr == '10.0.0.5'
	assert req.header.get_custom('Remote-Addr')? == '10.0.0.5'

	req.reset()
	assert req.remote_addr == ''
}

// These tests cover RFC 7230 §3.3.3 / RFC 9112 §6.2: HEAD responses, and
// 1xx/204/304 status responses, must not carry a body. Before the fix, the
// receive loop in `receive_all_data_from_cb_in_builder` waited for
// `Content-Length` body bytes that the server never sends, then surfaced
// either `response body ended early` (when the connection closed) or a
// read timeout (when the server kept the socket open).

const head_resp = 'HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nContent-Length: 1234\r\nConnection: close\r\n\r\n'

const status_204_resp = 'HTTP/1.1 204 No Content\r\nContent-Length: 5\r\nConnection: close\r\n\r\n'

const status_304_resp = 'HTTP/1.1 304 Not Modified\r\nContent-Length: 100\r\nConnection: close\r\n\r\n'

fn serve_once(mut listener net.TcpListener, response string) {
	mut conn := listener.accept() or { return }
	defer {
		conn.close() or {}
	}
	mut buf := []u8{len: 4096}
	for {
		n := conn.read(mut buf) or { return }
		if n <= 0 {
			return
		}
		if buf[..n].bytestr().contains('\r\n\r\n') {
			break
		}
	}
	conn.write(response.bytes()) or {}
}

fn start_server(response string) !int {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	addr := listener.addr()!
	port := addr.port()!
	spawn fn [mut listener, response] () {
		serve_once(mut listener, response)
	}()
	return port
}

fn test_head_does_not_wait_for_body_when_content_length_is_set() {
	port := start_server(head_resp) or {
		assert false, 'failed to start server: ${err}'
		return
	}
	resp := head('http://127.0.0.1:${port}/') or {
		assert false, 'HEAD should not error, got: ${err}'
		return
	}
	assert resp.status_code == 200
	assert resp.body == ''
	cl := resp.header.get(.content_length) or { '' }
	assert cl == '1234', 'Content-Length header should still be exposed to the caller'
}

fn test_get_204_no_content_does_not_wait_for_body() {
	port := start_server(status_204_resp) or {
		assert false, 'failed to start server: ${err}'
		return
	}
	resp := get('http://127.0.0.1:${port}/') or {
		assert false, 'GET 204 should not error, got: ${err}'
		return
	}
	assert resp.status_code == 204
	assert resp.body == ''
}

fn test_get_304_not_modified_does_not_wait_for_body() {
	port := start_server(status_304_resp) or {
		assert false, 'failed to start server: ${err}'
		return
	}
	resp := get('http://127.0.0.1:${port}/') or {
		assert false, 'GET 304 should not error, got: ${err}'
		return
	}
	assert resp.status_code == 304
	assert resp.body == ''
}

fn test_join_url_path() {
	assert join_url_path('', '') == '/'
	assert join_url_path('', 'test') == '/test'
	assert join_url_path('', '/test') == '/test'
	assert join_url_path('/', '') == '/'
	assert join_url_path('/', 'test') == '/test'
	assert join_url_path('/', '/test') == '/test'
	assert join_url_path('/api', '') == '/api'
	assert join_url_path('/api', '/') == '/api/'
	assert join_url_path('/api/', '/') == '/api/'
	assert join_url_path('/api', 'users') == '/api/users'
	assert join_url_path('/api', '/users') == '/api/users'
	assert join_url_path('/api/', 'users') == '/api/users'
	assert join_url_path('/api/', '/users') == '/api/users'
}

fn test_clean_hop_by_hop_headers() {
	mut h := new_header()
	h.add(.connection, 'close, X-Custom-Hop')
	h.add(.keep_alive, 'timeout=5')
	h.add(.proxy_authenticate, 'Basic')
	h.add(.transfer_encoding, 'chunked')
	h.add(.upgrade, 'websocket')
	h.add(.content_type, 'application/json')
	h.add_custom('X-Custom-Hop', 'custom_value') or {}
	h.add_custom('Proxy-Connection', 'keep-alive') or {}
	h.add_custom('X-Keep-This', 'keep_value') or {}

	clean_hop_by_hop_headers(mut h)

	assert !h.contains(.connection)
	assert !h.contains(.keep_alive)
	assert !h.contains(.proxy_authenticate)
	assert !h.contains(.transfer_encoding)
	assert !h.contains(.upgrade)
	assert h.get_custom('X-Custom-Hop') == none
	assert h.get_custom('Proxy-Connection') == none
	assert (h.get(.content_type) or { '' }) == 'application/json'
	assert (h.get_custom('X-Keep-This') or { '' }) == 'keep_value'
}

fn test_reverse_proxy_forwarded_headers() ! {
	mut rp := new_single_host_reverse_proxy('http://127.0.0.1:1/backend%2Froot?base=1')!
	mut req := Request{
		url:         'https://frontend.example.com/test%2Fitem?query=1'
		remote_addr: '203.0.113.195:54321'
		host:        'frontend.example.com'
		version:     .v2_0
	}
	req.header.add(.connection, 'keep-alive')
	req.header.add(.connection, 'X-Custom-Hop')
	req.header.add_custom('X-Custom-Hop', 'remove me')!
	req.header.add(.x_forwarded_for, '198.51.100.1')
	req.header.add(.x_forwarded_for, '198.51.100.2')
	if _ := rp.proxy(mut req) {
		assert false, 'the reserved closed upstream should refuse the request'
	}
	assert req.url == 'http://127.0.0.1:1/backend%2Froot/test%2Fitem?base=1&query=1'
	assert req.host == '127.0.0.1:1'
	assert (req.header.get(.host) or { '' }) == '127.0.0.1:1'
	assert (req.header.get(.x_forwarded_host) or { '' }) == 'frontend.example.com'
	assert (req.header.get(.x_forwarded_proto) or { '' }) == 'https'
	assert (req.header.get(.x_forwarded_for) or { '' }) == '198.51.100.1, 198.51.100.2, 203.0.113.195'
	assert req.version == .v1_1
	assert req.validate
	assert !req.header.contains(.connection)
	assert req.header.get_custom('X-Custom-Hop') == none
}

fn test_reverse_proxy_preserves_host_and_uses_incoming_protocol() ! {
	mut rp := new_single_host_reverse_proxy('https://127.0.0.1:1/base')!
	rp.config.preserve_host = true
	mut req := Request{
		url:  '/test'
		host: 'frontend.example.com'
	}
	req.header.add(.host, req.host)
	req.header.add(.connection, 'Host')
	if _ := rp.proxy(mut req) {
		assert false
	}
	assert req.host == 'frontend.example.com'
	assert (req.header.get(.host) or { '' }) == 'frontend.example.com'
	assert (req.header.get(.x_forwarded_host) or { '' }) == 'frontend.example.com'
	assert (req.header.get(.x_forwarded_proto) or { '' }) == 'http'
}

fn test_reverse_proxy_error_handler_on_unreachable_upstream() {
	mut rp := new_single_host_reverse_proxy('http://127.0.0.1:1')! // Unreachable port
	req := Request{
		url: '/unreachable'
	}
	resp := rp.handle(req)
	assert resp.status_code == 502
	assert resp.status_msg == 'Bad Gateway'
	assert resp.body.contains('Bad Gateway')
}

struct UpstreamBackendHandler {}

fn (mut h UpstreamBackendHandler) handle(req Request) Response {
	if req.url.contains('/compressed') {
		body := gzip.compress('compressed response'.bytes()) or { panic(err) }
		return Response{
			status_code: 200
			header:      new_header(key: .content_encoding, value: 'gzip')
			body:        body.bytestr()
		}
	}
	if req.url.contains('/redirect') {
		return Response{
			status_code: 302
			header:      new_header(key: .location, value: '/unexpected')
		}
	}
	xff := req.header.get(.x_forwarded_for) or { 'none' }
	custom := req.header.get_custom('X-Injected-By-Director') or { 'none' }
	return Response{
		status_code: 200
		header:      new_header(
			key:   .content_type
			value: 'application/json'
		)
		body:        '{"path":"${req.url}","xff":"${xff}","custom":"${custom}","data":"${req.data}"}'
	}
}

fn test_reverse_proxy_end_to_end() {
	// Start an upstream backend server on an ephemeral port
	mut upstream := &Server{
		listener:             net.listen_tcp(.ip, '127.0.0.1:0')!
		handler:              UpstreamBackendHandler{}
		show_startup_message: false
		worker_num:           1
		accept_timeout:       50 * time.millisecond
	}
	upstream_addr := upstream.listener.addr()!.str()
	spawn upstream.listen_and_serve()
	defer { upstream.close() }
	assert upstream_addr != ''

	// Configure ReverseProxy pointing to the upstream server
	mut rp := new_single_host_reverse_proxy('http://${upstream_addr}/backend')!
	rp.config.director = fn (mut r Request) {
		r.add_custom_header('X-Injected-By-Director', 'director_val') or {}
		r.data = 'changed body'
	}
	rp.config.modify_response = fn (mut resp Response) ! {
		resp.header.add_custom('X-Added-By-Proxy', 'modified')!
		resp.body += ' changed'
	}

	mut client_req := Request{
		url:         '/hello?param=world'
		remote_addr: '192.0.2.1:12345'
		method:      .post
		data:        'original'
	}
	client_req.header.add(.content_length, '8')

	resp := rp.handle(client_req)
	assert resp.status_code == 200
	assert (resp.header.get_custom('X-Added-By-Proxy') or { '' }) == 'modified'
	assert resp.body.contains('"xff":"192.0.2.1"')
	assert resp.body.contains('"custom":"director_val"')
	assert resp.body.contains('"data":"changed body"')
	assert resp.body.contains('/backend/hello?param=world')
	assert resp.body.ends_with(' changed')
	assert !resp.header.contains(.content_length)
	redirect := rp.handle(Request{ url: '/redirect', version: .v1_0 })
	assert redirect.status_code == 302
	assert redirect.http_version == '1.0'
	assert (redirect.header.get(.location) or { '' }) == '/unexpected'
	rp.config.modify_response = unsafe { nil }
	compressed := rp.handle(Request{ url: '/compressed' })
	assert compressed.status_code == 200
	assert (compressed.header.get(.content_encoding) or { '' }) == 'gzip'
	assert (compressed.header.get(.content_length) or { '' }).int() == compressed.body.len
	assert gzip.decompress(compressed.body.bytes())!.bytestr() == 'compressed response'
	assert parse_response(compressed.bytestr())!.body == 'compressed response'
}

// run_chunked_upstream serves one fixed chunked-encoded response per accepted
// connection (with a mismatching Content-Length), then closes it.
fn run_chunked_upstream(mut listener net.TcpListener) {
	for {
		mut conn := listener.accept_only() or { break }
		conn.set_sock() or { break }
		conn.set_read_timeout(2 * time.second)
		mut buf := [8192]u8{}
		_ = conn.read(mut buf) or { 0 }
		conn.write('HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\nContent-Length: 999\r\nConnection: close\r\n\r\nA\r\n0123456789\r\n0\r\n\r\n'.bytes()) or { 0 }
		conn.close() or {}
	}
}

// test_reverse_proxy_drops_content_length_of_chunked_upstream runs a hostile
// upstream that answers chunked-encoded while attaching a Content-Length that
// describes the encoded body; the proxy must not re-frame the decoded body
// with it downstream.
fn test_reverse_proxy_drops_content_length_of_chunked_upstream() {
	mut upstream := net.listen_tcp(.ip, '127.0.0.1:0')!
	upstream_addr := upstream.addr()!.str()
	spawn run_chunked_upstream(mut upstream)
	defer { upstream.close() or {} }

	rp := new_single_host_reverse_proxy('http://${upstream_addr}/')!
	resp := rp.handle(Request{ url: '/chunked' })
	assert resp.status_code == 200
	assert resp.body == '0123456789'
	// The stale Content-Length of the encoded body must not survive: the proxy
	// decodes chunked upstream bodies, so downstream framing has to be derived
	// from the decoded body instead (handle_conn re-adds the right one).
	assert !resp.header.contains(.content_length)
}

fn test_reverse_proxy_invalid_config() {
	if _ := new_single_host_reverse_proxy('ftp://example.com') {
		assert false
	} else {
		assert err.msg().contains('scheme must be http or https')
	}

	if _ := new_single_host_reverse_proxy('http://') {
		assert false
	} else {
		assert err.msg().contains('target host cannot be empty')
	}
}

fn test_reverse_proxy_custom_error_handler() {
	mut rp := new_single_host_reverse_proxy('http://127.0.0.1:1')!
	rp.config.error_handler = fn (mut req Request, err IError) Response {
		return Response{
			status_code: 504
			status_msg:  'Gateway Timeout'
			body:        'custom error'
		}
	}
	resp := rp.handle(Request{ url: '/test' })
	assert resp.status_code == 504
	assert resp.status_msg == 'Gateway Timeout'
	assert resp.body == 'custom error'
}

struct RedirectTestReply {
	status   int = 200
	location string
	body     string = 'ok'
}

fn test_redirect_origin_uses_scheme_host_and_effective_port() ! {
	assert same_origin(urllib.parse('HTTP://Example.COM/start')!, urllib.parse('http://example.com:80/next')!)
	assert same_origin(urllib.parse('http://example.com/start')!, urllib.parse('http://example.com:080/next')!)
	assert same_origin(urllib.parse('https://Example.COM/start')!, urllib.parse('https://example.com:443/next')!)
	assert !same_origin(urllib.parse('http://example.com/start')!, urllib.parse('https://example.com/next')!)
	assert !same_origin(urllib.parse('http://example.com/start')!, urllib.parse('http://example.com:81/next')!)
	assert !same_origin(urllib.parse('http://localhost/start')!, urllib.parse('http://127.0.0.1/next')!)
	assert same_origin(urllib.parse('http://[fe80::1%25en0]/start')!, urllib.parse('http://[fe80::1%25en0]/next')!)
	assert same_origin(urllib.parse('http://[fe80::A%25en0]/start')!, urllib.parse('http://[fe80::a%25en0]/next')!)
	assert !same_origin(urllib.parse('http://[fe80::1%25en0]/start')!, urllib.parse('http://[fe80::1%25EN0]/next')!)
}

fn test_cross_origin_redirect_removes_all_authorization_fields() ! {
	for status in [Status.moved_permanently, .found, .see_other, .temporary_redirect,
		.permanent_redirect] {
		check_cross_origin_redirect_removes_authorization(status)!
	}
}

fn check_cross_origin_redirect_removes_authorization(status Status) ! {
	mut first_listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	mut target_listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	first_port := first_listener.addr()!.port()!
	target_port := target_listener.addr()!.port()!
	first_requests := chan string{cap: 1}
	target_requests := chan string{cap: 1}
	first_thread := spawn serve_redirect_test_responses(mut first_listener, [RedirectTestReply{
		status:   int(status)
		location: 'http://127.0.0.1:${target_port}/capture'
		body:     ''
	}], first_requests)
	target_thread := spawn serve_redirect_test_responses(mut target_listener, [RedirectTestReply{}],
		target_requests)
	mut header := new_header(key: .authorization, value: 'Bearer canonical')
	header.add_custom('authorization', 'Bearer lowercase')!
	header.add_custom('AUTHORIZATION', 'Bearer uppercase')!
	response := Request{
		method: .post
		url:    'http://127.0.0.1:${first_port}/start'
		data:   'payload'
		header: header
	}.do()!
	first_request := <-first_requests
	target_request := <-target_requests
	first_thread.wait()
	target_thread.wait()
	assert response.status() == .ok
	assert authorization_values(first_request) == ['Bearer canonical, Bearer lowercase, Bearer uppercase']
	assert authorization_values(target_request).len == 0
	expected_method := if status in [Status.moved_permanently, .found, .see_other] {
		'GET'
	} else {
		'POST'
	}
	assert target_request.starts_with('${expected_method} /capture HTTP/1.1\r\n')
	first_listener.close() or {}
	target_listener.close() or {}
}

fn test_same_origin_redirect_preserves_authorization() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := listener.addr()!.port()!
	requests := chan string{cap: 2}
	server_thread := spawn serve_redirect_test_responses(mut listener, [
		RedirectTestReply{
			status:   int(Status.found)
			location: '/next'
			body:     ''
		},
		RedirectTestReply{},
	], requests)
	mut header := new_header(key: .authorization, value: 'Bearer same-origin')
	response := Request{
		url:    'http://127.0.0.1:${port}/start'
		header: header
	}.do()!
	first_request := <-requests
	second_request := <-requests
	server_thread.wait()
	assert response.status() == .ok
	assert authorization_values(first_request) == ['Bearer same-origin']
	assert authorization_values(second_request) == ['Bearer same-origin']
	listener.close() or {}
}

fn test_cross_origin_redirect_chain_does_not_restore_authorization() ! {
	mut first_listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	mut second_listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	first_port := first_listener.addr()!.port()!
	second_port := second_listener.addr()!.port()!
	first_requests := chan string{cap: 2}
	second_requests := chan string{cap: 1}
	first_thread := spawn serve_redirect_test_responses(mut first_listener, [
		RedirectTestReply{
			status:   int(Status.found)
			location: 'http://127.0.0.1:${second_port}/middle'
			body:     ''
		},
		RedirectTestReply{},
	], first_requests)
	second_thread := spawn serve_redirect_test_responses(mut second_listener, [
		RedirectTestReply{
			status:   int(Status.found)
			location: 'http://127.0.0.1:${first_port}/final'
			body:     ''
		},
	], second_requests)
	response := Request{
		url:    'http://127.0.0.1:${first_port}/start'
		header: new_header(key: .authorization, value: 'Bearer chain')
	}.do()!
	first_request := <-first_requests
	second_request := <-second_requests
	final_request := <-first_requests
	first_thread.wait()
	second_thread.wait()
	assert response.status() == .ok
	assert authorization_values(first_request) == ['Bearer chain']
	assert authorization_values(second_request).len == 0
	assert authorization_values(final_request).len == 0
	first_listener.close() or {}
	second_listener.close() or {}
}

fn serve_redirect_test_responses(mut listener net.TcpListener, replies []RedirectTestReply, requests chan string) {
	listener.set_accept_timeout(5 * time.second)
	for reply in replies {
		mut conn := listener.accept() or { return }
		conn.set_read_timeout(5 * time.second)
		request := read_redirect_test_request(mut conn)
		location_header := if reply.location == '' { '' } else { 'Location: ${reply.location}\r\n' }
		response := 'HTTP/1.1 ${reply.status} Test\r\nContent-Length: ${reply.body.len}\r\nConnection: close\r\n${location_header}\r\n${reply.body}'
		conn.write(response.bytes()) or { return }
		requests <- request
		conn.close() or {}
	}
	listener.close() or {}
}

fn read_redirect_test_request(mut conn net.TcpConn) string {
	mut request := ''
	mut buffer := []u8{len: 2048}
	for !request.contains('\r\n\r\n') {
		n := conn.read(mut buffer) or { return request }
		if n <= 0 {
			return request
		}
		request += buffer[..n].bytestr()
	}
	return request
}

fn authorization_values(request string) []string {
	mut values := []string{}
	for line in request.split('\r\n') {
		if line.to_lower().starts_with('authorization:') {
			values << line.all_after(':').trim_space()
		}
	}
	return values
}

// download_file_with_progress writes each body byte once. On Windows it used to
// pass response.body to the downloader again after the streamed chunks: a small
// file came out twice, and a large one with its first 64 KiB (the default
// stop_copying_limit) appended.

fn serve_download_once(mut listener net.TcpListener, response string) {
	mut conn := listener.accept() or { return }
	defer {
		conn.close() or {}
	}
	mut buf := []u8{len: 4096}
	for {
		n := conn.read(mut buf) or { return }
		if n <= 0 {
			return
		}
		if buf[..n].bytestr().contains('\r\n\r\n') {
			break
		}
	}
	conn.write(response.bytes()) or {}
}

fn check_download(name string, body string, response string) ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := listener.addr()!.port()!
	spawn fn [mut listener, response] () {
		serve_download_once(mut listener, response)
	}()
	path := os.join_path(os.vtmp_dir(), 'download_file_with_progress_${os.getpid()}_${name}')
	defer {
		os.rm(path) or {}
	}
	download_file_with_progress('http://127.0.0.1:${port}/${name}', path,
		downloader: &SilentStreamingDownloader{}
	)!
	saved := os.read_file(path)!
	assert saved.len == body.len, name
	assert saved == body, name
}

fn test_download_file_with_progress_writes_each_byte_once() {
	small := 'a small file\n'
	check_download('small', small, 'HTTP/1.1 200 OK\r\nContent-Length: ${small.len}\r\nConnection: close\r\n\r\n${small}')!
	// Longer than the default stop_copying_limit (65536), so response.body is cut short.
	large := 'abcdefghijklmnopqrstuvwxyz'.repeat(4000)
	check_download('large', large, 'HTTP/1.1 200 OK\r\nContent-Length: ${large.len}\r\nConnection: close\r\n\r\n${large}')!
	chunked := 'Wikipedia!'
	check_download('chunked', chunked, 'HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n4\r\nWiki\r\n6\r\npedia!\r\n0\r\n\r\n')!
}
