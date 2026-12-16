module http

import net
import time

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
