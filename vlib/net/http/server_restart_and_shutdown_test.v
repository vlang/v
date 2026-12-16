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
