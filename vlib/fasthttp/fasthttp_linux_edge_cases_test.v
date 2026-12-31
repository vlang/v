// vtest build: linux
module fasthttp

// White-box tests for epoll reactor edge cases: request rejection and takeover
// handoff, deferred-file failures, buffer growth/backpressure, writable
// resumption, shutdown cleanup and process_events hangup handling.
import net
import os
import time

fn C.socketpair(domain i32, typ i32, protocol i32, sockets &i32) i32

fn C.shutdown(fd i32, how i32) i32

// Generous so that a loaded machine does not fail the tests; passing runs never wait this long.
const edge_io_timeout = 10 * time.second

struct EdgeLinger {
	l_onoff  i32
	l_linger i32
}

struct EdgeWorkerCounter {
mut:
	n int
}

fn edge_ok_handler(_ HttpRequest) !HttpResponse {
	return HttpResponse{
		content: 'HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: keep-alive\r\n\r\nok'.bytes()
	}
}

fn new_edge_worker(server &Server, epoll_fd int) Worker {
	mut w := Worker{
		epoll_fd:  epoll_fd
		listen_fd: -1
		conns:     []&ConnState{len: conn_table_min, init: unsafe { nil }}
	}
	unsafe {
		w.server = server
	}
	return w
}

fn read_edge_until_contains(mut conn net.TcpConn, marker string) !string {
	mut raw := ''
	mut buf := []u8{len: 1024}
	for _ in 0 .. 16 {
		n := conn.read(mut buf)!
		if n <= 0 {
			break
		}
		raw += buf[..n].bytestr()
		if raw.contains(marker) {
			break
		}
	}
	return raw
}

// wait_for_active_requests polls until the server tracks `expected` active requests, and
// returns the last count seen (which differs from `expected` after a timeout).
fn wait_for_active_requests(server &Server, expected int) int {
	sw := time.new_stopwatch()
	mut count := server.active_request_count()
	for count != expected && sw.elapsed() < edge_io_timeout {
		time.sleep(5 * time.millisecond)
		count = server.active_request_count()
	}
	return count
}

fn recv_edge_available(fd int) string {
	mut out := []u8{}
	mut buf := [4096]u8{}
	for _ in 0 .. 64 {
		n := C.recv(fd, &buf[0], 4096, 0)
		if n <= 0 {
			break
		}
		unsafe { out.push_many(&buf[0], n) }
		if n < 4096 {
			break
		}
	}
	return out.bytestr()
}

struct SingleRequestResult {
	response        string
	conn_tracked    bool
	fd_open         bool
	active_requests int
}

fn serve_single_request(server &Server, request string) !SingleRequestResult {
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	server_fd := sockets[0]
	client_fd := sockets[1]
	set_blocking(server_fd, false)
	set_blocking(client_fd, false)
	mut w := new_edge_worker(server, epoll_fd)
	assert add_fd_to_epoll(epoll_fd, server_fd, u32(C.EPOLLIN | C.EPOLLET)) == 0
	mut cs := state_for(mut w, server_fd)
	assert C.send(client_fd, request.str, request.len, C.MSG_NOSIGNAL) == request.len
	serve_conn(mut w, server_fd, mut cs)
	response := recv_edge_available(client_fd)
	conn_tracked := unsafe { w.conns[server_fd] != nil }
	fd_open := C.fcntl(server_fd, C.F_GETFD) >= 0
	active_requests := server.active_request_count()
	C.close(client_fd)
	if fd_open {
		C.close(server_fd)
	}
	return SingleRequestResult{
		response:        response
		conn_tracked:    conn_tracked
		fd_open:         fd_open
		active_requests: active_requests
	}
}

fn send_direct_response(fd int, body string) {
	response := 'HTTP/1.1 200 OK\r\nContent-Length: ${body.len}\r\nConnection: keep-alive\r\n\r\n${body}'
	C.send(fd, response.str, response.len, C.MSG_NOSIGNAL)
}

fn append_bad_request_handler(_ HttpRequest, mut out []u8, _ voidptr, mut ctl ResponseControl) Step {
	if ctl.should_close {
		out << 'WRONG'.bytes()
	}
	return .done
}

fn legacy_failing_handler(_ HttpRequest) !HttpResponse {
	return error('test handler failure')
}

fn legacy_takeover_handler(req HttpRequest) !HttpResponse {
	path := req.buffer[req.path.start..req.path.start + req.path.len].bytestr()
	if path == '/normal' {
		return HttpResponse{
			content: 'HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: keep-alive\r\n\r\nno'.bytes()
		}
	}
	if path == '/reusable-close' {
		send_direct_response(req.client_conn_fd, 'CLOSE')
		return HttpResponse{
			takeover_mode: .reusable
			should_close:  true
		}
	}
	send_direct_response(req.client_conn_fd, 'MANUAL')
	return HttpResponse{
		takeover_mode: .manual
	}
}

fn append_takeover_handler(req HttpRequest, mut out []u8, _ voidptr, mut ctl ResponseControl) Step {
	path := req.buffer[req.path.start..req.path.start + req.path.len].bytestr()
	if path == '/manual' {
		send_direct_response(req.client_conn_fd, 'AM')
		ctl.takeover_mode = .manual
		return .done
	}
	if path == '/reusable' {
		send_direct_response(req.client_conn_fd, 'AR')
		ctl.takeover_mode = .reusable
		return .done
	}
	if path == '/reusable-close' {
		send_direct_response(req.client_conn_fd, 'AC')
		ctl.takeover_mode = .reusable
		ctl.should_close = true
		return .done
	}
	out << 'HTTP/1.1 200 OK\r\nContent-Length: 0\r\nConnection: keep-alive\r\n\r\n'.bytes()
	return .done
}

fn test_linux_connection_table_growth_and_conn_guards() ! {
	server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: edge_ok_handler
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }

	mut w := new_edge_worker(server, epoll_fd)
	existing := state_for(mut w, 7)
	grown := state_for(mut w, conn_table_min)
	assert w.conns.len == conn_table_min * 2
	assert w.conns[7] == existing
	assert grown == w.conns[conn_table_min]
	assert grown.read_buf.len == 0
	assert grown.write_buf.cap == write_buf_cap

	// Invalid fds must not close stdin or index outside the connection table.
	close_conn(mut w, 0)
	close_conn(mut w, -1)
	detach_conn(mut w, 0)
	detach_conn(mut w, w.conns.len)
	detach_conn(mut w, 3)
	assert w.conns[7] == existing
	assert unsafe { w.conns[3] == nil }
}

fn test_set_blocking_toggles_nonblock_flag() {
	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	defer {
		C.close(sockets[0])
		C.close(sockets[1])
	}
	set_blocking(sockets[0], true)
	blocking_flags := C.fcntl(sockets[0], C.F_GETFL, 0)
	assert (blocking_flags & C.O_NONBLOCK) == 0
	set_blocking(sockets[0], false)
	nonblocking_flags := C.fcntl(sockets[0], C.F_GETFL, 0)
	assert (nonblocking_flags & C.O_NONBLOCK) != 0
}

fn test_close_and_detach_conn_release_state_and_deadlines() ! {
	server := new_server(ServerConfig{
		family:             .ip
		port:               0
		handler:            edge_ok_handler
		timeout_in_seconds: 1
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	tmp := os.join_path(os.vtmp_dir(), 'fasthttp_linux_close_conn_test.txt')
	os.write_file(tmp, 'filebody')!
	defer {
		os.rm(tmp) or {}
	}
	mut file := os.open(tmp)!
	deferred_fd := file.fd
	mut w := new_edge_worker(server, epoll_fd)

	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	server_fd := sockets[0]
	client_fd := sockets[1]
	set_blocking(server_fd, false)
	set_blocking(client_fd, false)
	assert add_fd_to_epoll(epoll_fd, server_fd, u32(C.EPOLLIN | C.EPOLLET)) == 0
	mut cs := state_for(mut w, server_fd)
	cs.file_fd = deferred_fd
	mark_active(mut w, mut cs)
	cs.read_start_ns = 1
	cs.write_start_ns = 1
	w.parked = 2
	close_conn(mut w, server_fd)
	assert w.parked == 0
	assert server.active_request_count() == 0
	assert C.fcntl(deferred_fd, C.F_GETFD) == -1
	assert C.fcntl(server_fd, C.F_GETFD) == -1
	assert w.conns[server_fd] == unsafe { nil }
	assert w.free_conns.len == 1
	assert w.free_conns[0].file_fd == -1
	C.close(client_fd)

	mut sockets2 := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets2[0]) == 0
	server_fd2 := sockets2[0]
	client_fd2 := sockets2[1]
	set_blocking(server_fd2, false)
	set_blocking(client_fd2, false)
	assert add_fd_to_epoll(epoll_fd, server_fd2, u32(C.EPOLLIN | C.EPOLLET)) == 0
	mut cs2 := state_for(mut w, server_fd2)
	mark_active(mut w, mut cs2)
	cs2.read_start_ns = 1
	cs2.write_start_ns = 1
	w.parked = 2
	detach_conn(mut w, server_fd2)
	assert w.parked == 0
	assert server.active_request_count() == 0
	assert C.fcntl(server_fd2, C.F_GETFD) >= 0
	assert w.conns[server_fd2] == unsafe { nil }
	C.close(server_fd2)
	C.close(client_fd2)
}

fn test_compact_and_deferred_file_guards() ! {
	mut cs := ConnState{
		read_buf: 'abc'.bytes()
	}
	compact_read_buf(mut cs, -1)
	assert cs.read_buf.bytestr() == 'abc'

	missing := os.join_path(os.vtmp_dir(), 'fasthttp_linux_missing_file_test.txt')
	os.rm(missing) or {}
	mut missing_cs := ConnState{}
	open_deferred_file(mut missing_cs, missing)
	assert missing_cs.should_close
	assert missing_cs.file_fd == -1

	// A second deferred file must not overwrite an fd that is still pending.
	mut pending_cs := ConnState{
		file_fd: 7
	}
	open_deferred_file(mut pending_cs, missing)
	assert pending_cs.should_close
	assert pending_cs.file_fd == 7
}

fn test_serve_conn_rejects_invalid_requests() ! {
	server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: edge_ok_handler
	})!
	conflicting_length := 'POST / HTTP/1.1\r\nContent-Length: 4\r\nContent-Length: 0\r\n\r\n'
	malformed := serve_single_request(server, conflicting_length)!
	assert malformed.response.contains('400 Bad Request'), malformed.response
	assert !malformed.conn_tracked && !malformed.fd_open && malformed.active_requests == 0

	// Framing accepts this line, decode_http_request rejects the missing method separator.
	bad_request_line := 'BADREQUEST\r\n\r\n'
	legacy_decode := serve_single_request(server, bad_request_line)!
	assert legacy_decode.response.contains('400 Bad Request'), legacy_decode.response
	assert !legacy_decode.conn_tracked && !legacy_decode.fd_open
	assert legacy_decode.active_requests == 0

	append_server := new_server(ServerConfig{
		family:         .ip
		port:           0
		append_handler: append_bad_request_handler
	})!
	append_decode := serve_single_request(append_server, bad_request_line)!
	assert append_decode.response.contains('400 Bad Request'), append_decode.response
	assert !append_decode.response.contains('WRONG'), append_decode.response
	assert !append_decode.conn_tracked && !append_decode.fd_open
	assert append_decode.active_requests == 0

	error_server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: legacy_failing_handler
	})!
	handler_error := serve_single_request(error_server, 'GET / HTTP/1.1\r\nHost: x\r\n\r\n')!
	assert handler_error.response.contains('400 Bad Request'), handler_error.response
	assert !handler_error.conn_tracked && !handler_error.fd_open && handler_error.active_requests == 0
}

fn test_legacy_should_close_and_missing_file() ! {
	missing := os.join_path(os.vtmp_dir(), 'fasthttp_linux_missing_response_file.txt')
	os.rm(missing) or {}
	handler := fn [missing] (req HttpRequest) !HttpResponse {
		path := req.buffer[req.path.start..req.path.start + req.path.len].bytestr()
		if path == '/close' {
			return HttpResponse{
				content:      'HTTP/1.1 200 OK\r\nContent-Length: 3\r\nConnection: close\r\n\r\nbye'.bytes()
				should_close: true
			}
		}
		return HttpResponse{
			content:   'HTTP/1.1 200 OK\r\nContent-Length: 0\r\nConnection: keep-alive\r\n\r\n'.bytes()
			file_path: missing
		}
	}
	server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: handler
	})!
	closed := serve_single_request(server, 'GET /close HTTP/1.1\r\nHost: x\r\n\r\n')!
	assert closed.response.ends_with('bye'), closed.response
	assert !closed.conn_tracked && !closed.fd_open && closed.active_requests == 0

	missing_file := serve_single_request(server, 'GET /missing HTTP/1.1\r\nHost: x\r\n\r\n')!
	assert missing_file.response.contains('200 OK'), missing_file.response
	assert !missing_file.conn_tracked && !missing_file.fd_open && missing_file.active_requests == 0
}

fn test_legacy_takeover_modes_handoff_and_close() ! {
	server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: legacy_takeover_handler
	})!
	manual := serve_single_request(server, 'GET /manual HTTP/1.1\r\nHost: x\r\n\r\n')!
	assert manual.response.contains('MANUAL'), manual.response
	assert !manual.conn_tracked && manual.fd_open && manual.active_requests == 0

	reusable_close := serve_single_request(server, 'GET /reusable-close HTTP/1.1\r\nHost: x\r\n\r\n')!
	assert reusable_close.response.contains('CLOSE'), reusable_close.response
	assert !reusable_close.conn_tracked && !reusable_close.fd_open
	assert reusable_close.active_requests == 0

	// Normal response buffered before a takeover closes to avoid reordering.
	pipelined := 'GET /normal HTTP/1.1\r\nHost: x\r\n\r\nGET /manual HTTP/1.1\r\nHost: x\r\n\r\n'
	behind := serve_single_request(server, pipelined)!
	assert !behind.conn_tracked && !behind.fd_open && behind.active_requests == 0
}

fn test_append_takeover_modes_and_file_path() ! {
	append_server := new_server(ServerConfig{
		family:         .ip
		port:           0
		append_handler: append_takeover_handler
	})!
	manual := serve_single_request(append_server, 'GET /manual HTTP/1.1\r\nHost: x\r\n\r\n')!
	assert manual.response.contains('AM'), manual.response
	assert !manual.conn_tracked && manual.fd_open && manual.active_requests == 0

	reusable := serve_single_request(append_server, 'GET /reusable HTTP/1.1\r\nHost: x\r\n\r\n')!
	assert reusable.response.contains('AR'), reusable.response
	assert reusable.conn_tracked && reusable.fd_open && reusable.active_requests == 0

	reusable_close := serve_single_request(append_server,
		'GET /reusable-close HTTP/1.1\r\nHost: x\r\n\r\n')!
	assert reusable_close.response.contains('AC'), reusable_close.response
	assert !reusable_close.conn_tracked && !reusable_close.fd_open
	assert reusable_close.active_requests == 0

	tmp := os.join_path(os.vtmp_dir(), 'fasthttp_linux_append_file_test.txt')
	os.write_file(tmp, 'APPENDFILE')!
	defer {
		os.rm(tmp) or {}
	}
	append_file_handler := fn [tmp] (req HttpRequest, mut out []u8, _ voidptr, mut ctl ResponseControl) Step {
		out << 'HTTP/1.1 200 OK\r\nContent-Length: 10\r\nConnection: keep-alive\r\n\r\n'.bytes()
		ctl.file_path = tmp
		return .done
	}
	file_server := new_server(ServerConfig{
		family:         .ip
		port:           0
		append_handler: append_file_handler
	})!
	with_file := serve_single_request(file_server, 'GET /file HTTP/1.1\r\nHost: x\r\n\r\n')!
	assert with_file.response.ends_with('APPENDFILE'), with_file.response
	assert with_file.conn_tracked && with_file.fd_open && with_file.active_requests == 0
}

fn test_serve_conn_handles_eof_leftovers_and_empty_half_close() ! {
	server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: edge_ok_handler
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	mut w := new_edge_worker(server, epoll_fd)

	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	server_fd := sockets[0]
	client_fd := sockets[1]
	set_blocking(server_fd, false)
	set_blocking(client_fd, false)
	assert add_fd_to_epoll(epoll_fd, server_fd, u32(C.EPOLLIN | C.EPOLLET)) == 0
	mut cs := state_for(mut w, server_fd)
	partial := 'GET /partial HTTP/1.1\r\nHost: x'
	assert C.send(client_fd, partial.str, partial.len, C.MSG_NOSIGNAL) == partial.len
	assert C.shutdown(client_fd, C.SHUT_WR) == 0
	serve_conn(mut w, server_fd, mut cs)
	response := recv_edge_available(client_fd)
	assert response.contains('400 Bad Request'), response
	assert w.conns[server_fd] == unsafe { nil }
	C.close(client_fd)

	mut sockets2 := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets2[0]) == 0
	server_fd2 := sockets2[0]
	client_fd2 := sockets2[1]
	set_blocking(server_fd2, false)
	set_blocking(client_fd2, false)
	assert add_fd_to_epoll(epoll_fd, server_fd2, u32(C.EPOLLIN | C.EPOLLET)) == 0
	mut cs2 := state_for(mut w, server_fd2)
	assert C.shutdown(client_fd2, C.SHUT_WR) == 0
	serve_conn(mut w, server_fd2, mut cs2)
	assert recv_edge_available(client_fd2) == ''
	assert w.conns[server_fd2] == unsafe { nil }
	C.close(client_fd2)
}

fn test_serve_conn_grows_read_buffer_for_large_body_and_header() ! {
	body := 'x'.repeat(9000)
	mut seen := &EdgeWorkerCounter{}
	body_handler := fn [mut seen] (req HttpRequest) !HttpResponse {
		seen.n = req.body.len
		return HttpResponse{
			content: 'HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: keep-alive\r\n\r\nok'.bytes()
		}
	}
	body_server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: body_handler
	})!
	upload := 'POST /upload HTTP/1.1\r\nHost: x\r\nContent-Length: ${body.len}\r\n\r\n${body}'
	upload_result := serve_single_request(body_server, upload)!
	assert upload_result.response.contains('200 OK'), upload_result.response
	assert seen.n == body.len

	header_pad := 'a'.repeat(9000)
	header_server := new_server(ServerConfig{
		family:                  .ip
		port:                    0
		max_request_buffer_size: 16384
		handler:                 edge_ok_handler
	})!
	large_header := 'GET / HTTP/1.1\r\nHost: x\r\nX-Pad: ${header_pad}\r\n\r\n'
	header_result := serve_single_request(header_server, large_header)!
	assert header_result.response.contains('200 OK'), header_result.response
}

fn test_serve_conn_closes_peer_pipelining_past_write_bound() ! {
	body := 'a'.repeat(1024 * 1024)
	response := 'HTTP/1.1 200 OK\r\nContent-Length: ${body.len}\r\nConnection: keep-alive\r\n\r\n${body}'
	handler := fn [response] (_ HttpRequest) !HttpResponse {
		return HttpResponse{
			content: response.bytes()
		}
	}
	server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: handler
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	server_fd := sockets[0]
	client_fd := sockets[1]
	send_buffer_size := 4096
	assert C.setsockopt(server_fd, C.SOL_SOCKET, C.SO_SNDBUF, &send_buffer_size,
		sizeof(send_buffer_size)) == 0
	set_blocking(server_fd, false)
	set_blocking(client_fd, false)
	mut w := new_edge_worker(server, epoll_fd)
	assert add_fd_to_epoll(epoll_fd, server_fd, u32(C.EPOLLIN | C.EPOLLET)) == 0
	mut cs := state_for(mut w, server_fd)
	requests := 'GET / HTTP/1.1\r\nHost: x\r\n\r\n'.repeat(9)
	assert C.send(client_fd, requests.str, requests.len, C.MSG_NOSIGNAL) == requests.len
	serve_conn(mut w, server_fd, mut cs)
	assert cs.should_close
	assert w.conns[server_fd] != unsafe { nil }
	assert cs.write_start_ns > 0
	assert w.parked == 1
	assert server.active_request_count() == 1
	close_conn(mut w, server_fd)
	assert w.parked == 0
	assert server.active_request_count() == 0
	C.close(client_fd)
}

fn test_handle_writable_ignores_stale_and_rearms_spurious_wake() ! {
	server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: edge_ok_handler
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	mut w := new_edge_worker(server, epoll_fd)
	handle_writable(mut w, w.conns.len)
	handle_writable(mut w, 5)

	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	server_fd := sockets[0]
	client_fd := sockets[1]
	set_blocking(server_fd, false)
	set_blocking(client_fd, false)
	assert add_fd_to_epoll(epoll_fd, server_fd, u32(C.EPOLLOUT | C.EPOLLET)) == 0
	mut cs := state_for(mut w, server_fd)
	handle_writable(mut w, server_fd)
	request := 'GET / HTTP/1.1\r\nHost: x\r\n\r\n'
	assert C.send(client_fd, request.str, request.len, C.MSG_NOSIGNAL) == request.len
	mut event := C.epoll_event{}
	assert C.epoll_wait(epoll_fd, &event, 1, 1000) == 1
	assert unsafe { event.data.fd } == server_fd
	assert (unsafe { event.events } & u32(C.EPOLLIN)) != 0
	assert cs.read_buf.len == 0
	C.close(server_fd)
	C.close(client_fd)
}

fn test_handle_writable_resumes_parked_batch_and_bad_framing() ! {
	server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: edge_ok_handler
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	mut w := new_edge_worker(server, epoll_fd)

	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	server_fd := sockets[0]
	client_fd := sockets[1]
	set_blocking(server_fd, false)
	set_blocking(client_fd, false)
	assert add_fd_to_epoll(epoll_fd, server_fd, u32(C.EPOLLOUT | C.EPOLLET)) == 0
	mut cs := state_for(mut w, server_fd)
	cs.write_buf << 'HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: keep-alive\r\n\r\nok'.bytes()
	partial := 'GET /partial HTTP/1.1\r\nHost'
	cs.read_buf << partial.bytes()
	handle_writable(mut w, server_fd)
	assert recv_edge_available(client_fd).ends_with('ok')
	assert cs.read_buf.bytestr() == partial
	assert w.conns[server_fd] != unsafe { nil }
	assert w.parked == 1
	close_conn(mut w, server_fd)
	assert w.parked == 0
	C.close(client_fd)

	mut sockets2 := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets2[0]) == 0
	server_fd2 := sockets2[0]
	client_fd2 := sockets2[1]
	set_blocking(server_fd2, false)
	set_blocking(client_fd2, false)
	assert add_fd_to_epoll(epoll_fd, server_fd2, u32(C.EPOLLOUT | C.EPOLLET)) == 0
	mut cs2 := state_for(mut w, server_fd2)
	cs2.write_buf << 'HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: keep-alive\r\n\r\nok'.bytes()
	cs2.read_buf << 'POST / HTTP/1.1\r\nContent-Length: 4\r\nContent-Length: 0\r\n\r\n'.bytes()
	handle_writable(mut w, server_fd2)
	responses := recv_edge_available(client_fd2)
	assert responses.contains('ok'), responses
	assert responses.contains('400 Bad Request'), responses
	assert w.conns[server_fd2] == unsafe { nil }
	assert server.active_request_count() == 0
	C.close(client_fd2)
}

fn test_close_worker_clients_closes_all_tracked_sockets() ! {
	server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: edge_ok_handler
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	mut w := new_edge_worker(server, epoll_fd)
	mut servers := []int{}
	mut clients := []int{}
	for _ in 0 .. 2 {
		mut sockets := [2]i32{}
		assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
		server_fd := sockets[0]
		client_fd := sockets[1]
		set_blocking(server_fd, false)
		assert add_fd_to_epoll(epoll_fd, server_fd, u32(C.EPOLLIN | C.EPOLLET)) == 0
		servers << server_fd
		clients << client_fd
		mut cs := state_for(mut w, server_fd)
		mark_active(mut w, mut cs)
		cs.read_start_ns = 1
		cs.write_start_ns = 1
		w.parked += 2
	}
	close_worker_clients(mut w)
	assert w.parked == 0
	assert server.active_request_count() == 0
	for fd in servers {
		assert C.fcntl(fd, C.F_GETFD) == -1
		assert w.conns[fd] == unsafe { nil }
	}
	assert w.free_conns.len == 2
	for fd in clients {
		C.close(fd)
	}
}

fn test_flush_batch_closes_on_send_failure_and_file_errors() ! {
	server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: edge_ok_handler
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	mut w := new_edge_worker(server, epoll_fd)

	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	server_fd := sockets[0]
	client_fd := sockets[1]
	set_blocking(server_fd, false)
	assert add_fd_to_epoll(epoll_fd, server_fd, u32(C.EPOLLOUT | C.EPOLLET)) == 0
	mut cs := state_for(mut w, server_fd)
	cs.write_buf << 'HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok'.bytes()
	C.close(client_fd)
	assert flush_batch(mut w, server_fd, mut cs) == .closed
	assert w.conns[server_fd] == unsafe { nil }
	assert C.fcntl(server_fd, C.F_GETFD) == -1

	tmp := os.join_path(os.vtmp_dir(), 'fasthttp_linux_flush_file_error_test.txt')
	os.write_file(tmp, 'filebody')!
	defer {
		os.rm(tmp) or {}
	}
	mut sockets2 := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets2[0]) == 0
	server_fd2 := sockets2[0]
	client_fd2 := sockets2[1]
	set_blocking(server_fd2, false)
	assert add_fd_to_epoll(epoll_fd, server_fd2, u32(C.EPOLLOUT | C.EPOLLET)) == 0
	mut cs2 := state_for(mut w, server_fd2)
	open_deferred_file(mut cs2, tmp)
	assert cs2.file_fd != -1
	C.close(client_fd2)
	assert flush_batch(mut w, server_fd2, mut cs2) == .closed
	assert w.conns[server_fd2] == unsafe { nil }
	assert cs2.file_fd == -1

	empty := os.join_path(os.vtmp_dir(), 'fasthttp_linux_shrunk_file_test.txt')
	os.write_file(empty, '')!
	defer {
		os.rm(empty) or {}
	}
	mut sockets3 := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets3[0]) == 0
	server_fd3 := sockets3[0]
	client_fd3 := sockets3[1]
	set_blocking(server_fd3, false)
	assert add_fd_to_epoll(epoll_fd, server_fd3, u32(C.EPOLLOUT | C.EPOLLET)) == 0
	mut cs3 := state_for(mut w, server_fd3)
	open_deferred_file(mut cs3, empty)
	assert cs3.file_remaining == 0
	// Simulate the file shrinking after fstat(): sendfile now hits EOF with bytes promised.
	cs3.file_remaining = 1
	assert flush_batch(mut w, server_fd3, mut cs3) == .closed
	assert w.conns[server_fd3] == unsafe { nil }
	assert cs3.file_fd == -1
	C.close(client_fd3)
}

fn test_stop_accepting_and_close_setup_fds_close_handles() ! {
	mut server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: edge_ok_handler
	})!
	epoll_a := C.epoll_create1(0)
	epoll_b := C.epoll_create1(0)
	assert epoll_a >= 0 && epoll_b >= 0
	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	server.listen_fds[0] = sockets[0]
	server.epoll_fds[0] = epoll_a
	server.epoll_fds[1] = epoll_b
	assert add_fd_to_epoll(epoll_a, sockets[0], u32(C.EPOLLIN | C.EPOLLET)) == 0
	server.stop_accepting()
	assert server.listen_fds[0] == -1
	assert C.fcntl(sockets[0], C.F_GETFD) == -1
	assert C.fcntl(epoll_a, C.F_GETFD) >= 0
	server.close_setup_fds()
	assert server.epoll_fds[0] == -1
	assert server.epoll_fds[1] == -1
	assert C.fcntl(epoll_a, C.F_GETFD) == -1
	assert C.fcntl(epoll_b, C.F_GETFD) == -1
	C.close(sockets[1])
}

fn test_process_events_shutdown_closes_new_requests_and_drains_active() ! {
	big_body := 'b'.repeat(1024 * 1024)
	big_response := 'HTTP/1.1 200 OK\r\nContent-Length: ${big_body.len}\r\nConnection: keep-alive\r\n\r\n${big_body}'
	handler := fn [big_response] (req HttpRequest) !HttpResponse {
		path := req.buffer[req.path.start..req.path.start + req.path.len].bytestr()
		if path == '/big' {
			return HttpResponse{
				content: big_response.bytes()
			}
		}
		return HttpResponse{
			content: 'HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: keep-alive\r\n\r\nok'.bytes()
		}
	}
	mut server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: handler
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	listen_fd := listener.sock.handle
	send_buffer_size := 4096
	assert C.setsockopt(listen_fd, C.SOL_SOCKET, C.SO_SNDBUF, &send_buffer_size,
		sizeof(send_buffer_size)) == 0
	set_blocking(listen_fd, false)
	assert add_fd_to_epoll(epoll_fd, listen_fd, u32(C.EPOLLIN | C.EPOLLET)) == 0
	worker_thread := spawn process_events(server, epoll_fd, listen_fd)
	addr := listener.addr()!.str()

	// Keep a second idle keep-alive connection tracked before shutdown starts.
	mut idle_conn := net.dial_tcp(addr)!
	idle_conn.set_read_timeout(edge_io_timeout)
	idle_conn.set_write_timeout(edge_io_timeout)
	idle_conn.write_string('GET /normal HTTP/1.1\r\nHost: x\r\n\r\n')!
	assert read_edge_until_contains(mut idle_conn, 'ok')!.contains('200 OK')
	// The worker sends the response before it marks the request inactive. Wait for that, or
	// the count below could still belong to this request instead of the parked one.
	assert wait_for_active_requests(server, 0) == 0

	// A parked large response keeps active_request_count() > 0 during shutdown.
	mut active_conn := net.dial_tcp(addr)!
	active_conn.set_read_timeout(edge_io_timeout)
	active_conn.set_write_timeout(edge_io_timeout)
	active_conn.write_string('GET /big HTTP/1.1\r\nHost: x\r\n\r\n')!
	assert wait_for_active_requests(server, 1) == 1

	mut shutting_down := server.shutting_down
	shutting_down.store(true)
	idle_conn.write_string('GET /after-shutdown HTTP/1.1\r\nHost: x\r\n\r\n')!
	// The idle peer was closed without being served; the parked response still drains.
	mut idle_buf := []u8{len: 16}
	idle_bytes := idle_conn.read(mut idle_buf) or { -1 }
	assert idle_bytes <= 0
	assert server.active_request_count() == 1

	linger := EdgeLinger{
		l_onoff:  1
		l_linger: 0
	}
	assert C.setsockopt(active_conn.sock.handle, C.SOL_SOCKET, C.SO_LINGER, &linger,
		sizeof(linger)) == 0
	C.close(active_conn.sock.handle)
	worker_thread.wait()
	idle_conn.close()!
	listener.close() or {}
	C.close(epoll_fd)
}

fn test_process_events_handles_hangup_and_stale_readiness() ! {
	mut server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: edge_ok_handler
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	listen_fd := listener.sock.handle
	set_blocking(listen_fd, false)
	assert add_fd_to_epoll(epoll_fd, listen_fd, u32(C.EPOLLIN | C.EPOLLET)) == 0
	worker_thread := spawn process_events(server, epoll_fd, listen_fd)

	mut conn := net.dial_tcp(listener.addr()!.str())!
	conn.set_read_timeout(edge_io_timeout)
	conn.set_write_timeout(edge_io_timeout)
	conn.write_string('GET / HTTP/1.1\r\nHost: x\r\n\r\n')!
	response := read_edge_until_contains(mut conn, 'ok')!
	assert response.contains('200 OK'), response
	linger := EdgeLinger{
		l_onoff:  1
		l_linger: 0
	}
	assert C.setsockopt(conn.sock.handle, C.SOL_SOCKET, C.SO_LINGER, &linger, sizeof(linger)) == 0
	// net.TcpConn.close() shuts down gracefully first; close the raw fd so SO_LINGER
	// sends RST and the worker observes EPOLLHUP/EPOLLERR.
	C.close(conn.sock.handle)
	time.sleep(200 * time.millisecond)

	// An epoll event for an fd the worker does not track must be ignored,
	// including EPOLLHUP/EPOLLERR so an unrelated fd is never written to or closed.
	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	set_blocking(sockets[0], false)
	assert add_fd_to_epoll(epoll_fd, sockets[0], u32(C.EPOLLIN | C.EPOLLET)) == 0
	msg := 'x'
	assert C.send(sockets[1], msg.str, msg.len, C.MSG_NOSIGNAL) == msg.len
	time.sleep(100 * time.millisecond)
	// Trigger EPOLLHUP on the untracked sockets[0] by closing its peer.
	C.close(sockets[1])
	time.sleep(150 * time.millisecond)
	// sockets[0] must still be open because the worker never owned it.
	assert C.fcntl(sockets[0], C.F_GETFD, 0) != -1
	mut shutting_down := server.shutting_down
	shutting_down.store(true)
	worker_thread.wait()
	C.close(sockets[0])
	listener.close() or {}
	C.close(epoll_fd)
}

fn test_close_conn_ignores_untracked_or_detached_fd() ! {
	mut server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: edge_ok_handler
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	mut w := Worker{
		server:   server
		epoll_fd: epoll_fd
		conns:    []&ConnState{len: conn_table_min, init: unsafe { nil }}
	}

	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	fd := int(sockets[0])
	defer {
		C.close(sockets[0])
		C.close(sockets[1])
	}
	assert add_fd_to_epoll(epoll_fd, fd, u32(C.EPOLLIN | C.EPOLLET)) == 0
	_ = state_for(mut w, fd)
	// Detach as .manual takeover (SSE/WebSocket): fd remains open and owned by caller.
	detach_conn(mut w, fd)
	assert C.fcntl(fd, C.F_GETFD, 0) != -1
	// A stale close_conn on the detached fd must be a no-op and leave fd open.
	close_conn(mut w, fd)
	assert C.fcntl(fd, C.F_GETFD, 0) != -1
	// A stale close_conn on an out-of-range or never-tracked fd must also leave it open.
	close_conn(mut w, int(sockets[1]))
	assert C.fcntl(sockets[1], C.F_GETFD, 0) != -1
}
