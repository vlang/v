// vtest build: linux
module fasthttp

// White-box tests for the epoll reactor's connection layer: pooled ConnState
// with reused buffers, HTTP/1.1 pipelining (many requests answered in one send),
// TCP-fragmented request reassembly, and keep-alive re-arm after a consumed edge.
// They drive the internal serve_conn / flush / pooling paths directly over a real
// socketpair, so no listener or port is needed.
import os
import strings
import time

fn C.socketpair(domain i32, typ i32, protocol i32, sockets &i32) i32

fn C.shutdown(fd i32, how i32) i32

fn regression_handler(_ HttpRequest) !HttpResponse {
	return HttpResponse{
		content: 'HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: keep-alive\r\n\r\nok'.bytes()
	}
}

@[unsafe]
fn new_regression_worker(server &Server, epoll_fd int) Worker {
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

// recv_available drains whatever is currently readable on a non-blocking fd.
fn recv_available(fd int) string {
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

fn test_pipelined_requests_answered_in_one_batch() ! {
	server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: regression_handler
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	server_fd := sockets[0]
	client_fd := sockets[1]
	set_blocking(server_fd, false)
	set_blocking(client_fd, false)

	mut w := new_regression_worker(server, epoll_fd)
	assert add_fd_to_epoll(epoll_fd, server_fd, u32(C.EPOLLIN | C.EPOLLET)) == 0
	mut cs := state_for(mut w, server_fd)

	// Three pipelined requests in one write.
	req := 'GET /a HTTP/1.1\r\nHost: x\r\n\r\nGET /b HTTP/1.1\r\nHost: x\r\n\r\nGET /c HTTP/1.1\r\nHost: x\r\n\r\n'
	assert C.send(client_fd, req.str, req.len, C.MSG_NOSIGNAL) == req.len

	serve_conn(mut w, server_fd, mut cs)

	// All three responses come back, and the connection stays alive (keep-alive).
	resp := recv_available(client_fd)
	assert resp.count('HTTP/1.1 200 OK') == 3, resp
	assert unsafe { w.conns[server_fd] != nil }
	assert server.active_request_count() == 0

	C.close(server_fd)
	C.close(client_fd)
}

fn test_fragmented_request_is_reassembled() ! {
	server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: regression_handler
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	server_fd := sockets[0]
	client_fd := sockets[1]
	set_blocking(server_fd, false)
	set_blocking(client_fd, false)

	mut w := new_regression_worker(server, epoll_fd)
	assert add_fd_to_epoll(epoll_fd, server_fd, u32(C.EPOLLIN | C.EPOLLET)) == 0
	mut cs := state_for(mut w, server_fd)

	// First fragment: an incomplete request head.
	part1 := 'GET /split HTTP/1.1\r\n'
	assert C.send(client_fd, part1.str, part1.len, C.MSG_NOSIGNAL) == part1.len
	serve_conn(mut w, server_fd, mut cs)
	// Nothing answered yet; the partial request is buffered and armed for timeout.
	assert cs.read_buf.len == part1.len
	assert recv_available(client_fd) == ''

	// Second fragment completes the request.
	part2 := 'Host: x\r\n\r\n'
	assert C.send(client_fd, part2.str, part2.len, C.MSG_NOSIGNAL) == part2.len
	serve_conn(mut w, server_fd, mut cs)
	resp := recv_available(client_fd)
	assert resp.contains('HTTP/1.1 200 OK'), resp
	assert cs.read_buf.len == 0 // fully consumed

	C.close(server_fd)
	C.close(client_fd)
}

fn test_half_closed_client_still_receives_buffered_response() ! {
	server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: regression_handler
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	server_fd := sockets[0]
	client_fd := sockets[1]
	set_blocking(server_fd, false)
	set_blocking(client_fd, false)

	mut w := new_regression_worker(server, epoll_fd)
	assert add_fd_to_epoll(epoll_fd, server_fd, u32(C.EPOLLIN | C.EPOLLET)) == 0
	mut cs := state_for(mut w, server_fd)
	req := 'GET /half-close HTTP/1.1\r\nHost: x\r\n\r\n'
	assert C.send(client_fd, req.str, req.len, C.MSG_NOSIGNAL) == req.len
	assert C.shutdown(client_fd, C.SHUT_WR) == 0

	serve_conn(mut w, server_fd, mut cs)
	response := recv_available(client_fd)
	assert response.contains('HTTP/1.1 200 OK'), response
	assert response.ends_with('ok'), response
	assert unsafe { w.conns[server_fd] == nil }

	C.close(client_fd)
}

fn test_keep_alive_rearms_after_consumed_edge() ! {
	server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: regression_handler
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	server_fd := sockets[0]
	client_fd := sockets[1]
	set_blocking(server_fd, false)
	set_blocking(client_fd, false)

	mut w := new_regression_worker(server, epoll_fd)
	assert add_fd_to_epoll(epoll_fd, server_fd, u32(C.EPOLLIN | C.EPOLLET)) == 0
	mut cs := state_for(mut w, server_fd)

	// First request, served over a consumed edge.
	req1 := 'GET /one HTTP/1.1\r\nHost: x\r\n\r\n'
	assert C.send(client_fd, req1.str, req1.len, C.MSG_NOSIGNAL) == req1.len
	mut event := C.epoll_event{}
	assert C.epoll_wait(epoll_fd, &event, 1, 1000) == 1
	assert unsafe { event.data.fd } == server_fd
	serve_conn(mut w, server_fd, mut cs)
	assert recv_available(client_fd).contains('HTTP/1.1 200 OK')
	// The connection stays alive and registered.
	assert unsafe { w.conns[server_fd] != nil }

	// A second request on the SAME connection fires a fresh readable edge.
	req2 := 'GET /two HTTP/1.1\r\nHost: x\r\n\r\n'
	assert C.send(client_fd, req2.str, req2.len, C.MSG_NOSIGNAL) == req2.len
	assert C.epoll_wait(epoll_fd, &event, 1, 1000) == 1
	assert unsafe { event.data.fd } == server_fd
	serve_conn(mut w, server_fd, mut cs)
	assert recv_available(client_fd).contains('HTTP/1.1 200 OK')

	C.close(server_fd)
	C.close(client_fd)
}

struct WorkerCounter {
mut:
	n int
}

fn append_ok_handler(req HttpRequest, mut out []u8, worker_state voidptr, mut ctl ResponseControl) Step {
	out << 'HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: keep-alive\r\n\r\nok'.bytes()
	return .done
}

fn append_close_handler(req HttpRequest, mut out []u8, worker_state voidptr, mut ctl ResponseControl) Step {
	out << 'HTTP/1.1 200 OK\r\nContent-Length: 3\r\n\r\nbye'.bytes()
	ctl.should_close = true
	return .done
}

fn test_append_handler_pipelining_zero_copy() ! {
	server := new_server(ServerConfig{
		family:         .ip
		port:           0
		append_handler: append_ok_handler
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	server_fd := sockets[0]
	client_fd := sockets[1]
	set_blocking(server_fd, false)
	set_blocking(client_fd, false)

	mut w := new_regression_worker(server, epoll_fd)
	assert add_fd_to_epoll(epoll_fd, server_fd, u32(C.EPOLLIN | C.EPOLLET)) == 0
	mut cs := state_for(mut w, server_fd)

	req := 'GET /a HTTP/1.1\r\nHost: x\r\n\r\nGET /b HTTP/1.1\r\nHost: x\r\n\r\n'
	assert C.send(client_fd, req.str, req.len, C.MSG_NOSIGNAL) == req.len
	serve_conn(mut w, server_fd, mut cs)
	resp := recv_available(client_fd)
	assert resp.count('HTTP/1.1 200 OK') == 2, resp
	// keep-alive: connection stays open
	assert unsafe { w.conns[server_fd] != nil }

	C.close(server_fd)
	C.close(client_fd)
}

fn test_append_handler_should_close() ! {
	server := new_server(ServerConfig{
		family:         .ip
		port:           0
		append_handler: append_close_handler
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	server_fd := sockets[0]
	client_fd := sockets[1]
	set_blocking(server_fd, false)
	set_blocking(client_fd, false)

	mut w := new_regression_worker(server, epoll_fd)
	assert add_fd_to_epoll(epoll_fd, server_fd, u32(C.EPOLLIN | C.EPOLLET)) == 0
	mut cs := state_for(mut w, server_fd)

	req := 'GET /a HTTP/1.1\r\nHost: x\r\n\r\n'
	assert C.send(client_fd, req.str, req.len, C.MSG_NOSIGNAL) == req.len
	serve_conn(mut w, server_fd, mut cs)
	assert recv_available(client_fd).contains('bye')
	// should_close: the connection was closed and its slot freed.
	assert unsafe { w.conns[server_fd] == nil }

	C.close(client_fd)
}

fn test_new_server_requires_exactly_one_handler() {
	// Neither handler set → error.
	if _ := new_server(ServerConfig{ port: 0 }) {
		assert false, 'expected an error when no handler is set'
	}
	// Both set → error.
	if _ := new_server(ServerConfig{
		port:           0
		handler:        regression_handler
		append_handler: append_ok_handler
	}) {
		assert false, 'expected an error when both handlers are set'
	}
}

fn test_worker_state_reaches_handler() ! {
	wc := &WorkerCounter{}
	make_state := fn [wc] () voidptr {
		return wc
	}
	handler := fn (req HttpRequest) !HttpResponse {
		mut c := unsafe { &WorkerCounter(req.worker_state) }
		c.n++
		return HttpResponse{
			content: 'HTTP/1.1 200 OK\r\nContent-Length: 0\r\nConnection: keep-alive\r\n\r\n'.bytes()
		}
	}
	server := new_server(ServerConfig{
		family:     .ip
		port:       0
		handler:    handler
		make_state: make_state
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	server_fd := sockets[0]
	client_fd := sockets[1]
	set_blocking(server_fd, false)
	set_blocking(client_fd, false)

	mut w := new_regression_worker(server, epoll_fd)
	// Mirror what process_events does once per worker thread.
	w.worker_state = server.make_state()
	assert add_fd_to_epoll(epoll_fd, server_fd, u32(C.EPOLLIN | C.EPOLLET)) == 0
	mut cs := state_for(mut w, server_fd)

	req := 'GET /a HTTP/1.1\r\nHost: x\r\n\r\nGET /b HTTP/1.1\r\nHost: x\r\n\r\n'
	assert C.send(client_fd, req.str, req.len, C.MSG_NOSIGNAL) == req.len
	serve_conn(mut w, server_fd, mut cs)
	assert recv_available(client_fd).count('HTTP/1.1 200 OK') == 2
	// Both requests saw the SAME per-worker state instance.
	assert wc.n == 2

	C.close(server_fd)
	C.close(client_fd)
}

fn test_pipelined_request_behind_file_response_is_served() ! {
	tmp := os.join_path(os.vtmp_dir(), 'fasthttp_pipe_file_test.txt')
	os.write_file(tmp, 'FILEBODY')!
	defer {
		os.rm(tmp) or {}
	}
	file_handler := fn [tmp] (req HttpRequest) !HttpResponse {
		path := req.buffer[req.path.start..req.path.start + req.path.len].bytestr()
		if path == '/file' {
			return HttpResponse{
				content:       'HTTP/1.1 200 OK\r\nContent-Length: 8\r\nConnection: keep-alive\r\n\r\n'.bytes()
				content_owned: true
				file_path:     tmp
			}
		}
		return HttpResponse{
			content:       'HTTP/1.1 200 OK\r\nContent-Length: 5\r\nConnection: keep-alive\r\n\r\nafter'.bytes()
			content_owned: true
		}
	}
	server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: file_handler
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	server_fd := sockets[0]
	client_fd := sockets[1]
	set_blocking(server_fd, false)
	set_blocking(client_fd, false)

	mut w := new_regression_worker(server, epoll_fd)
	assert add_fd_to_epoll(epoll_fd, server_fd, u32(C.EPOLLIN | C.EPOLLET)) == 0
	mut cs := state_for(mut w, server_fd)

	// A file response with a normal request pipelined right behind it.
	req := 'GET /file HTTP/1.1\r\nHost: x\r\n\r\nGET /next HTTP/1.1\r\nHost: x\r\n\r\n'
	assert C.send(client_fd, req.str, req.len, C.MSG_NOSIGNAL) == req.len
	serve_conn(mut w, server_fd, mut cs)
	resp := recv_available(client_fd)
	// The file body was streamed AND the request pipelined behind it was served.
	assert resp.contains('FILEBODY'), resp
	assert resp.contains('after'), resp

	C.close(server_fd)
	C.close(client_fd)
}

fn test_blocked_file_response_stays_a_pipeline_boundary() ! {
	file_size := 2 * 1024 * 1024
	tmp := os.join_path(os.vtmp_dir(), 'fasthttp_blocked_pipe_file_test.txt')
	os.write_file(tmp, strings.repeat(`x`, file_size))!
	defer {
		os.rm(tmp) or {}
	}
	mut handled := &WorkerCounter{}
	file_handler := fn [tmp, file_size, mut handled] (req HttpRequest) !HttpResponse {
		handled.n++
		path := req.buffer[req.path.start..req.path.start + req.path.len].bytestr()
		if path == '/file' {
			return HttpResponse{
				content:   'HTTP/1.1 200 OK\r\nContent-Length: ${file_size}\r\nConnection: keep-alive\r\n\r\n'.bytes()
				file_path: tmp
			}
		}
		return HttpResponse{
			content: 'HTTP/1.1 200 OK\r\nContent-Length: 5\r\nConnection: keep-alive\r\n\r\nafter'.bytes()
		}
	}
	server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: file_handler
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	server_fd := sockets[0]
	client_fd := sockets[1]
	send_buffer_size := 4096
	assert C.setsockopt(server_fd, C.SOL_SOCKET, C.SO_SNDBUF, &send_buffer_size, sizeof(send_buffer_size)) == 0
	set_blocking(server_fd, false)
	set_blocking(client_fd, false)

	mut w := new_regression_worker(server, epoll_fd)
	assert add_fd_to_epoll(epoll_fd, server_fd, u32(C.EPOLLIN | C.EPOLLET)) == 0
	mut cs := state_for(mut w, server_fd)
	req := 'GET /file HTTP/1.1\r\nHost: x\r\n\r\nGET /next HTTP/1.1\r\nHost: x\r\n\r\n'
	assert C.send(client_fd, req.str, req.len, C.MSG_NOSIGNAL) == req.len
	serve_conn(mut w, server_fd, mut cs)
	assert handled.n == 1
	assert cs.file_fd != -1
	assert cs.read_buf.len > 0

	mut response_chunks := []string{}
	for _ in 0 .. 64 {
		response_chunks << recv_available(client_fd)
		if handled.n == 2 && !has_pending_response(cs) {
			break
		}
		handle_writable(mut w, server_fd)
	}
	response_chunks << recv_available(client_fd)
	response := response_chunks.join('')
	assert handled.n == 2
	assert response.count('HTTP/1.1 200 OK') == 2, response[..if response.len < 512 {
		response.len
	} else {
		512
	}]
	assert response.ends_with('after')
	assert cs.file_fd == -1
	assert cs.read_buf.len == 0

	C.close(server_fd)
	C.close(client_fd)
}

// A zero-length file response leaves cs.file_fd open with file_remaining == 0.
// flush_batch must still close it (guarding on file_fd, not file_remaining), or the
// descriptor leaks; on a keep-alive connection two empty-file responses would then
// orphan the first fd. This drives two pipelined empty-file responses and asserts
// the fd is reset each time and the connection survives.
fn test_zero_length_file_response_does_not_leak_fd() ! {
	tmp := os.join_path(os.vtmp_dir(), 'fasthttp_zero_file_test.txt')
	os.write_file(tmp, '')!
	defer {
		os.rm(tmp) or {}
	}
	empty_file_handler := fn [tmp] (req HttpRequest) !HttpResponse {
		return HttpResponse{
			content:       'HTTP/1.1 200 OK\r\nContent-Length: 0\r\nConnection: keep-alive\r\n\r\n'.bytes()
			content_owned: true
			file_path:     tmp
		}
	}
	server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: empty_file_handler
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	server_fd := sockets[0]
	client_fd := sockets[1]
	set_blocking(server_fd, false)
	set_blocking(client_fd, false)

	mut w := new_regression_worker(server, epoll_fd)
	assert add_fd_to_epoll(epoll_fd, server_fd, u32(C.EPOLLIN | C.EPOLLET)) == 0
	mut cs := state_for(mut w, server_fd)

	// Two empty-file responses pipelined on one connection: the first fd must be
	// closed (file_fd reset) before the second is opened, and both must be answered.
	req := 'GET /f1 HTTP/1.1\r\nHost: x\r\n\r\nGET /f2 HTTP/1.1\r\nHost: x\r\n\r\n'
	assert C.send(client_fd, req.str, req.len, C.MSG_NOSIGNAL) == req.len
	serve_conn(mut w, server_fd, mut cs)
	resp := recv_available(client_fd)
	// Both zero-length responses came back (headers only, no body bytes).
	assert resp.count('HTTP/1.1 200 OK') == 2, resp
	// The deferred-file fd was drained and reset, not left dangling.
	assert cs.file_fd == -1
	assert cs.file_remaining == 0
	// keep-alive: connection is still open.
	assert unsafe { w.conns[server_fd] != nil }

	C.close(server_fd)
	C.close(client_fd)
}

const sigpipe_handler_probe = 'V_FASTHTTP_SIGPIPE_HANDLER_PROBE'

fn record_sigpipe_handler(_ os.Signal) {
	// Called directly by the test, never from an actual signal context.
	os.setenv(sigpipe_handler_probe, 'called', true)
}

@[unsafe]
fn current_thread_blocks_sigpipe() bool {
	mut current_mask := C.sigset_t{}
	if C.pthread_sigmask(C.SIG_SETMASK, unsafe { nil }, &current_mask) != 0 {
		return true
	}
	return C.sigismember(&current_mask, C.SIGPIPE) == 1
}

fn current_thread_has_pending_sigpipe() bool {
	mut pending_set := C.sigset_t{}
	return C.sigpending(&pending_set) == 0 && C.sigismember(&pending_set, C.SIGPIPE) == 1
}

fn sendfile_with_scoped_sigpipe_mask(socket_fd int, file_fd int) bool {
	if current_thread_blocks_sigpipe() {
		return false
	}
	mut offset := i64(0)
	sent := sendfile_without_sigpipe(socket_fd, file_fd, &offset, 1)
	sendfile_errno := C.errno
	return sent == -1 && sendfile_errno == C.EPIPE && !current_thread_blocks_sigpipe()
		&& !current_thread_has_pending_sigpipe()
}

// https://github.com/vlang/v/issues/28033
fn test_sendfile_to_disconnected_client_preserves_sigpipe_handler() ! {
	tmp := os.join_path(os.vtmp_dir(), 'fasthttp_sigpipe_file_test.txt')
	os.write_file(tmp, 'x')!
	defer {
		os.rm(tmp) or {}
	}
	mut file := os.open(tmp)!
	defer {
		file.close()
	}
	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	server_fd := sockets[0]
	client_fd := sockets[1]
	C.close(client_fd)
	defer {
		C.close(server_fd)
	}

	os.unsetenv(sigpipe_handler_probe)
	previous_handler := os.signal_opt(.pipe, record_sigpipe_handler)!
	defer {
		os.signal_opt(.pipe, previous_handler) or {}
		os.unsetenv(sigpipe_handler_probe)
	}
	worker := spawn sendfile_with_scoped_sigpipe_mask(server_fd, file.fd)
	assert worker.wait()

	installed_handler := os.signal_opt(.pipe, previous_handler)!
	assert !isnil(installed_handler)
	installed_handler(.pipe)
	assert os.getenv(sigpipe_handler_probe) == 'called'
}

// A .reusable takeover writes its response directly to the socket. If an earlier
// pipelined response is still buffered in write_buf, flushing it afterwards would
// reverse HTTP/1.1 response order. The reactor enforces the "takeover is the sole
// response in its burst" contract by dropping the connection instead of emitting
// out-of-order bytes. This drives a normal request followed by a .reusable takeover
// in one read burst and asserts the connection is closed.
fn reorder_takeover_handler(req HttpRequest, mut out []u8, worker_state voidptr, mut ctl ResponseControl) Step {
	path := req.buffer[req.path.start..req.path.start + req.path.len].bytestr()
	if path == '/takeover' {
		// Simulate a reusable takeover: write directly to the socket (as veb does via
		// its blocking TcpConn) and DO NOT append to `out`.
		direct := 'HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: keep-alive\r\n\r\nTO'
		C.send(req.client_conn_fd, direct.str, direct.len, C.MSG_NOSIGNAL)
		ctl.takeover_mode = .reusable
		return .done
	}
	// Normal response: buffered into `out` (still pending when the takeover runs).
	out << 'HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: keep-alive\r\n\r\nno'.bytes()
	return .done
}

fn test_reusable_takeover_behind_buffered_response_closes() ! {
	server := new_server(ServerConfig{
		family:         .ip
		port:           0
		append_handler: reorder_takeover_handler
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	server_fd := sockets[0]
	client_fd := sockets[1]
	set_blocking(server_fd, false)
	set_blocking(client_fd, false)

	mut w := new_regression_worker(server, epoll_fd)
	assert add_fd_to_epoll(epoll_fd, server_fd, u32(C.EPOLLIN | C.EPOLLET)) == 0
	mut cs := state_for(mut w, server_fd)

	// Normal request, then a .reusable takeover pipelined right behind it. The
	// normal response is buffered when the takeover writes directly to the socket.
	req := 'GET /normal HTTP/1.1\r\nHost: x\r\n\r\nGET /takeover HTTP/1.1\r\nHost: x\r\n\r\n'
	assert C.send(client_fd, req.str, req.len, C.MSG_NOSIGNAL) == req.len
	serve_conn(mut w, server_fd, mut cs)
	// The reactor refuses to reorder: the connection is closed and its slot freed.
	assert unsafe { w.conns[server_fd] == nil }

	C.close(client_fd)
}

fn test_conn_state_is_pooled_with_buffers_retained() ! {
	server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: regression_handler
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	server_fd := sockets[0]
	client_fd := sockets[1]
	set_blocking(server_fd, false)

	mut w := new_regression_worker(server, epoll_fd)
	assert add_fd_to_epoll(epoll_fd, server_fd, u32(C.EPOLLIN | C.EPOLLET)) == 0
	mut cs := state_for(mut w, server_fd)
	read_cap := cs.read_buf.cap
	write_cap := cs.write_buf.cap
	assert read_cap == read_buf_cap
	assert write_cap == write_buf_cap

	// Closing the connection retires its ConnState to the free-list (fd is closed
	// by close_conn), keeping the buffers.
	close_conn(mut w, server_fd)
	assert w.free_conns.len == 1
	assert unsafe { w.conns[server_fd] == nil }
	pooled := w.free_conns[0]
	assert pooled.read_buf.len == 0
	assert pooled.read_buf.cap == read_cap
	assert pooled.write_buf.cap == write_cap

	// The next connection reuses the pooled state (same buffers, no reallocation).
	reused := state_for(mut w, server_fd)
	assert w.free_conns.len == 0
	assert reused == pooled

	C.close(client_fd)
}

fn test_consumed_large_read_buffer_preserves_pipelined_request() {
	consumed := strings.repeat(`x`, 128 * 1024)
	pending := 'GET /next HTTP/1.1\r\nHost: x\r\n\r\n'
	mut cs := ConnState{
		read_buf: (consumed + pending).bytes()
	}
	assert cs.read_buf.cap > max_pooled_read_cap
	initial_data := cs.read_buf.data
	initial_cap := cs.read_buf.cap
	compact_read_buf(mut cs, consumed.len)
	assert cs.read_buf.bytestr() == pending
	$if prealloc {
		assert cs.read_buf.data == initial_data
		assert cs.read_buf.cap == initial_cap
	} $else {
		assert cs.read_buf.cap == read_buf_cap
	}
	compact_read_buf(mut cs, pending.len)
	assert cs.read_buf.len == 0
}

fn test_drained_large_write_buffer_shrinks_on_keep_alive() ! {
	server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: regression_handler
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	defer {
		C.close(sockets[0])
		C.close(sockets[1])
	}
	mut w := new_regression_worker(server, epoll_fd)
	assert add_fd_to_epoll(epoll_fd, sockets[0], u32(C.EPOLLIN | C.EPOLLET)) == 0
	mut cs := state_for(mut w, sockets[0])
	cs.write_buf = []u8{cap: 128 * 1024}
	response := 'HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok'
	cs.write_buf << response.bytes()
	initial_data := cs.write_buf.data
	initial_cap := cs.write_buf.cap
	assert flush_batch(mut w, sockets[0], mut cs) == .drained
	assert recv_available(sockets[1]) == response
	assert cs.write_buf.len == 0
	$if prealloc {
		assert cs.write_buf.data == initial_data
		assert cs.write_buf.cap == initial_cap
	} $else {
		assert cs.write_buf.cap == write_buf_cap
	}
}

fn test_closed_and_detached_connection_pools_are_bounded() ! {
	server := new_server(ServerConfig{
		family:  .ip
		port:    0
		handler: regression_handler
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	for detach in [false, true] {
		mut w := new_regression_worker(server, epoll_fd)
		mut servers := []int{}
		mut clients := []int{}
		for _ in 0 .. max_pooled_conns + 4 {
			mut sockets := [2]i32{}
			assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
			assert add_fd_to_epoll(epoll_fd, sockets[0], u32(C.EPOLLIN | C.EPOLLET)) == 0
			servers << int(sockets[0])
			clients << int(sockets[1])
			mut cs := state_for(mut w, sockets[0])
			cs.read_buf = []u8{len: 1, cap: 128 * 1024}
			cs.write_buf = []u8{len: 1, cap: 128 * 1024}
		}
		for i, fd in servers {
			if detach {
				detach_conn(mut w, fd)
				C.close(fd)
			} else {
				close_conn(mut w, fd)
			}
			C.close(clients[i])
			assert unsafe { w.conns[fd] == nil }
			$if prealloc {
				assert w.free_conns.len == i + 1
			} $else {
				assert w.free_conns.len <= max_pooled_conns
			}
		}
		$if prealloc {
			assert w.free_conns.len == max_pooled_conns + 4
		} $else {
			assert w.free_conns.len == max_pooled_conns
		}
		for cs in w.free_conns {
			assert cs.read_buf.len == 0
			assert cs.write_buf.len == 0
			$if prealloc {
				assert cs.read_buf.cap == 128 * 1024
				assert cs.write_buf.cap == 128 * 1024
			} $else {
				assert cs.read_buf.cap == read_buf_cap
				assert cs.write_buf.cap == write_buf_cap
			}
		}
	}
}

@[unsafe]
fn test_prealloc_reuses_states_and_buffers_after_repeated_bursts() {
	$if prealloc {
		count := max_pooled_conns + 4
		mut w := Worker{
			conns: []&ConnState{len: conn_table_min, init: unsafe { nil }}
		}
		mut states := []&ConnState{cap: count}
		mut read_data := []voidptr{cap: count}
		mut write_data := []voidptr{cap: count}
		// Warm one burst above the normal pool limit, then require allocation-free reuse.
		for fd in 1 .. count + 1 {
			cs := state_for(mut w, fd)
			states << cs
			read_data << cs.read_buf.data
			write_data << cs.write_buf.data
		}
		for fd in 1 .. count + 1 {
			mut cs := w.conns[fd]
			w.conns[fd] = unsafe { nil }
			recycle_conn_state(mut w, mut cs)
		}
		assert w.free_conns.len == count
		before := prealloc_stats_snapshot()
		for _ in 0 .. 3 {
			for fd in 1 .. count + 1 {
				cs := state_for(mut w, fd)
				i := states.index(cs)
				assert i >= 0
				assert cs.read_buf.data == read_data[i]
				assert cs.write_buf.data == write_data[i]
			}
			for fd in 1 .. count + 1 {
				mut cs := w.conns[fd]
				w.conns[fd] = unsafe { nil }
				recycle_conn_state(mut w, mut cs)
			}
			assert w.free_conns.len == count
		}
		after := prealloc_stats_snapshot()
		if before.enabled {
			assert after.allocation_count == before.allocation_count
		}
	}
}

fn test_timeout_sweep_is_throttled_across_ready_batches() ! {
	server := new_server(ServerConfig{
		family:             .ip
		port:               0
		handler:            regression_handler
		timeout_in_seconds: 1
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	defer { C.close(sockets[1]) }
	mut w := new_regression_worker(server, epoll_fd)
	mut cs := state_for(mut w, sockets[0])
	cs.read_buf << u8(`G`)
	mark_read_deadline(mut w, mut cs)
	// Use an expired deadline to observe whether a scan happened without sleeps.
	cs.read_start_ns = time.sys_mono_now() - 2 * time.second
	// Stay throttled even if the scheduler delays the next call on a loaded runner.
	w.last_timeout_sweep_ns = time.sys_mono_now() + time.hour
	previous_sweep := w.last_timeout_sweep_ns
	sweep_timeouts(mut w, i64(time.sys_mono_now()))
	assert w.last_timeout_sweep_ns == previous_sweep
	assert unsafe { w.conns[sockets[0]] != nil }
	w.last_timeout_sweep_ns = 0
	sweep_timeouts(mut w, i64(time.sys_mono_now()))
	assert w.last_timeout_sweep_ns > 0
	assert unsafe { w.conns[sockets[0]] == nil }
	assert w.parked == 0
}

fn test_timeout_sweep_judges_write_deadlines_at_poll_time() ! {
	server := new_server(ServerConfig{
		family:             .ip
		port:               0
		handler:            regression_handler
		timeout_in_seconds: 1
	})!
	epoll_fd := C.epoll_create1(0)
	assert epoll_fd >= 0
	defer { C.close(epoll_fd) }
	mut sockets := [2]i32{}
	assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sockets[0]) == 0
	defer { C.close(sockets[1]) }
	mut w := new_regression_worker(server, epoll_fd)
	mut cs := state_for(mut w, sockets[0])
	parked_at := i64(time.sys_mono_now()) - i64(2 * time.second)
	cs.write_start_ns = parked_at
	w.parked++
	// Another request's handler kept the worker busy past the deadline, but
	// epoll_wait returned before it expired: the parked peer may have drained its
	// socket meanwhile, and only the next epoll_wait can report that.
	sweep_timeouts(mut w, parked_at + i64(500 * time.millisecond))
	assert w.last_timeout_sweep_ns > 0
	assert unsafe { w.conns[sockets[0]] != nil }
	w.last_timeout_sweep_ns = 0
	sweep_timeouts(mut w, i64(time.sys_mono_now()))
	assert unsafe { w.conns[sockets[0]] == nil }
	assert w.parked == 0
}
