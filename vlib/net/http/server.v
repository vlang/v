// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module http

import io
import net
import sync
import time
import runtime

// ServerStatus is the current status of the server.
// .closed means that the server is completely inactive (the default on creation, and after calling .close()).
// .running means that the server is active and serving (after .listen_and_serve()).
// .stopped means that the server is not active but still listening (after .stop() ).

pub enum ServerStatus {
	closed
	running
	stopped
}

pub interface Handler {
mut:
	handle(Request) Response
}

pub const default_server_port = 9009

pub const default_https_server_port = 9043

// default_max_http1_request_body_size is the default HTTP/1.1 request body limit.
pub const default_max_http1_request_body_size = 8 * 1024 * 1024

// default_max_http1_request_head_size is the maximum size of an HTTP/1 request line and headers.
pub const default_max_http1_request_head_size = 64 * 1024

// default_http1_request_head_timeout is the total time allowed to read an HTTP/1 request head.
pub const default_http1_request_head_timeout = 30 * time.second

const http1_request_body_too_large_response = 'HTTP/1.1 413 Request Entity Too Large\r\nContent-Length: 0\r\nConnection: close\r\n\r\n'

const http1_request_head_too_large_response = 'HTTP/1.1 431 Request Header Fields Too Large\r\nContent-Length: 0\r\nConnection: close\r\n\r\n'

const http1_bad_request_response = 'HTTP/1.1 400 Bad Request\r\nContent-Length: 0\r\nConnection: close\r\n\r\n'

@[heap]
pub struct Server {
mut:
	state           ServerStatus = .closed
	listener_opened bool
	// worker_ch carries accepted connections to the workers. It is created
	// by listen_and_serve and closed by shutdown, which lets idle workers
	// finish.
	worker_ch chan &net.TcpConn
	// worker_threads runs the workers created by listen_and_serve, so
	// shutdown can wait for them.
	worker_threads []thread
	// active_conns tracks the connections workers are currently serving,
	// keyed by socket handle, so shutdown can abort them.
	active_conns map[int]&net.TcpConn
	// conn_mu guards active_conns and the closed-state registration check.
	conn_mu &sync.Mutex = sync.new_mutex()
	// push_mu serializes the accept loop's non-blocking channel push against
	// shutdown's channel close, so no push is ever in flight during the
	// close. The push never blocks while holding it.
	push_mu &sync.Mutex = sync.new_mutex()
pub mut:
	addr         string        = ':${default_server_port}'
	handler      Handler       = DebugHandler{}
	read_timeout time.Duration = 30 * time.second
	// read_header_timeout bounds the total time to receive an HTTP/1 request line and headers; 0 disables the deadline.
	read_header_timeout     time.Duration = default_http1_request_head_timeout
	write_timeout           time.Duration = 30 * time.second
	accept_timeout          time.Duration = 30 * time.second
	tls_handshake_timeout   time.Duration = 30 * time.second // fallback handshake budget used when accept_timeout is zero or net.infinite_timeout; ignored on non-TLS servers
	pool_channel_slots      int           = 1024
	worker_num              int           = runtime.nr_jobs()
	max_keep_alive_requests int           = 100 // max requests per keep-alive connection (0 = unlimited)
	// max_http1_request_body_size caps HTTP/1.1 request bodies before allocation; 0 means unlimited.
	max_http1_request_body_size int             = default_max_http1_request_body_size
	listener                    net.TcpListener = net.TcpListener{
		sock: net.TcpSocket{
			Socket: net.Socket{
				handle: -1
			}
		}
	}

	// TLS termination: when both `cert` and `cert_key` are set, the server
	// accepts HTTPS connections instead of plain HTTP. With
	// `in_memory_verification = true`, `cert` and `cert_key` are PEM strings;
	// otherwise they are filesystem paths. Currently implemented on the
	// default mbedtls backend; building with `-d use_openssl` reports a clear
	// runtime error from listen_and_serve.
	cert                   string
	cert_key               string
	in_memory_verification bool
	enable_http2           bool // opt in to HTTP/2. On the TLS listener, advertises ALPN `h2, http/1.1`; clients that select `h2` are served by the HTTP/2 driver, others keep the existing HTTP/1.1 path. On the plain listener, opts into prior-knowledge cleartext h2c (RFC 9113 §3.4): a connection whose first bytes are the HTTP/2 client preface is served by the HTTP/2 driver, others are parsed as HTTP/1.1 as before. A `Server` only ever runs one listener (see listen_and_serve), so one flag unambiguously covers both.

	on_running fn (mut s Server) = unsafe { nil } // Blocking cb. If set, ran by the web server on transitions to its .running state.
	on_stopped fn (mut s Server) = unsafe { nil } // Blocking cb. If set, ran by the web server on transitions to its .stopped state.
	on_closed  fn (mut s Server) = unsafe { nil } // Blocking cb. If set, ran by the web server on transitions to its .closed state.

	show_startup_message bool = true // set to false, to remove the default `Listening on ...` message.
}

// listen_and_serve listens on `s.addr`, or uses an explicitly supplied TCP listener, and
// uses `s.parse_and_respond` to handle requests on incoming connections with `s.handler`.
pub fn (mut s Server) listen_and_serve() {
	s.listen_and_serve_with_head_observer(unsafe { nil })
}

// The private observer is called only in test builds, after the worker installs
// its request-head deadline. Production listeners use the same path with nil.
fn (mut s Server) listen_and_serve_with_head_observer(head_observer fn (string)) {
	if s.max_http1_request_body_size < 0 {
		eprintln('invalid max_http1_request_body_size `${s.max_http1_request_body_size}`, it should be 0 (unlimited) or a positive number of bytes')
		return
	}
	if s.read_header_timeout < 0 && s.read_header_timeout != net.infinite_timeout {
		eprintln('invalid read_header_timeout `${s.read_header_timeout}`, it should be 0 (no limit) or a positive duration')
		return
	}
	if s.handler is DebugHandler {
		eprintln('Server handler not set, using debug handler')
	}

	if s.cert != '' && s.cert_key != '' {
		s.listen_and_serve_tls()
		return
	}

	if s.listener.sock.handle == -1 {
		listening_address := if s.addr == '' || s.addr == ':0' { 'localhost:0' } else { s.addr }
		listen_family := net.AddrFamily.ip
		// listen_family := $if windows { net.AddrFamily.ip } $else { net.AddrFamily.ip6 }
		s.listener = net.listen_tcp(listen_family, listening_address) or {
			eprintln('Listening on ${s.addr} failed, err: ${err}')
			return
		}
	}
	l := s.listener.addr() or {
		eprintln('Failed getting listener address, err: ${err}')
		return
	}
	s.addr = l.str()
	s.listener_opened = true
	s.listener.set_accept_timeout(s.accept_timeout)

	// Create tcp connection channel
	s.worker_ch = chan &net.TcpConn{cap: s.pool_channel_slots}
	// Create workers
	s.worker_threads = []thread{cap: s.worker_num}
	for wid in 0 .. s.worker_num {
		s.worker_threads << new_handler_worker(wid, s.worker_ch, s.handler, s.max_keep_alive_requests,
			s.enable_http2, s.max_http1_request_body_size, s.read_header_timeout, head_observer, s)
	}

	if s.show_startup_message {
		println('Listening on http://${s.addr}/')
		flush_stdout()
	}

	time.sleep(20 * time.millisecond)
	s.state = .running
	if s.on_running != unsafe { nil } {
		s.on_running(mut s)
	}
	for s.state == .running {
		mut conn := s.listener.accept_only() or {
			if err.code() == net.err_timed_out_code {
				// Skip network timeouts, they are normal
				continue
			}
			eprintln('accept() failed, reason: ${err}; skipping')
			time.sleep(10 * time.millisecond)
			continue
		}
		conn.set_read_timeout(s.read_timeout)
		conn.set_write_timeout(s.write_timeout)
		// Push without ever blocking while holding push_mu: shutdown takes
		// the same mutex to close the channel, so a full queue can never
		// delay it. The state is re-checked under the mutex, so a connection
		// accepted just before the close is dropped here instead.
		mut queued := false
		for s.state == .running {
			s.push_mu.lock()
			if s.state != .running {
				s.push_mu.unlock()
				break
			}
			res := s.worker_ch.try_push(conn)
			s.push_mu.unlock()
			if res == .success {
				queued = true
				break
			}
			if res == .closed {
				break
			}
			// Every worker slot is busy: wait for one to drain the queue.
			time.sleep(1 * time.millisecond)
		}
		if !queued {
			conn.close() or {}
			break
		}
	}
	if s.state == .stopped {
		s.close()
	}
}

// stop signals the server that it should not respond anymore.
@[inline]
pub fn (mut s Server) stop() {
	s.state = .stopped
	if s.on_stopped != unsafe { nil } {
		s.on_stopped(mut s)
	}
}

// close immediately closes the port and signals the server that it has been closed.
// A successfully closed listener is cleared so listen_and_serve can reopen it.
@[inline]
pub fn (mut s Server) close() {
	s.state = .closed
	if s.listener_opened {
		s.listener.close() or { return }
		s.listener.sock.handle = -1
		s.listener_opened = false
	}
	if s.on_closed != unsafe { nil } {
		s.on_closed(mut s)
	}
}

// shutdown closes the listener, aborts every accepted connection, and waits
// for the workers to finish, so no request - including one sent on an
// already-accepted keep-alive connection - is served after it returns.
// Unlike close, which only closes the listener, a shut down server is fully
// idle: workers parked in a keep-alive read observe the closed socket and
// return, queued connections are drained and closed without being served,
// and idle workers leave on the closed worker channel. Calling shutdown on a
// server that never listened is safe, and a server can be listened on again
// afterwards.
pub fn (mut s Server) shutdown() {
	s.state = .closed
	if s.listener_opened {
		s.listener.close() or {}
		s.listener.sock.handle = -1
		s.listener_opened = false
	}
	// Abort in-flight and idle keep-alive connections. register_conn checks
	// the same closed state under conn_mu, so a connection is either in this
	// snapshot or its worker refuses to serve it.
	s.close_active_conns()
	// Closing the worker channel wakes idle workers and fails the accept
	// loop's push. The accept loop never blocks while holding push_mu, so
	// shutdown cannot wait for a full queue.
	s.push_mu.lock()
	workers := s.worker_threads
	s.worker_threads = []thread{}
	if workers.len > 0 {
		s.worker_ch.close()
	}
	s.push_mu.unlock()
	for wt in workers {
		wt.wait()
	}
	if workers.len > 0 {
		// Workers drain queued connections before leaving; anything left
		// here was never picked up by a worker.
		for {
			conn := <-s.worker_ch or { break }
			conn.close() or {}
		}
	}
}

// register_conn tracks a connection its worker is about to serve. It returns
// false once the server is closed: shutdown takes its abort snapshot under
// the same mutex, so a connection is either registered before the snapshot
// (and aborted by it) or refused here (and closed by the worker without
// being served).
fn (mut s Server) register_conn(conn &net.TcpConn) bool {
	s.conn_mu.lock()
	defer {
		s.conn_mu.unlock()
	}
	if s.state != .running {
		return false
	}
	if s.active_conns.len == 0 {
		s.active_conns = map[int]&net.TcpConn{}
	}
	s.active_conns[conn.handle] = conn
	return true
}

// unregister_conn stops tracking a connection its worker finished serving.
fn (mut s Server) unregister_conn(handle int) {
	s.conn_mu.lock()
	defer {
		s.conn_mu.unlock()
	}
	if handle in s.active_conns {
		s.active_conns.delete(handle)
	}
}

// close_active_conns aborts every tracked connection without holding the
// registry mutex during the close calls.
fn (mut s Server) close_active_conns() {
	s.conn_mu.lock()
	mut conns := []&net.TcpConn{cap: s.active_conns.len}
	for _, conn in s.active_conns {
		conns << conn
	}
	s.conn_mu.unlock()
	for conn in conns {
		conn.close() or {}
	}
}

// status indicates whether the server is running, stopped, or closed.
@[inline]
pub fn (s &Server) status() ServerStatus {
	return s.state
}

// WaitTillRunningParams allows for parametrising the calls to s.wait_till_running()
@[params]
pub struct WaitTillRunningParams {
pub:
	max_retries     int = 100 // how many times to check for the status, for each single s.wait_till_running() call
	retry_period_ms int = 10  // how much time to wait between each check for the status, in milliseconds
}

// wait_till_running allows you to synchronise your calling (main) thread, with the state of the server
// (when the server is running in another thread).
// It returns an error, after params.max_retries * params.retry_period_ms
// milliseconds have passed, without that expected server transition.
pub fn (mut s Server) wait_till_running(params WaitTillRunningParams) !int {
	mut i := 0
	for s.status() != .running && i < params.max_retries {
		time.sleep(params.retry_period_ms * time.millisecond)
		i++
	}
	if i >= params.max_retries {
		return error('maximum retries reached')
	}
	time.sleep(params.retry_period_ms)
	return i
}

struct HandlerWorker {
	id                          int
	ch                          chan &net.TcpConn
	max_keep_alive_requests     int
	enable_http2                bool
	max_http1_request_body_size int
	read_header_timeout         time.Duration
	head_observer               fn (string) = unsafe { nil }
	server                      &Server
pub mut:
	handler Handler
}

fn new_handler_worker(wid int, ch chan &net.TcpConn, handler Handler, max_keep_alive_requests int, enable_http2 bool, max_http1_request_body_size int, read_header_timeout time.Duration, head_observer fn (string), server &Server) thread {
	mut w := &HandlerWorker{
		id:                          wid
		ch:                          ch
		handler:                     handler
		max_keep_alive_requests:     max_keep_alive_requests
		enable_http2:                enable_http2
		max_http1_request_body_size: max_http1_request_body_size
		read_header_timeout:         read_header_timeout
		head_observer:               head_observer
		server:                      server
	}
	return spawn w.process_requests()
}

fn (mut w HandlerWorker) process_requests() {
	for {
		mut conn := <-w.ch or { break }
		w.handle_conn(mut conn)
	}
}

fn (mut w HandlerWorker) handle_conn(mut conn net.TcpConn) {
	conn.set_sock() or {
		net.close(conn.handle) or {}
		eprintln('set_sock() failed: ${err}')
		return
	}
	if !w.server.register_conn(&conn) {
		// The server was shut down after this connection was queued: close
		// it without serving it.
		conn.close() or {}
		return
	}
	defer {
		w.server.unregister_conn(conn.handle)
	}
	defer {
		// A shutdown may have aborted this connection first, which makes
		// this second close fail routinely; stay quiet either way.
		conn.close() or {}
	}

	mut reader := io.new_buffered_reader(reader: &conn)
	defer {
		unsafe {
			reader.free()
		}
	}

	// The peer of a keep-alive connection never changes, so read it once here
	// rather than per request. '0.0.0.0' preserves the fallback this server has
	// always used when the address cannot be read back from the socket.
	remote_addr := if paddr := conn.peer_addr() { paddr.str() } else { '0.0.0.0' }

	mut deadline := request_head_deadline(w.read_header_timeout)
	if w.enable_http2 {
		conn.set_read_deadline(deadline)
		$if test {
			if w.head_observer != unsafe { nil } {
				w.head_observer(remote_addr)
			}
		}
		if try_serve_h2c(mut reader, mut conn, mut w.handler, remote_addr) {
			return
		}
	}

	mut request_count := 0
	for {
		if request_count > 0 {
			deadline = request_head_deadline(w.read_header_timeout)
		}
		mut req := parse_request_with_body_limit_and_deadline(mut reader, w.max_http1_request_body_size,
			mut conn, deadline) or {
			if err is RequestHeaderLimitError {
				conn.write_string(http1_request_head_too_large_response) or {}
				return
			}
			if err is RequestBodyLimitError {
				conn.write_string(http1_request_body_too_large_response) or {}
				return
			}
			if err is RequestFramingError {
				conn.write_string(http1_bad_request_response) or {}
				return
			}
			if err !is io.Eof {
				$if debug {
					// only show in debug mode to prevent abuse
					eprintln('error parsing request: ${err}')
				}
			}
			return
		}
		request_count++

		req.set_remote_addr(remote_addr)

		mut resp := w.handler.handle(req)
		normalize_server_response(mut resp, req)
		if resp.stream != unsafe { nil } {
			// The connection is the stream's until it returns; `handle_conn` closes it.
			stream_response(mut conn, mut resp, req.method)
			return
		}

		// Implemented by developers?
		if !resp.header.contains(.content_length) {
			resp.header.set(.content_length, '${resp.body.len}')
		}

		// Check if max keep-alive requests limit reached
		max_reached := w.max_keep_alive_requests > 0 && request_count >= w.max_keep_alive_requests

		// Determine if connection should be kept alive
		// HTTP/1.1 defaults to keep-alive, HTTP/1.0 defaults to close
		req_conn := (req.header.get(.connection) or { '' }).to_lower()
		resp_conn := (resp.header.get(.connection) or { '' }).to_lower()
		keep_alive := if max_reached {
			false
		} else if resp_conn == 'close' {
			false
		} else if resp_conn == 'keep-alive' {
			true
		} else if req_conn == 'close' {
			false
		} else if req_conn == 'keep-alive' {
			true
		} else {
			// Default behavior based on HTTP version
			req.version == .v1_1
		}

		// Set Connection header in response
		// Always override if max requests reached, otherwise only set if not already present
		if max_reached || !resp.header.contains(.connection) {
			if keep_alive {
				resp.header.set(.connection, 'keep-alive')
			} else {
				resp.header.set(.connection, 'close')
			}
		}

		conn.write(resp.bytes()) or {
			eprintln('error sending response: ${err}')
			return
		}

		if !keep_alive {
			return
		}
	}
}

// stream_response writes the head of a streamed response, then hands its
// connection to `resp.stream`, unless the response has no body (HEAD, 1xx,
// 204, 304): then the head is the whole response and `stream` is not called.
fn stream_response(mut conn net.TcpConn, mut resp Response, method Method) {
	resp.header.delete(.content_length)
	resp.header.set(.connection, 'close')
	resp.body = ''
	conn.write(resp.bytes()) or {
		eprintln('error sending response: ${err}')
		return
	}
	if streamed_response_has_no_body(method, resp.status_code) {
		return
	}
	mut writer := StreamWriter{
		conn: conn
	}
	resp.stream(mut writer) or {
		$if debug {
			eprintln('the stream ended with an error: ${err}')
		}
	}
}

// streamed_response_has_no_body reports the responses that end after their
// head (RFC 9112 §6.3): to HEAD, or with a 1xx, 204 or 304 status. It covers the
// whole 1xx class. The client's `response_has_no_body` names only 101 to 103,
// because the client does not parse interim responses: for a `100 Continue`
// it reads on to the final response.
fn streamed_response_has_no_body(method Method, status_code int) bool {
	return method == .head || (status_code >= 100 && status_code < 200)
		|| status_code in [204, 304]
}

fn normalize_server_response(mut resp Response, req Request) {
	server_version := if req.version == .unknown { Version.v1_1 } else { req.version }
	match resp.http_version {
		'1.0', '1.1', '2.0' {}
		else {
			resp.set_version(server_version)
		}
	}

	status := status_from_int(resp.status_code)
	if resp.status_code >= 100 && resp.status_code <= 599 {
		if resp.status_msg == '' {
			resp.status_msg = status.str()
		}
	} else if resp.status_code == 0 {
		resp.set_status(.ok)
	} else {
		resp.set_status(.internal_server_error)
	}
}

// DebugHandler implements the Handler interface by echoing the request
// in the response.
struct DebugHandler {}

fn (d DebugHandler) handle(req Request) Response {
	$if debug {
		eprintln('[${time.now()}] ${req.method} ${req.url}\n\r${req.header}\n\r${req.data} - 200 OK')
	} $else {
		eprintln('[${time.now()}] ${req.method} ${req.url} - 200')
	}
	mut r := Response{
		body:   req.data
		header: req.header
	}
	r.set_status(.ok)
	r.set_version(req.version)
	return r
}
