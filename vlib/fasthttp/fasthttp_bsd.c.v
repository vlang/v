module fasthttp

import net
import sync.stdatomic
import time

#include <errno.h>

#include <fcntl.h>

#include <sys/event.h>

#include <sys/stat.h>

#include <sys/types.h>

#include <sys/socket.h>

#include <sys/uio.h>

#include <netinet/in.h>

#include <netinet/tcp.h>

#include <signal.h>

#include <string.h>

fn C.socket(domain i32, typ i32, protocol i32) i32

fn C.bind(sockfd i32, addr voidptr, addrlen u32) i32

fn C.send(__fd i32, __buf voidptr, __n uint, __flags i32) i32

fn C.recv(__fd i32, __buf voidptr, __n uint, __flags i32) i32

fn C.setsockopt(__fd i32, __level i32, __optname i32, __optval voidptr, __optlen u32) i32

fn C.listen(__fd i32, __n i32) i32

fn C.perror(s &u8)

fn C.close(fd i32) i32

fn C.htons(__hostshort u16) u16

fn C.fcntl(fd i32, cmd i32, arg ...voidptr) i32

fn C.signal(sig int, handler voidptr) voidptr

const buf_size = max_connection_size
const kqueue_max_events = 128
const backlog = max_connection_size
const kqueue_wait_timeout_ms = 100
const accept_batch_size = 32
const bsd_thread_pool_size = if max_thread_pool_size < 2 { 2 } else { max_thread_pool_size }

// send_flags is OR'd into every C.send() call in this file.  On OpenBSD,
// which lacks the per-socket SO_NOSIGPIPE option, we pass MSG_NOSIGNAL
// instead so writes to a disconnected peer return EPIPE rather than
// killing the process with SIGPIPE.  Other BSDs use SO_NOSIGPIPE set on
// the socket at accept time (see accept_clients).
const send_flags = $if openbsd { int(C.MSG_NOSIGNAL) } $else { 0 }

fn C.kevent(kq i32, changelist &C.kevent, nchanges i32, eventlist &C.kevent, nevents i32, timeout &C.timespec) i32

fn C.kqueue() i32

fn C.fstat(fd i32, buf &C.stat) i32

// send_file_bytes has three implementations across BSD-family OSes:
//   macOS:    int sendfile(int fd, int s, off_t offset, off_t *len, sf_hdtr *hdtr, int flags);
//             (len is in/out: caller sets bytes-to-send, kernel writes bytes-actually-sent)
//   FreeBSD/NetBSD/DragonFly:
//             int sendfile(int fd, int s, off_t offset, size_t nbytes, sf_hdtr *hdtr, off_t *sbytes, int flags);
//             (nbytes is input, sbytes is the separate out-param for bytes actually sent)
//   OpenBSD:  no sendfile(2) syscall at all.  We fall back to a single
//             pread(2) + send(2) pair per call, using a bounded stack
//             buffer.  The outer send_pending() loop will call us again
//             until the file is drained or the socket blocks.

const sendfile_fallback_buf_size = 16384

// send_file_bytes asks the kernel to send up to `nbytes` bytes from `file_fd` at
// `offset` into socket `sock_fd`, in a single non-blocking operation.
// Returns (ret, sent) where `ret` is 0 on success or -1 on error (errno set),
// and `sent` is the number of bytes transferred this call (may be >0 even when ret==-1).
fn send_file_bytes(file_fd i32, sock_fd i32, offset i64, nbytes i64) (int, i64) {
	$if macos {
		mut len := nbytes
		ret := C.sendfile(file_fd, sock_fd, offset, &len, unsafe { nil }, 0)
		return int(ret), len
	} $else $if openbsd {

		// No sendfile(2) on OpenBSD; pread into a stack buffer, then send.
		// Cap one call at sendfile_fallback_buf_size so we don't starve
		// other connections in the kqueue loop.
		mut buf := [sendfile_fallback_buf_size]u8{}
		mut want := nbytes
		if want > sendfile_fallback_buf_size {
			want = sendfile_fallback_buf_size
		}
		nread := C.pread(file_fd, &buf[0], uint(want), offset)
		if nread <= 0 {
			// nread == 0 is EOF (shouldn't happen given write_pos < file_len
			// guards in send_pending, but treat it as an error to close the
			// connection); nread < 0 propagates errno for EAGAIN handling.
			return -1, i64(0)
		}
		nsent := C.send(sock_fd, &buf[0], uint(nread), send_flags)
		if nsent < 0 {
			return -1, i64(0)
		}
		return 0, i64(nsent)
	} $else {
		mut sbytes := i64(0)
		ret := C.sendfile(file_fd, sock_fd, offset, uint(nbytes), unsafe { nil }, &sbytes, 0)
		return int(ret), sbytes
	}
}

$if macos {
	// int sendfile(int fd, int s, off_t offset, off_t *len, struct sf_hdtr *hdtr, int flags);
	fn C.sendfile(fd i32, s i32, offset i64, len &i64, hdtr voidptr, flags i32) i32
} $else $if openbsd {

	// ssize_t pread(int fd, void *buf, size_t nbyte, off_t offset);
	fn C.pread(fd i32, buf voidptr, nbyte uint, offset i64) C.ptrdiff_t
} $else {

	// int sendfile(int fd, int s, off_t offset, size_t nbytes, struct sf_hdtr *hdtr, off_t *sbytes, int flags);
	fn C.sendfile(fd i32, s i32, offset i64, nbytes uint, hdtr voidptr, sbytes &i64, flags i32) i32
}

struct C.kevent {
	ident  u64
	filter i16
	flags  u16
	fflags u32
	data   int
	udata  voidptr
}

// Helper to set fields of a kevent struct.
fn ev_set(mut ev C.kevent, ident u64, filter i16, flags u16, fflags u32, data int, udata voidptr) {
	ev.ident = ident
	ev.filter = filter
	ev.flags = flags
	ev.fflags = fflags
	ev.data = data
	ev.udata = udata
}

struct Conn {
	fd        int
	user_data voidptr
mut:
	read_buf       [buf_size]u8
	read_len       int
	read_extra     []u8 = []u8{} // dynamic overflow buffer for large requests (e.g. chunked uploads)
	write_buf      []u8 = []u8{}
	write_pos      int
	request_active bool
	read_start     i64 // monotonic timestamp when request data was last received
	write_start    i64 // monotonic timestamp while a response is blocked on the socket
	read_eof       bool

	// Sendfile state
	file_fd       int = -1
	file_len      i64
	file_pos      i64
	should_close  bool
	request_arena voidptr
	worker_state  voidptr // this worker thread's make_state value (nil if unset)
	retired       &RetiredConns = unsafe { nil }
}

// Kqueue can return read and write notifications for the same connection in one
// batch. Closed connection objects are therefore retired until every event in
// that batch has been inspected, instead of freeing event.udata immediately.
@[heap]
struct RetiredConns {
mut:
	items []voidptr
}

fn (mut retired RetiredConns) free_all() {
	for c_ptr in retired.items {
		unsafe { free(c_ptr) }
	}
	retired.items.clear()
}

fn retire_conn(mut c Conn, c_ptr voidptr) {
	if c.retired == unsafe { nil } {
		// Unit tests that construct a Conn outside the event loop do not need batch
		// lifetime protection.
		unsafe { free(c_ptr) }
		return
	}
	c.retired.items << c_ptr
}

fn (mut c Conn) free_write_buf() {
	if c.write_buf.cap > 0 {
		unsafe { c.write_buf.free() }
		c.write_buf = []u8{}
	}
}

fn (mut c Conn) free_request_arena() {
	$if prealloc {
		if c.request_arena != unsafe { nil } {
			unsafe { prealloc_scope_free_after(c.request_arena) }
			c.request_arena = unsafe { nil }
		}
	}
}

pub struct Server {
pub mut:
	stream_request          StreamRequestCheck        = nil
	stream_handler          StreamRequestHandler      = nil
	active_streams          &stdatomic.AtomicVal[int] = stdatomic.new_atomic(0)
	family                  net.AddrFamily            = .ip6
	host                    string
	port                    int
	max_request_buffer_size int = 8192
	max_request_body_size   int = default_max_request_body_size
	timeout_in_seconds      int = 30
	socket_fd               int = -1
	poll_fd                 int = -1 // kqueue fd
	user_data               voidptr
	request_handler         fn (HttpRequest) !HttpResponse = unsafe { nil }
	append_handler          AppendHandler                  = unsafe { nil }
	make_state              fn () voidptr                  = unsafe { nil }
	running                 &stdatomic.AtomicVal[bool]     = stdatomic.new_atomic(false)
	shutting_down           &stdatomic.AtomicVal[bool]     = stdatomic.new_atomic(false)
	stopped                 &stdatomic.AtomicVal[bool]     = stdatomic.new_atomic(true)
	active_requests         &stdatomic.AtomicVal[int]      = stdatomic.new_atomic(0)
mut:
	poll_fds []int    = []int{len: bsd_thread_pool_size, cap: bsd_thread_pool_size, init: -1}
	threads  []thread = []thread{len: bsd_thread_pool_size, cap: bsd_thread_pool_size}
}

// new_server creates and initializes a new Server instance.
pub fn new_server(config ServerConfig) !&Server {
	if config.max_request_buffer_size <= 0 {
		return error('max_request_buffer_size must be greater than 0')
	}
	if config.max_request_body_size < 0 {
		return error('max_request_body_size must not be negative')
	}
	if (config.stream_request == nil) != (config.stream_handler == nil) {
		return error('set both stream_request and stream_handler to enable streaming')
	}
	has_handler := config.handler != unsafe { nil }
	has_append := config.append_handler != unsafe { nil }
	if !has_handler && !has_append {
		return error('a handler is required: set exactly one of `handler` or `append_handler`')
	}
	if has_handler && has_append {
		return error('set only one of `handler` or `append_handler`, not both')
	}
	mut server := &Server{
		family:                  config.family
		host:                    config.host
		port:                    config.port
		max_request_buffer_size: config.max_request_buffer_size
		max_request_body_size:   config.max_request_body_size
		timeout_in_seconds:      config.timeout_in_seconds
		user_data:               config.user_data
		request_handler:         config.handler
		append_handler:          config.append_handler
		make_state:              config.make_state
		stream_request:          config.stream_request
		stream_handler:          config.stream_handler
		running:                 stdatomic.new_atomic(false)
		shutting_down:           stdatomic.new_atomic(false)
		stopped:                 stdatomic.new_atomic(true)
		active_requests:         stdatomic.new_atomic(0)
	}
	unsafe {
		server.poll_fds.flags.set(.noslices | .noshrink | .nogrow)
		server.threads.flags.set(.noslices | .noshrink | .nogrow)
	}
	return server
}

fn set_nonblocking(fd int) {
	flags := C.fcntl(fd, C.F_GETFL, 0)
	if flags == -1 {
		return
	}
	C.fcntl(fd, C.F_SETFL, flags | C.O_NONBLOCK)
}

fn add_event(kq int, ident u64, filter i16, flags u16, udata voidptr) int {
	mut ev := C.kevent{}
	ev_set(mut &ev, ident, filter, flags, u32(0), int(0), udata)
	return C.kevent(kq, &ev, 1, unsafe { nil }, 0, unsafe { nil })
}

fn delete_event(kq int, ident u64, filter i16, udata voidptr) {
	mut ev := C.kevent{}
	ev_set(mut &ev, ident, filter, u16(C.EV_DELETE), u32(0), int(0), udata)
	C.kevent(kq, &ev, 1, unsafe { nil }, 0, unsafe { nil })
}

fn close_conn(server &Server, kq int, c_ptr voidptr, mut clients map[int]voidptr) {
	mut c := unsafe { &Conn(c_ptr) }
	clients.delete(c.fd)
	delete_event(kq, u64(c.fd), i16(C.EVFILT_READ), c)
	delete_event(kq, u64(c.fd), i16(C.EVFILT_WRITE), c)
	C.close(c.fd)
	if c.request_active {
		server.end_request()
		c.request_active = false
	}
	c.free_write_buf()
	c.free_request_arena()
	if c.read_extra.cap > 0 {
		unsafe { c.read_extra.free() }
	}
	if c.file_fd != -1 {
		C.close(c.file_fd)
		c.file_fd = -1
	}
	retire_conn(mut c, c_ptr)
}

// refresh_write_deadline restarts the write timeout of a response that is
// waiting for socket space, after the peer accepted more of it. The timeout
// limits how long the peer may stop reading, not the length of a transfer:
// a large body or a reactor thread busy with other requests can take longer.
fn (mut c Conn) refresh_write_deadline() {
	if c.write_start > 0 {
		c.write_start = time.sys_mono_now()
	}
}

fn send_pending(c_ptr voidptr) bool {
	mut c := unsafe { &Conn(c_ptr) }

	// 1. Send memory buffer (headers or small response)
	if c.write_pos < c.write_buf.len {
		remaining := c.write_buf.len - c.write_pos
		write_ptr := unsafe { &c.write_buf[0] + c.write_pos }
		sent := C.send(c.fd, write_ptr, remaining, send_flags)
		if sent > 0 {
			c.write_pos += int(sent)
			c.refresh_write_deadline()
		}
		if sent < 0 {
			if C.errno == C.EAGAIN || C.errno == C.EWOULDBLOCK {
				return true
			}
			c.should_close = true
			return false
		}
	}

	// 2. Send file if buffer is fully sent
	if c.write_pos >= c.write_buf.len && c.file_fd != -1 {
		remaining := c.file_len - c.file_pos
		ret, sent := send_file_bytes(c.file_fd, c.fd, c.file_pos, remaining)
		if sent > 0 {
			c.file_pos += sent
			c.refresh_write_deadline()
		}
		if ret == -1 {
			if C.errno == C.EAGAIN || C.errno == C.EWOULDBLOCK {
				return true
			}
			C.close(c.file_fd)
			c.file_fd = -1
			c.should_close = true
			return false
		}
		if c.file_pos >= c.file_len {
			C.close(c.file_fd)
			c.file_fd = -1
		} else {
			return true
		}
	}

	return !(c.write_pos >= c.write_buf.len && c.file_fd == -1)
}

const status_408_response = 'HTTP/1.1 408 Request Timeout\r\nContent-Type: text/plain\r\nContent-Length: 19\r\nConnection: close\r\n\r\n408 Request Timeout'.bytes()

fn send_bad_request(fd int) {
	C.send(fd, tiny_bad_request_response.data, tiny_bad_request_response.len, send_flags)
}

fn send_request_timeout(fd int) {
	C.send(fd, status_408_response.data, status_408_response.len, send_flags)
}

fn handle_write(server &Server, kq int, c_ptr voidptr, mut clients map[int]voidptr) {
	if send_pending(c_ptr) {
		return
	}
	complete_response(server, kq, c_ptr, mut clients, true)
}

fn complete_response(server &Server, kq int, c_ptr voidptr, mut clients map[int]voidptr, remove_write_event bool) {
	mut c := unsafe { &Conn(c_ptr) }
	if remove_write_event {
		delete_event(kq, u64(c.fd), i16(C.EVFILT_WRITE), c)
	}
	if server.is_shutting_down() || c.should_close {
		close_conn(server, kq, c_ptr, mut clients)
		return
	}
	if c.request_active {
		server.end_request()
		c.request_active = false
	}
	c.free_write_buf()
	c.free_request_arena()
	c.write_pos = 0
	c.write_start = 0
	c.should_close = false
	if c.total_read_len() > 0 {
		dispatch_buffered_request(server, kq, c_ptr, mut clients)
		return
	}
	if c.read_eof {
		close_conn(server, kq, c_ptr, mut clients)
		return
	}
	c.read_start = 0
	add_event(kq, u64(c.fd), i16(C.EVFILT_READ), u16(C.EV_ADD | C.EV_ENABLE | C.EV_CLEAR), c)
}

// process_request handles a complete HTTP request: decodes, calls the handler,
// sends the response (or handles takeover/sendfile).
fn process_request(server &Server, kq int, c_ptr voidptr, frame_total int, mut clients map[int]voidptr) {
	mut c := unsafe { &Conn(c_ptr) }
	// A connection owns at most one response. Disable further reads until this
	// response has drained; already-buffered pipelined bytes are handled serially.
	add_event(kq, u64(c.fd), i16(C.EVFILT_READ), u16(C.EV_DISABLE), c)
	// The append handler manages its own -prealloc scope (it writes into a buffer
	// it owns); only the legacy return-a-response path uses the reactor arena.
	using_append := server.append_handler != unsafe { nil }
	mut request_arena := voidptr(unsafe { nil })
	$if prealloc {
		if !using_append {
			request_arena = unsafe { prealloc_scope_begin() }
		}
	}

	full_data := c.get_full_request_data()
	req_buf := unsafe { full_data[..frame_total] }
	c.consume_read_prefix(full_data, frame_total)

	mut decoded := decode_http_request(req_buf) or {
		send_bad_request(c.fd)
		end_request_arena_current_thread(request_arena)
		close_conn(server, kq, c_ptr, mut clients)
		return
	}
	server.begin_request()
	c.request_active = true
	decoded.client_conn_fd = c.fd
	decoded.client_conn_handle = uint(c.fd)
	decoded.user_data = server.user_data
	decoded.worker_state = c.worker_state

	mut resp := if using_append {
		// Zero-copy contract: the handler appends its response into `out` and
		// signals connection handling through `ctl`; wrap that into the existing
		// response-sending path (BSD serves one request per read, no batching).
		// NOTE: `out` is a fresh per-request buffer here. Under the default GC it is
		// reclaimed after the send; under -prealloc the append path opens no request
		// scope, so this buffer is not reclaimed per request (known limitation —
		// unlike the Linux backend, kqueue does not yet reuse a persistent per-
		// connection write buffer). Use the classic handler with -prealloc on BSD.
		mut out := []u8{}
		mut ctl := ResponseControl{}
		step := server.append_handler(decoded, mut out, c.worker_state, mut ctl)
		HttpResponse{
			content:       out
			content_owned: true
			takeover_mode: ctl.takeover_mode
			should_close:  ctl.should_close || step != .done
			file_path:     ctl.file_path
		}
	} else {
		server.request_handler(decoded) or {
			send_bad_request(c.fd)
			end_request_arena_current_thread(request_arena)
			close_conn(server, kq, c_ptr, mut clients)
			return
		}
	}
	resp.attach_request_arena_if_empty(request_arena)

	match resp.takeover_mode {
		.manual {
			// The handler has taken ownership of the connection.
			// Remove from kqueue and tracking before ending the request, but do
			// NOT close the fd.
			clients.delete(c.fd)
			delete_event(kq, u64(c.fd), i16(C.EVFILT_READ), c)
			delete_event(kq, u64(c.fd), i16(C.EVFILT_WRITE), c)
			if c.request_active {
				server.end_request()
				c.request_active = false
			}
			resp.free_owned_content()
			resp.abandon_request_arena_current_thread()
			if c.read_extra.cap > 0 {
				unsafe { c.read_extra.free() }
			}
			retire_conn(mut c, c_ptr)
			return
		}
		.reusable {
			set_nonblocking(c.fd)
			if c.request_active {
				server.end_request()
				c.request_active = false
			}
			resp.free_owned_content()
			resp.end_request_arena_current_thread()
			if server.is_shutting_down() || resp.should_close {
				close_conn(server, kq, c_ptr, mut clients)
			} else if c.total_read_len() > 0 {
				dispatch_buffered_request(server, kq, c_ptr, mut clients)
			} else if c.read_eof {
				close_conn(server, kq, c_ptr, mut clients)
			} else {
				add_event(kq, u64(c.fd), i16(C.EVFILT_READ), u16(C.EV_ADD | C.EV_ENABLE | C.EV_CLEAR), c)
			}
			return
		}
		.none {}
	}

	c.should_close = resp.should_close || (c.read_eof && c.total_read_len() == 0)
	c.free_write_buf()
	c.free_request_arena()
	c.request_arena = resp.take_request_arena()
	c.write_buf = resp.take_or_clone_content()
	$if trace_prealloc ? {
		unsafe { prealloc_scope_checkpoint(c'fasthttp response retained') }
	}
	leave_request_arena_current_thread(c.request_arena)
	if resp.file_path != '' {
		fd := C.open(&char(resp.file_path.str), C.O_RDONLY, 0)
		if fd != -1 {
			mut st := C.stat{}
			if C.fstat(fd, &st) == 0 {
				c.file_fd = fd
				c.file_len = st.st_size
				c.file_pos = 0
			} else {
				C.close(fd)
			}
		}
	}

	c.write_pos = 0

	if send_pending(c_ptr) {
		c.write_start = time.sys_mono_now()
		add_event(kq, u64(c.fd), i16(C.EVFILT_WRITE), u16(C.EV_ADD | C.EV_ENABLE | C.EV_CLEAR), c)
		return
	}

	complete_response(server, kq, c_ptr, mut clients, false)
}

// total_read_len returns the total number of request bytes received so far,
// including both the fixed read_buf and the dynamic read_extra overflow.
fn (c &Conn) total_read_len() int {
	return c.read_len + c.read_extra.len
}

// get_full_request_data copies the complete received data into a single []u8.
fn (c &Conn) get_full_request_data() []u8 {
	total := c.total_read_len()
	mut req_buf := []u8{cap: total}
	unsafe {
		req_buf.push_many(&c.read_buf[0], c.read_len)
	}
	if c.read_extra.len > 0 {
		req_buf << c.read_extra
	}
	return req_buf
}

// consume_read_prefix preserves any pipelined suffix after one framed request.
fn (mut c Conn) consume_read_prefix(full_data []u8, consumed int) {
	leftover := full_data.len - consumed
	c.read_extra.clear()
	if leftover <= 0 {
		c.read_len = 0
		c.read_start = 0
		return
	}
	fixed_len := if leftover < buf_size { leftover } else { buf_size }
	unsafe { C.memcpy(&c.read_buf[0], &full_data[consumed], uint(fixed_len)) }
	c.read_len = fixed_len
	if leftover > fixed_len {
		c.read_extra << full_data[consumed + fixed_len..]
	}
	c.read_start = time.sys_mono_now()
}

fn send_terminal_response(server &Server, kq int, c_ptr voidptr, response []u8, mut clients map[int]voidptr) {
	mut c := unsafe { &Conn(c_ptr) }
	add_event(kq, u64(c.fd), i16(C.EVFILT_READ), u16(C.EV_DISABLE), c)
	if !c.request_active {
		server.begin_request()
		c.request_active = true
	}
	c.free_write_buf()
	c.free_request_arena()
	c.write_buf = response.clone()
	c.write_pos = 0
	c.read_len = 0
	c.read_extra.clear()
	c.read_start = 0
	c.should_close = true
	if send_pending(c_ptr) {
		c.write_start = time.sys_mono_now()
		add_event(kq, u64(c.fd), i16(C.EVFILT_WRITE), u16(C.EV_ADD | C.EV_ENABLE | C.EV_CLEAR), c)
		return
	}
	complete_response(server, kq, c_ptr, mut clients, false)
}

fn handoff_stream_request(server &Server, kq int, c_ptr voidptr, received []u8, mut clients map[int]voidptr) {
	c := unsafe { &Conn(c_ptr) }
	stream_fd := server.reserve_stream_socket(c.fd) or {
		send_terminal_response(server, kq, c_ptr, stream_request_busy_response, mut clients)
		return
	}
	close_conn(server, kq, c_ptr, mut clients)
	spawn server.serve_stream_request(stream_fd, received)
}

fn dispatch_buffered_request(server &Server, kq int, c_ptr voidptr, mut clients map[int]voidptr) {
	mut c := unsafe { &Conn(c_ptr) }
	if c.request_active {
		return
	}
	if c.total_read_len() == 0 {
		if c.read_eof {
			close_conn(server, kq, c_ptr, mut clients)
		} else {
			add_event(kq, u64(c.fd), i16(C.EVFILT_READ), u16(C.EV_ADD | C.EV_ENABLE | C.EV_CLEAR), c)
		}
		return
	}
	full_data := c.get_full_request_data()
	if server.selected_stream_head(full_data) > 0 {
		handoff_stream_request(server, kq, c_ptr, full_data, mut clients)
		return
	}
	frame_total := frame_request_length_lim_idx(full_data, server.max_request_buffer_size, server.max_request_body_size)
	if frame_total == -1 {
		if c.read_eof {
			send_terminal_response(server, kq, c_ptr, tiny_bad_request_response, mut clients)
			return
		}
		if server.timeout_in_seconds > 0 && c.read_start > 0 {
			timeout_ns := i64(server.timeout_in_seconds) * 1_000_000_000
			if time.sys_mono_now() - c.read_start >= timeout_ns {
				send_terminal_response(server, kq, c_ptr, status_408_response, mut clients)
				return
			}
		}
		add_event(kq, u64(c.fd), i16(C.EVFILT_READ), u16(C.EV_ADD | C.EV_ENABLE | C.EV_CLEAR), c)
		return
	}
	if frame_total < -1 {
		send_terminal_response(server, kq, c_ptr, response_for_frame_error(frame_total), mut clients)
		return
	}
	process_request(server, kq, c_ptr, frame_total, mut clients)
}

fn handle_read(server &Server, kq int, c_ptr voidptr, mut clients map[int]voidptr) {
	mut c := unsafe { &Conn(c_ptr) }
	if c.request_active {
		return
	}
	previous_total := c.total_read_len()
	mut check_stream := server.stream_request != nil

	// Drain the socket for this kqueue notification. EV_CLEAR only rearms once
	// all readable data has been consumed.
	for {
		if c.read_len < buf_size {
			n := C.recv(c.fd, &c.read_buf[c.read_len], buf_size - c.read_len, 0)
			if n < 0 {
				if C.errno == C.EAGAIN || C.errno == C.EWOULDBLOCK {
					break
				}
				C.send(c.fd, status_444_response.data, status_444_response.len, send_flags)
				close_conn(server, kq, c_ptr, mut clients)
				return
			}
			if n == 0 {
				c.read_eof = true
				break
			}
			c.read_len += int(n)
		} else {
			// Fixed buffer is full, read the rest into dynamic overflow.
			mut tmp := []u8{len: 65536}
			n := C.recv(c.fd, tmp.data, tmp.len, 0)
			if n < 0 {
				if C.errno == C.EAGAIN || C.errno == C.EWOULDBLOCK {
					break
				}
				C.send(c.fd, status_444_response.data, status_444_response.len, send_flags)
				close_conn(server, kq, c_ptr, mut clients)
				return
			}
			if n == 0 {
				c.read_eof = true
				break
			}
			c.read_extra << tmp[..int(n)]
		}
		if check_stream {
			// Check before draining the remaining socket bytes. A selected body
			// is pulled by its handler, including when the sender never pauses.
			received := c.get_full_request_data()
			decision := server.selected_stream_head(received)
			if decision > 0 {
				handoff_stream_request(server, kq, c_ptr, received, mut clients)
				return
			}
			check_stream = decision < 0
		}
	}

	total := c.total_read_len()
	if total == 0 {
		if c.read_eof {
			close_conn(server, kq, c_ptr, mut clients)
		}
		return
	}

	// Treat the request timeout as an idle timeout. Active uploads can take longer
	// than the configured interval as long as each read makes progress.
	if total > previous_total {
		c.read_start = time.sys_mono_now()
	}

	dispatch_buffered_request(server, kq, c_ptr, mut clients)
}

fn accept_clients(kq int, listen_fd int, worker_state voidptr, retired &RetiredConns, mut clients map[int]voidptr) {
	for _ in 0 .. accept_batch_size {
		client_fd := C.accept(listen_fd, unsafe { nil }, unsafe { nil })
		if client_fd < 0 {
			if C.errno == C.EAGAIN || C.errno == C.EWOULDBLOCK {
				break
			}
			C.perror(c'accept')
			break
		}
		set_nonblocking(client_fd)
		// Prevent SIGPIPE on writes to disconnected clients.  macOS and
		// FreeBSD/NetBSD/DragonFly expose the per-socket SO_NOSIGPIPE
		// option; OpenBSD does not, and instead expects MSG_NOSIGNAL on
		// each send(2) call (handled via the `send_flags` const above).
		$if !openbsd {
			nosigpipe_opt := i32(1)
			C.setsockopt(client_fd, C.SOL_SOCKET, C.SO_NOSIGPIPE, &nosigpipe_opt, sizeof(nosigpipe_opt))
		}
		mut c := &Conn{
			fd:           client_fd
			user_data:    unsafe { nil }
			file_fd:      -1
			worker_state: worker_state
			retired:      retired
		}
		if add_event(kq, u64(client_fd), i16(C.EVFILT_READ), u16(C.EV_ADD | C.EV_ENABLE | C.EV_CLEAR), c) < 0 {
			C.close(client_fd)
			unsafe { free(c) }
			continue
		}
		clients[client_fd] = c
	}
}

fn close_all_conns(server &Server, kq int, mut clients map[int]voidptr) {
	for client_fd in clients.keys() {
		c_ptr := clients[client_fd] or { continue }
		close_conn(server, kq, c_ptr, mut clients)
	}
}

fn (mut s Server) stop_accepting() {
	for i := 0; i < bsd_thread_pool_size; i++ {
		if s.poll_fds[i] >= 0 && s.socket_fd >= 0 {
			delete_event(s.poll_fds[i], u64(s.socket_fd), i16(C.EVFILT_READ), unsafe { nil })
		}
	}
	if s.socket_fd >= 0 {
		C.close(s.socket_fd)
		s.socket_fd = -1
	}
}

fn (mut s Server) close_pollers() {
	for i := 0; i < bsd_thread_pool_size; i++ {
		if s.poll_fds[i] >= 0 {
			C.close(s.poll_fds[i])
			s.poll_fds[i] = -1
		}
	}
	s.poll_fd = -1
}

fn create_server_socket(server Server) !int {
	// Resolve the bind address first: the socket family must match the address
	// family, and a configured host may resolve to a different family than
	// server.family (e.g. an IPv4 host with the default family: .ip6).
	addr := resolve_bind_addr(server.host, server.family, server.port)!
	socket_fd := C.socket(i32(addr.family()), i32(net.SocketType.tcp), 0)
	if socket_fd < 0 {
		C.perror(c'socket')
		return error('socket creation failed')
	}

	opt := i32(1)
	if C.setsockopt(socket_fd, C.SOL_SOCKET, C.SO_REUSEADDR, &opt, sizeof(opt)) < 0 {
		C.perror(c'setsockopt SO_REUSEADDR failed')
		C.close(socket_fd)
		return error('setsockopt SO_REUSEADDR failed')
	}
	alen := addr.len()

	if C.bind(socket_fd, voidptr(&addr), alen) < 0 {
		C.perror(c'bind')
		C.close(socket_fd)
		return error('socket bind failed')
	}
	if C.listen(socket_fd, backlog) < 0 {
		C.perror(c'listen')
		C.close(socket_fd)
		return error('socket listen failed')
	}
	set_nonblocking(socket_fd)
	return socket_fd
}

fn process_events(server &Server, kq int, listen_fd int) {
	mut events := [kqueue_max_events]C.kevent{}
	mut clients := map[int]voidptr{}
	mut retired := &RetiredConns{}
	// Build this worker thread's lock-free per-worker state exactly once.
	mut worker_state := voidptr(unsafe { nil })
	if server.make_state != unsafe { nil } {
		worker_state = server.make_state()
	}
	for {
		if server.is_shutting_down() && server.active_request_count() == 0 {
			close_all_conns(server, kq, mut clients)
			retired.free_all()
			return
		}
		timeout := C.timespec{
			tv_sec:  0
			tv_nsec: kqueue_wait_timeout_ms * 1_000_000
		}
		nev := C.kevent(kq, unsafe { nil }, 0, &events[0], kqueue_max_events, &timeout)
		if nev < 0 {
			if C.errno == C.EINTR {
				// kevent may return EINTR when the process receives a signal
				// (e.g. SIGCHLD from an exec'd subprocess). Treat like a timeout.
				continue
			}
			if server.is_shutting_down() {
				continue
			}
			C.perror(c'kevent')
			close_all_conns(server, kq, mut clients)
			retired.free_all()
			return
		}
		// Judge the idle timeouts below against the moment kqueue was polled, not
		// against the end of this batch: a slow handler (e.g. hashing a large static
		// file) can keep this thread busy while other peers keep reading, and their
		// readiness is only reported by the next kevent call.
		polled_at := if server.timeout_in_seconds > 0 { i64(time.sys_mono_now()) } else { i64(0) }

		for i := 0; i < nev; i++ {
			event := events[i]
			if event.ident == u64(listen_fd) {
				if event.flags & u16(C.EV_ERROR) != 0 {
					C.perror(c'listener error')
					continue
				}
				if server.is_shutting_down() {
					continue
				}
				accept_clients(kq, listen_fd, worker_state, retired, mut clients)
				continue
			}

			if event.udata == unsafe { nil } {
				continue
			}
			// A previous event in this returned batch may have closed this fd. Validate
			// both fd and pointer generation before dereferencing event.udata.
			c_ptr := clients[int(event.ident)] or { continue }
			if c_ptr != event.udata {
				continue
			}
			if event.flags & u16(C.EV_ERROR) != 0 {
				close_conn(server, kq, c_ptr, mut clients)
				continue
			}

			if event.filter == i16(C.EVFILT_READ) {
				if server.is_shutting_down() {
					close_conn(server, kq, c_ptr, mut clients)
					continue
				}
				handle_read(server, kq, c_ptr, mut clients)
			} else if event.filter == i16(C.EVFILT_WRITE) {
				if event.flags & u16(C.EV_EOF) != 0 {
					close_conn(server, kq, c_ptr, mut clients)
					continue
				}
				handle_write(server, kq, c_ptr, mut clients)
			}
		}
		// event.udata pointers from this batch are no longer observable by kqueue.
		retired.free_all()
		// Sweep for connections waiting for body data or socket space that have timed out
		if server.timeout_in_seconds > 0 {
			timeout_ns := i64(server.timeout_in_seconds) * 1_000_000_000
			for client_fd in clients.keys() {
				c_ptr := clients[client_fd] or { continue }
				c := unsafe { &Conn(c_ptr) }
				if c.read_start > 0 && c.total_read_len() > 0 && !c.request_active {
					elapsed := polled_at - c.read_start
					if elapsed >= timeout_ns {
						send_terminal_response(server, kq, c_ptr, status_408_response, mut clients)
					}
				} else if c.write_start > 0 && polled_at - c.write_start >= timeout_ns {
					close_conn(server, kq, c_ptr, mut clients)
				}
			}
		}
		retired.free_all()
	}
}

// run starts the server and enters the main event loop (Kqueue version).
pub fn (mut s Server) run() ! {
	// Ignore SIGPIPE process-wide.  Writing to a disconnected socket raises
	// SIGPIPE by default, which kills the process.  We suppress it per-send
	// (SO_NOSIGPIPE on macos/freebsd/netbsd/dragonfly, MSG_NOSIGNAL on
	// openbsd), but this signal handler is a safety net for any code path
	// that might miss it (e.g. spawned SSE/WebSocket threads using
	// TcpConn.write).
	C.signal(C.SIGPIPE, C.SIG_IGN)

	s.socket_fd = create_server_socket(s)!
	for i := 0; i < bsd_thread_pool_size; i++ {
		s.poll_fds[i] = C.kqueue()
		if s.poll_fds[i] < 0 {
			C.perror(c'kqueue')
			s.stop_accepting()
			s.close_pollers()
			return error('kqueue creation failed')
		}
		// Register the shared listener with each worker kqueue. Keep the listener
		// level-triggered so accept_clients can cap each batch without losing
		// readiness for queued connections. Accepted client fds stay local to the
		// worker that accepted them.
		if add_event(s.poll_fds[i], u64(s.socket_fd), i16(C.EVFILT_READ), u16(C.EV_ADD | C.EV_ENABLE), unsafe { nil }) < 0 {
			s.stop_accepting()
			s.close_pollers()
			return error('failed to register listener with kqueue')
		}
	}

	s.poll_fd = s.poll_fds[0]
	s.mark_starting()
	for i := 0; i < bsd_thread_pool_size; i++ {
		s.threads[i] = spawn process_events(s, s.poll_fds[i], s.socket_fd)
	}

	s.mark_running()
	println('listening on http://${listen_host_display(s.host, s.family)}:${s.port}/')

	for i in 0 .. bsd_thread_pool_size {
		s.threads[i].wait()
	}
	s.close_pollers()

	if s.socket_fd >= 0 {
		C.close(s.socket_fd)
		s.socket_fd = -1
	}
	s.mark_stopped()
}
