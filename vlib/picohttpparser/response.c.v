module picohttpparser

$if windows {
	#flag -lws2_32
	// Declares `send`; a cached module object does not get it from another module.
	#include <winsock2.h>
	// winsock2.h declares `send` as an import (`__imp_send`), which ws2_32 provides.
	#flag -lws2_32
} $else {
	#include <sys/socket.h>
	#include <poll.h>
}
$if windows {
	#flag -lws2_32
	#include <winsock2.h>
}

pub struct Response {
pub:
	fd        int
	date      &u8 = nil
	buf_start &u8 = nil
pub mut:
	buf &u8 = nil
}

@[inline]
pub fn (mut r Response) write_string(s string) {
	unsafe {
		vmemcpy(r.buf, s.str, s.len)
		r.buf += s.len
	}
}

@[inline]
pub fn (mut r Response) http_ok() &Response {
	r.write_string('HTTP/1.1 200 OK\r\n')
	return unsafe { r }
}

@[inline]
pub fn (mut r Response) header(k string, v string) &Response {
	r.write_string(k)
	r.write_string(': ')
	r.write_string(v)
	r.write_string('\r\n')
	return unsafe { r }
}

@[inline]
pub fn (mut r Response) header_date() &Response {
	r.write_string('Date: ')
	unsafe {
		vmemcpy(r.buf, r.date, 29)
		r.buf += 29
	}
	r.write_string('\r\n')
	return unsafe { r }
}

@[inline]
pub fn (mut r Response) header_server() &Response {
	r.write_string('Server: V\r\n')
	return unsafe { r }
}

@[inline]
pub fn (mut r Response) content_type(s string) &Response {
	r.write_string('Content-Type: ')
	r.write_string(s)
	r.write_string('\r\n')
	return unsafe { r }
}

@[inline]
pub fn (mut r Response) html() &Response {
	r.write_string('Content-Type: text/html\r\n')
	return unsafe { r }
}

@[inline]
pub fn (mut r Response) plain() &Response {
	r.write_string('Content-Type: text/plain\r\n')
	return unsafe { r }
}

@[inline]
pub fn (mut r Response) json() &Response {
	r.write_string('Content-Type: application/json\r\n')
	return unsafe { r }
}

@[inline]
pub fn (mut r Response) body(body string) {
	r.write_string('Content-Length: ')
	unsafe {
		r.buf += u64toa(r.buf, u64(body.len)) or { panic(err) }
	}
	r.write_string('\r\n\r\n')
	r.write_string(body)
}

@[inline]
pub fn (mut r Response) http_404() {
	r.write_string('HTTP/1.1 404 Not Found\r\nContent-Length: 0\r\n\r\n')
}

@[inline]
pub fn (mut r Response) http_405() {
	r.write_string('HTTP/1.1 405 Method Not Allowed\r\nContent-Length: 0\r\n\r\n')
}

@[inline]
pub fn (mut r Response) http_500() {
	r.write_string('HTTP/1.1 500 Internal Server Error\r\nContent-Length: 0\r\n\r\n')
}

@[inline]
pub fn (mut r Response) raw(response string) {
	r.write_string(response)
}

fn C.send(sockfd i32, buf voidptr, len uint, flags i32) i32

$if !windows {
	fn C.poll(fds &C.pollfd, nfds int, timeout_ms i32) int
}

// Use per-send protection where picoev cannot configure SO_NOSIGPIPE on the
// socket. This also protects calls made on worker threads, where changing the
// process-wide signal disposition is not portable.
const send_flags = $if windows || macos || ios || freebsd || netbsd || dragonfly {
	0
} $else {
	int(C.MSG_NOSIGNAL)
}

// wait_writable blocks until `fd` can be written or fails; it returns false on
// error or hang-up. picoev's sockets are non-blocking, so `end` uses it to
// wait out a partial `send` instead of dropping the rest of the answer.
$if windows {
	fn wait_writable(fd int) bool {
		mut set := C.fd_set{}
		C.FD_ZERO(&set)
		C.FD_SET(fd, &set)
		return C.select(fd + 1, unsafe { nil }, &set, unsafe { nil }, unsafe { nil }) == 1
	}
} $else {
	fn wait_writable(fd int) bool {
		mut p := C.pollfd{
			fd:     fd
			events: i16(C.POLLOUT)
		}
		return C.poll(&p, 1, -1) == 1 && p.revents & (C.POLLERR | C.POLLHUP | C.POLLNVAL) == 0
	}
}

// end sends the buffered answer and returns the number of bytes sent, or -1 on
// error. The socket may be non-blocking, so it keeps sending until the whole
// buffer is out, waiting for the socket to become writable between parts.
@[inline]
pub fn (mut r Response) end() int {
	mut total := int(i64(r.buf) - i64(r.buf_start))
	mut sent := 0
	for sent < total {
		n := int(i64(C.send(r.fd, unsafe { r.buf_start + sent }, uint(total - sent), send_flags)))
		if n > 0 {
			sent += n
			continue
		}
		if n == 0 {
			return -1
		}
		// n < 0: retry while the socket would block, fail on any other error
		$if windows {
			// winsock reports through WSAGetLastError, not the C runtime's errno
			if C.WSAGetLastError() != C.WSAEWOULDBLOCK {
				return -1
			}
		} $else {
			if C.errno != C.EAGAIN && C.errno != C.EWOULDBLOCK {
				return -1
			}
		}
		if !wait_writable(r.fd) {
			return -1
		}
	}
	return total
}
