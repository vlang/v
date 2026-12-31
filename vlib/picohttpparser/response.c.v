module picohttpparser

$if windows {
	#flag -lws2_32
	// Declares `send`; a cached module object does not get it from another module.
	#include <winsock2.h>
	// winsock2.h declares `send` as an import (`__imp_send`), which ws2_32 provides.
	#flag -lws2_32
} $else {
	#include <sys/socket.h>
	#include <errno.h>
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
mut:
	sent    int
	pending int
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

// Use per-send protection where picoev cannot configure SO_NOSIGPIPE on the
// socket. This also protects calls made on worker threads, where changing the
// process-wide signal disposition is not portable.
const send_flags = $if windows || macos || ios || freebsd || netbsd || dragonfly {
	0
} $else {
	int(C.MSG_NOSIGNAL)
}

// pending_bytes returns the unsent byte count after end(), zero before sending
// or after completion, and -1 after a socket error.
pub fn (r &Response) pending_bytes() int {
	return r.pending
}

// end sends the buffered response and returns the cumulative byte count, or -1
// on failure. On a nonblocking socket, call end again when writable if
// pending_bytes() is positive. Keep the response buffer unchanged until then.
pub fn (mut r Response) end() int {
	if r.pending < 0 {
		return -1
	}
	total := int(i64(r.buf) - i64(r.buf_start))
	for r.sent < total {
		// sent is the number of bytes already accepted from this buffer.
		start := unsafe { r.buf_start + r.sent }
		n := int(C.send(r.fd, start, uint(total - r.sent), send_flags))
		if n > 0 {
			r.sent += n
			continue
		}
		if n < 0 {
			$if windows {
				code := C.WSAGetLastError()
				if code == C.WSAEINTR {
					continue
				}
				if code == C.WSAEWOULDBLOCK {
					break
				}
			} $else {
				code := C.errno
				if code == C.EINTR {
					continue
				}
				if code == C.EAGAIN || code == C.EWOULDBLOCK {
					break
				}
			}
		}
		r.pending = -1
		return -1
	}
	r.pending = total - r.sent
	return r.sent
}
