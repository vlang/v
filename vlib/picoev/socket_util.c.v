module picoev

import net
import pico_http_parser

#include <errno.h>

$if windows {
	#include <winsock2.h>
	#include <ws2tcpip.h>
} $else $if freebsd || macos || ios || netbsd || dragonfly {
	#include <sys/types.h>
	#include <sys/socket.h>
	#include <netinet/in.h>
	#include <netinet/tcp.h>
} $else {
	#include <netinet/tcp.h>
	#include <sys/resource.h>
}

@[inline]
fn get_time() i64 {
	// time.now() is slow
	return i64(C.time(nil))
}

@[inline]
fn accept(fd int) int {
	return C.accept(fd, 0, 0)
}

@[inline]
fn close_socket(fd int) {
	trace_fd('close ${fd}')
	$if windows {
		C.closesocket(fd)
	} $else {
		C.close(fd)
	}
}

@[inline]
fn setup_sock(fd int) ! {
	flag := i32(1)
	if C.setsockopt(fd, C.IPPROTO_TCP, C.TCP_NODELAY, &flag, sizeof(i32)) < 0 {
		return error('setup_sock.setup_sock failed')
	}
	$if freebsd || macos || ios || netbsd || dragonfly {
		// Accepted sockets do not inherit SO_NOSIGPIPE from the listener on the
		// BSDs; without it a write() after a peer RST raises SIGPIPE instead of
		// returning EPIPE. Belt to the process-wide signal_ignore braces in new()
		// — either alone suffices, together they survive callers that re-arm
		// SIGPIPE handlers.
		if C.setsockopt(fd, C.SOL_SOCKET, C.SO_NOSIGPIPE, &flag, sizeof(i32)) < 0 {
			return error('setup_sock: SO_NOSIGPIPE failed')
		}
	}
	$if freebsd {
		if C.fcntl(fd, C.F_SETFL, C.SOCK_NONBLOCK) != 0 {
			return error('fcntl failed')
		}
	} $else $if windows {
		non_blocking_mode := u32(1)
		if C.ioctlsocket(fd, C.FIONBIO, voidptr(&non_blocking_mode)) == C.SOCKET_ERROR {
			return error('icotlsocket failed')
		}
	} $else {
		// linux and macos
		if C.fcntl(fd, C.F_SETFL, C.O_NONBLOCK) != 0 {
			return error('fcntl failed')
		}
	}
}

@[inline]
fn req_read(fd int, buffer &u8, max_len int, offset int) int {
	// use `recv` instead of `read` for windows compatibility
	return unsafe { C.recv(fd, buffer + offset, max_len - offset, 0) }
}

fn fatal_socket_error(fd int) bool {
	$if windows {
		// winsock reports through WSAGetLastError; the C runtime's errno stays 0
		if C.WSAGetLastError() == C.WSAEWOULDBLOCK {
			// try again later
			return false
		}
	} $else {
		if C.errno == C.EAGAIN || C.errno == C.EWOULDBLOCK {
			// try again later
			return false
		}
	}
	trace_fd('fatal error ${fd}: ${C.errno}')
	return true
}

// listen creates a listening tcp socket and returns its file descriptor.
fn listen(config Config) !int {
	// not using `net.TcpSocket`, because not all socket options are defined
	fd := net.new_socket_handle(config.family, .tcp, 0) or {
		return error('Failed to create socket')
	}
	trace_fd('listen: ${fd}')
	// Close the descriptor on every error path below, so a failed setsockopt,
	// resolve, bind or listen does not leak it.
	mut listening := false
	defer {
		if !listening {
			close_socket(fd)
		}
	}
	// Setting flags for socket
	// The options take a C `int`: with a V `int` of 64 bits, macOS rejects IPV6_V6ONLY.
	flag := i32(1)
	flag_zero := i32(0)
	// On Windows, SO_REUSEADDR lets a second socket bind a port that is already listening.
	$if !windows {
		net.socket_error(C.setsockopt(fd, C.SOL_SOCKET, C.SO_REUSEADDR, &flag, sizeof(i32)))!
	}
	if config.family == .ip6 {
		// set socket to dualstack so connections to both ipv4 and ipv6 addresses
		// can be accepted
		net.socket_error(C.setsockopt(fd, C.IPPROTO_IPV6, C.IPV6_V6ONLY, &flag_zero, sizeof(i32)))!
	}
	$if linux || termux {
		// epoll socket options
		net.socket_error(C.setsockopt(fd, C.SOL_SOCKET, C.SO_REUSEPORT, &flag, sizeof(i32)))!
		net.socket_error(C.setsockopt(fd, C.IPPROTO_TCP, C.TCP_QUICKACK, &flag, sizeof(i32)))!
		$if !support_wsl1 ? {
			timeout_secs := i32(config.timeout_secs)
			net.socket_error(C.setsockopt(fd, C.IPPROTO_TCP, C.TCP_DEFER_ACCEPT,
				&timeout_secs, sizeof(i32)))!
			queue_len := i32(max_queue)
			net.socket_error(C.setsockopt(fd, C.IPPROTO_TCP, C.TCP_FASTOPEN, &queue_len,
				sizeof(i32)))!
		}
	}
	// addr settings
	saddr := '${config.host}:${config.port}'
	addrs := net.resolve_addrs(saddr, config.family, .tcp) or {
		return error('Error while resolving `${saddr}`, err: ${err}')
	}
	addr := addrs[0]
	alen := addr.len()
	net.socket_error_message(C.bind(fd, voidptr(&addr), alen), 'binding to ${saddr} failed')!
	net.socket_error_message(C.listen(fd, C.SOMAXCONN),
		'listening on ${saddr} with maximum backlog pending queue of ${C.SOMAXCONN}, failed')!
	setup_sock(fd) or {
		config.err_cb(config.user_data, pico_http_parser.Request{}, mut
			&pico_http_parser.Response{}, err)
	}
	listening = true
	return fd
}
