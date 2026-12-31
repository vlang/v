module picoev

import net
import time

fn test_setup_sock_accepts_tcp_socket() {
	fd := C.socket(i32(net.AddrFamily.ip), i32(net.SocketType.tcp), 0)
	assert fd != -1
	defer {
		close_socket(fd)
	}
	setup_sock(fd)!
}

// The default socket family is ip6, and one listener has to serve IPv4 clients too.
fn test_listen_on_ip6_accepts_ipv4_clients() ! {
	listen_fd := listen(Config{
		port:   0
		family: .ip6
	})!
	defer {
		close_socket(listen_fd)
	}
	port := net.tcp_socket_from_handle_raw(listen_fd).address()!.port()!
	mut client := net.dial_tcp('127.0.0.1:${port}')!
	client.close()!
}

fn test_setup_sock_reports_a_refused_tcp_nodelay() {
	// A UDP socket has no TCP_NODELAY option, and accepts the rest of the setup.
	fd := C.socket(i32(net.AddrFamily.ip), i32(net.SocketType.udp), 0)
	assert fd != -1
	defer {
		close_socket(fd)
	}
	setup_sock(fd) or {
		assert err.msg() == 'setup_sock.setup_sock failed'
		return
	}
	assert false, 'setup_sock accepted a UDP socket'
}

fn test_setup_sock_makes_the_socket_non_blocking() ! {
	listen_fd := listen(Config{
		port:   0
		family: .ip
	})!
	defer {
		close_socket(listen_fd)
	}
	port := net.tcp_socket_from_handle_raw(listen_fd).address()!.port()!
	addrs := net.resolve_addrs('127.0.0.1:${port}', .ip, .tcp)!
	addr := addrs[0]
	// A socket from C.socket starts out blocking.
	fd := C.socket(i32(net.AddrFamily.ip), i32(net.SocketType.tcp), 0)
	assert fd != -1
	defer {
		close_socket(fd)
	}
	assert C.connect(fd, voidptr(&addr), addr.len()) == 0
	// If the socket stays blocking, this timeout ends the recv below after 2 s.
	$if windows {
		timeout_ms := u32(2000)
		assert C.setsockopt(fd, C.SOL_SOCKET, C.SO_RCVTIMEO, voidptr(&timeout_ms), sizeof(u32)) == 0
	} $else {
		timeout := C.timeval{
			tv_sec: 2
		}
		assert C.setsockopt(fd, C.SOL_SOCKET, C.SO_RCVTIMEO, voidptr(&timeout), sizeof(C.timeval)) == 0
	}
	setup_sock(fd)!
	mut buf := [1]u8{}
	sw := time.new_stopwatch()
	// The listener never sends, so a non-blocking recv fails at once.
	assert C.recv(fd, voidptr(&buf[0]), 1, 0) == -1
	elapsed := sw.elapsed()
	assert elapsed < time.second, 'recv waited ${elapsed}'
}
