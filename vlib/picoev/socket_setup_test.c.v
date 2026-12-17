module picoev

import net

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
