module picoev

import net

fn C.getsockopt(sockfd i32, level i32, optname i32, optval voidptr, optlen &u32) i32

fn test_listen_reports_a_socket_that_cannot_be_opened() {
	// No system has an address family with this number. V casts a number to an enum only inside
	// `unsafe`.
	fd := listen(Config{
		host:   '127.0.0.1'
		port:   0
		family: unsafe { net.AddrFamily(4321) }
	}) or {
		assert err.msg() == 'Failed to create socket'
		return
	}
	close_socket(fd)
	assert false, 'a socket was opened for address family 4321'
}

fn test_listen_on_an_ipv4_address() ! {
	// The IPv6 dual-stack option must not be set on an IPv4 socket: Linux refuses it there.
	fd := listen(Config{
		host:   '127.0.0.1'
		port:   0
		family: .ip
	})!
	defer {
		close_socket(fd)
	}
	assert fd > 0
	mut enabled := i32(-1)
	mut len := u32(sizeof(i32))
	$if windows {
		// Windows accepts the option on an IPv4 socket, where it starts as 1.
		assert C.getsockopt(fd, C.IPPROTO_IPV6, C.IPV6_V6ONLY, voidptr(&enabled), &len) == 0
		assert enabled == 1, 'IPV6_V6ONLY'
	}
	$if linux {
		assert C.getsockopt(fd, C.SOL_SOCKET, C.SO_REUSEPORT, voidptr(&enabled), &len) == 0
		assert enabled == 1, 'SO_REUSEPORT'
	}
}
