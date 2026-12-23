module net

import time

// lacks_the_rights tells whether `err`, from opening a raw socket, only means that the account may
// not open one. Any other error, such as a protocol the system does not support, fails the test,
// and so does an error for a socket that opens when it is asked for directly.
fn lacks_the_rights(err IError, family AddrFamily, protocol Protocol) bool {
	if handle := new_socket_handle(family, .raw, int(protocol)) {
		close(handle) or {}
		return false
	}
	$if windows {
		return err.code() == int(WsaError.wsaeacces)
	} $else {
		return err.code() in [int(C.EPERM), int(C.EACCES)]
	}
}

fn raw_socket_option(c &RawConn, option int) !int {
	mut value := i32(0)
	mut size := u32(sizeof(value))
	socket_error(C.getsockopt(c.sock.handle, C.SOL_SOCKET, option, voidptr(&value), &size))!
	return int(value)
}

fn test_new_raw_socket_passes_the_family_and_the_type_on() ! {
	mut c := new_raw_socket(family: .ip6, protocol: .icmpv6) or {
		assert lacks_the_rights(err, .ip6, .icmpv6), err.msg()
		eprintln('skipping the IPv6 raw socket test: ${err}')
		return
	}
	defer {
		c.close() or {}
	}
	assert c.protocol() == .icmpv6
	assert raw_socket_option(c, C.SO_TYPE)! == int(SocketType.raw)
	// Windows tells the family of a socket only once it is bound.
	loopback := resolve_addrs('[::1]:0', .ip6, .tcp)![0]
	socket_error(C.bind(c.sock.handle, voidptr(&loopback), loopback.len()))!
	assert c.addr()!.family() == .ip6
}

fn test_new_raw_socket_keeps_the_protocol_and_sets_the_default_timeouts() ! {
	mut c := new_raw_socket(protocol: .udp) or {
		assert lacks_the_rights(err, .ip, .udp), err.msg()
		eprintln('skipping the raw socket test: ${err}')
		return
	}
	defer {
		c.close() or {}
	}
	assert c.protocol() == .udp
	$if linux {
		assert raw_socket_option(c, C.SO_PROTOCOL)! == int(Protocol.udp)
	}
	assert c.read_timeout() == 100 * time.millisecond
	assert c.write_timeout() == 100 * time.millisecond
}

fn test_new_raw_socket_keeps_the_default_protocol() {
	mut c := new_raw_socket() or {
		assert lacks_the_rights(err, .ip, .icmp), err.msg()
		eprintln('skipping the default raw socket test: ${err}')
		return
	}
	defer {
		c.close() or {}
	}
	assert c.protocol() == .icmp
}
