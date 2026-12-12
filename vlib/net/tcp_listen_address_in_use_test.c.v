import net

fn address_in_use_code() int {
	$if windows {
		return int(net.WsaError.wsaeaddrinuse)
	} $else {
		return C.EADDRINUSE
	}
}

// A second listener on an address and port that is already listening must fail on every
// platform. On Windows, SO_REUSEADDR used to let it succeed (issue #32326).
fn test_second_listen_tcp_on_the_same_address_and_port_fails() ! {
	mut first := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer {
		first.close() or {}
	}
	port := first.addr()!.port()!
	saddr := '127.0.0.1:${port}'
	mut second := net.listen_tcp(.ip, saddr) or {
		assert err.code() == address_in_use_code(), err.msg()
		return
	}
	second.close() or {}
	assert false, 'a second listener bound ${saddr}, which is already listening'
}
