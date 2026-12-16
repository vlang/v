module net

fn test_interfaces_have_loopback() {
	ifaces := interfaces()!
	assert ifaces.len > 0
	mut found_loopback := false
	for f in ifaces {
		assert f.name != ''
		for a in f.addrs {
			if a == '127.0.0.1' || a == '::1' {
				found_loopback = true
			}
		}
	}
	assert found_loopback, 'expected a loopback address on some interface'
}

fn test_is_ip() {
	assert is_ipv4('127.0.0.1')
	assert !is_ipv4('::1')
	assert is_ipv6('::1')
	assert is_ip('127.0.0.1')
	assert is_ip('::1')
	assert !is_ip('not an ip')
}

fn test_listen_tcp_tries_resolved_addresses_in_order() ! {
	unavailable := resolve_addrs('192.0.2.1:0', .ip, .tcp)![0]
	available := resolve_addrs('127.0.0.1:0', .ip, .tcp)![0]
	mut listener :=
		listen_tcp_with_addresses([unavailable, available], 'resolved addresses', ListenOptions{})!
	defer {
		listener.close() or {}
	}
	assert listener.addr()!.family() == .ip
}
