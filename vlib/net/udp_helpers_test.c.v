module net

import os
import time

fn test_udp_write_to_string_and_timeout_accessors() ! {
	mut receiver := listen_udp('127.0.0.1:0')!
	defer {
		receiver.close() or {}
	}
	mut sender := listen_udp('127.0.0.1:0')!
	defer {
		sender.close() or {}
	}
	addr := receiver.sock.address()!
	written := sender.write_to_string(addr, 'hello')!
	assert written == 5
	mut buf := []u8{len: 16}
	read, from := receiver.read(mut buf)!
	assert read == 5
	assert buf[..read].bytestr() == 'hello'
	assert from.family() == .ip
	sender.set_write_timeout(time.second)
	assert sender.write_timeout() == time.second
	sender.set_read_timeout(2 * time.second)
	assert sender.read_timeout() == 2 * time.second
	sender.wait_for_write()!
}

fn test_udp_set_dualstack_toggles_ipv6_only() ! {
	// A bare socket, before bind: changing IPV6_V6ONLY after bind is not
	// portable.
	mut s := UdpSocket{
		handle: socket_error(C.socket(i32(AddrFamily.ip6), i32(SocketType.udp), 0))!
	}
	defer {
		s.close() or {}
	}
	s.set_dualstack(false)!
	s.set_dualstack(true)!
}

fn test_parse_ipv6_multicast_helpers() ! {
	m := parse_ipv6_multicast_addr('[ff02::1]')!
	assert m[0] == 0xff
	assert m[1] == 0x02
	assert m[15] == 1
	if _ := parse_ipv6_multicast_addr('2001:db8::1') {
		assert false, 'a non-multicast address must be rejected'
	} else {
		assert err.msg().contains('not an ipv6 multicast address')
	}
	if _ := parse_ipv6_multicast_addr('nonsense') {
		assert false, 'a malformed address must be rejected'
	} else {
		assert err.msg().contains('invalid ipv6 multicast address')
	}
	assert parse_ipv6_interface_index('')! == 0
	assert parse_ipv6_interface_index('3')! == 3
	if _ := parse_ipv6_interface_index('eth0') {
		assert false, 'a named interface must be rejected'
	} else {
		assert err.msg().contains('numeric interface index')
	}
}

fn test_udp_failed_bind_releases_socket() ! {
	$if linux {
		before := os.ls('/proc/self/fd')!.len
		for _ in 0 .. 3 {
			mut listener := listen_udp('192.0.2.1:0') or { continue }
			// Linux can be configured to allow nonlocal binds.
			listener.close()!
			return
		}
		assert os.ls('/proc/self/fd')!.len == before
	}
}
