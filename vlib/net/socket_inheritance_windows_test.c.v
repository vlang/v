// vtest build: windows

// V starts child processes with handle inheritance on, so a child gets a copy of every inheritable
// handle of its parent. A socket that a child holds stays open after the parent closes it: the
// port keeps accepting connections and cannot be bound again, until the child exits.
import net
import net.unix
import os

fn C.GetHandleInformation(hObject voidptr, lpdwFlags voidptr) bool

fn is_inheritable(handle int) bool {
	mut flags := u32(0)
	assert C.GetHandleInformation(voidptr(uint(handle)), voidptr(&flags)), 'handle ${handle} is not valid'
	return flags & u32(C.HANDLE_FLAG_INHERIT) != 0
}

// start_child starts a process that outlives the checks made beside it, with no redirection.
fn start_child() &os.Process {
	mut child := os.new_process(os.join_path(os.getenv('SystemRoot'), 'System32', 'ping.exe'))
	child.set_args(['-n', '60', '127.0.0.1'])
	child.create_no_window = true
	child.run()
	assert child.is_alive()
	return child
}

fn stop_child(mut child os.Process) {
	child.signal_kill()
	child.wait()
	child.close()
}

fn check_tcp_sockets(family net.AddrFamily, saddr string) ! {
	mut listener := net.listen_tcp(family, saddr)!
	defer {
		listener.close() or {}
	}
	mut client := net.dial_tcp(listener.addr()!.str())!
	defer {
		client.close() or {}
	}
	mut accepted := listener.accept()!
	defer {
		accepted.close() or {}
	}
	assert !is_inheritable(listener.sock.handle), '${family} listener'
	assert !is_inheritable(client.sock.handle), '${family} dialed'
	assert !is_inheritable(accepted.sock.handle), '${family} accepted'
}

fn test_tcp_ip_sockets_are_not_inheritable() ! {
	check_tcp_sockets(.ip, '127.0.0.1:0')!
}

fn test_tcp_ip6_sockets_are_not_inheritable() ! {
	check_tcp_sockets(.ip6, '[::1]:0')!
}

fn test_udp_sockets_are_not_inheritable() ! {
	mut server := net.listen_udp('127.0.0.1:0')!
	defer {
		server.close() or {}
	}
	mut client := net.dial_udp(server.sock.address()!.str())!
	defer {
		client.close() or {}
	}
	assert !is_inheritable(server.sock.handle), 'udp listener'
	assert !is_inheritable(client.sock.handle), 'udp dialed'
}

fn test_unix_sockets_are_not_inheritable() ! {
	socket_path := os.join_path(os.temp_dir(), 'v_inherit_${os.getpid()}.sock')
	mut listener := unix.listen_stream(socket_path)!
	defer {
		listener.close() or {}
	}
	mut client := unix.connect_stream(socket_path)!
	defer {
		client.close() or {}
	}
	mut accepted := listener.accept()!
	defer {
		accepted.close() or {}
	}
	assert !is_inheritable(listener.sock.handle), 'unix listener'
	assert !is_inheritable(client.sock.handle), 'unix dialed'
	assert !is_inheritable(accepted.sock.handle), 'unix accepted'
}

fn test_raw_sockets_are_not_inheritable() ! {
	mut conn := net.new_raw_socket() or {
		// Windows can refuse raw sockets to an account without administrator rights.
		assert err.code() == int(net.WsaError.wsaeacces), err.msg()
		eprintln('> skipped the raw socket check, this account may not open one')
		return
	}
	defer {
		conn.close() or {}
	}
	assert !is_inheritable(conn.sock.handle), 'raw'
}

fn test_closed_tcp_listener_refuses_connections_while_a_child_is_alive() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	saddr := listener.addr()!.str()
	mut child := start_child()
	defer {
		stop_child(mut child)
	}
	listener.close()!
	if mut conn := net.dial_tcp(saddr) {
		conn.close() or {}
		assert false, '${saddr} still accepts connections after its listener was closed'
	}
	assert child.is_alive(), 'the child ended too early for this test to show anything'
}

fn test_closed_udp_port_can_be_bound_again_while_a_child_is_alive() ! {
	mut first := net.listen_udp('127.0.0.1:0')!
	saddr := first.sock.address()!.str()
	mut child := start_child()
	defer {
		stop_child(mut child)
	}
	first.close()!
	// SO_REUSEADDR, which listen_udp sets, would let a second socket share the port, so this
	// binds without it.
	addr := net.resolve_addrs(saddr, .ip, .udp)![0]
	handle := net.socket_error(C.socket(i32(net.AddrFamily.ip), i32(net.SocketType.udp), 0))!
	defer {
		net.close(handle) or {}
	}
	net.socket_error_message(C.bind(handle, voidptr(&addr), addr.len()),
		'${saddr} is still in use after its socket was closed')!
	assert child.is_alive(), 'the child ended too early for this test to show anything'
}

fn ipv6_only(handle int) int {
	// For a UDP socket Windows writes one byte only, so the rest must start as 0.
	mut value := i32(0)
	mut len := u32(sizeof(i32))
	assert C.getsockopt(handle, C.IPPROTO_IPV6, C.IPV6_V6ONLY, voidptr(&value), &len) == 0
	return value
}

// Windows keeps the IPV6_V6ONLY option on an IPv4 socket too, where it starts as 1.
fn test_udp_ip4_socket_does_not_get_the_dual_stack_option() ! {
	mut listener := net.listen_udp('127.0.0.1:0')!
	defer {
		listener.close() or {}
	}
	assert ipv6_only(listener.sock.handle) == 1
}
