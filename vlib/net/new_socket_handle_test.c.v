import net
import time

fn socket_type(handle int) !int {
	mut value := i32(0)
	mut size := u32(sizeof(value))
	net.socket_error(C.getsockopt(handle, C.SOL_SOCKET, C.SO_TYPE, voidptr(&value), &size))!
	return int(value)
}

fn test_new_socket_handle_opens_a_socket_of_the_requested_type() ! {
	for typ in [net.SocketType.tcp, .udp] {
		handle := net.new_socket_handle(.ip, typ, 0)!
		defer {
			net.close(handle) or {}
		}
		assert socket_type(handle)! == int(typ)
	}
}

fn test_new_socket_handle_passes_the_protocol_on() {
	// A stream socket cannot use UDP, so the call only succeeds if the protocol is dropped.
	handle := net.new_socket_handle(.ip, .tcp, int(C.IPPROTO_UDP)) or {
		assert err.msg().starts_with('net: socket error: '), err.msg()
		assert err.code() > 0
		return
	}
	net.close(handle) or {}
	assert false, 'a stream socket was opened with the UDP protocol'
}

// An IPv4 TCP or UDP socket cannot be bound to an IPv6 address.
fn test_listeners_on_an_ipv6_address_get_an_ipv6_socket() ! {
	mut tcp := net.listen_tcp(.ip6, '[::1]:0')!
	defer {
		tcp.close() or {}
	}
	assert tcp.addr()!.family() == .ip6
	mut udp := net.listen_udp('[::1]:0')!
	defer {
		udp.close() or {}
	}
	assert udp.sock.address()!.family() == .ip6
}

fn receive_one(handle int, received chan int) {
	mut buf := [1]u8{}
	received <- int(C.recv(handle, voidptr(&buf[0]), 1, 0))
}

fn send_one(handle int, sent chan int) {
	buf := [u8(`x`)]!
	sent <- int(C.send(handle, voidptr(&buf[0]), 1, 0))
}

// On Windows, a socket opened without the overlapped flag runs one operation at a time.
fn test_a_socket_can_send_while_another_thread_waits_to_receive() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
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
	// The receive has to block, also with `-d net_nonblocking_sockets`.
	net.set_blocking(client.sock.handle, true)!
	received := chan int{cap: 1}
	sent := chan int{cap: 1}
	receiver := spawn receive_one(client.sock.handle, received)
	time.sleep(200 * time.millisecond)
	sender := spawn send_one(client.sock.handle, sent)
	mut sent_in_time := false
	select {
		n := <-sent {
			assert n == 1
			sent_in_time = true
		}
		5 * time.second {
		}
	}
	// This ends the receive, and with it a send that had to wait for it.
	accepted.write_string('y')!
	receiver.wait()
	sender.wait()
	assert sent_in_time, 'the send waited for the receive'
	received_count := <-received
	assert received_count == 1
}
