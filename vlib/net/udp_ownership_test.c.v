// vtest vflags: -ownership -gc none
import net

// Bind without SO_REUSEADDR so an open socket cannot mask a missed drop.
fn assert_released(addr net.Addr) ! {
	handle := net.new_socket_handle(.ip, .udp, 0)!
	defer { net.close(handle) or {} }
	net.socket_error(C.bind(handle, voidptr(&addr), addr.len()))!
}

struct UdpPair {
mut:
	listener &net.UdpConn
	dialer   &net.UdpConn
}

fn test_udp_pointer_constructors() ! {
	mut pair := UdpPair{
		listener: net.listen_udp('127.0.0.1:0')!
		dialer:   net.dial_udp('127.0.0.1:9')!
	}
	pair.listener.close()!
	pair.dialer.close()!
}

fn test_udp_scope_exit_closes_listener_and_dialer() ! {
	mut local := net.new_ip(0, [4]u8{})
	{
		listener := net.listen_udp_owned('127.0.0.1:0')!
		local = listener.addr()!
		mut dialer_addr := net.new_ip(0, [4]u8{})
		{
			dialer := net.dial_udp_owned(local.str()) or { panic(err) }
			dialer_addr = dialer.addr()!
		}
		assert_released(dialer_addr)!
		listener.addr()!
	}
	assert_released(local)!
}

fn test_udp_scope_exit_after_assert() ! {
	mut outer := net.listen_udp('127.0.0.1:0')!
	defer { outer.close() or {} }
	mut addr := net.new_ip(0, [4]u8{})
	{
		inner := net.listen_udp_owned('127.0.0.1:0')!
		addr = inner.addr()!
		assert inner.addr()!.port()! == addr.port()!
	}
	assert_released(addr)!
}

fn test_udp_explicit_close_preserves_reused_handle() ! {
	mut replacement := -1
	{
		mut listener := net.listen_udp_owned('127.0.0.1:0')!
		addr := listener.addr()!
		listener.close()!
		replacement = net.new_socket_handle(.ip, .udp, 0)!
		net.socket_error(C.bind(replacement, voidptr(&addr), addr.len()))!
		listener.close()!
		if _ := listener.addr() {
			assert false
		}
		if _ := listener.write([u8(1)]) {
			assert false
		}
		if _ := listener.write_to(addr, [u8(1)]) {
			assert false
		}
		mut buf := []u8{len: 1}
		if _, _ := listener.read(mut buf) {
			assert false
		}
	}
	defer { net.close(replacement) or {} }
	net.set_blocking(replacement, true)!
}

fn test_owned_udp_round_trip() ! {
	mut server := net.listen_udp_owned('127.0.0.1:0')!
	defer { server.close() or {} }
	mut client := net.dial_udp_owned(server.addr()!.str())!
	defer { client.close() or {} }
	assert client.write([u8(42)])! == 1
	mut buf := []u8{len: 1}
	n, from := server.read(mut buf)!
	assert n == 1 && buf[0] == 42
	assert server.write_to(from, [u8(43)])! == 1
	m, _ := client.read(mut buf)!
	assert m == 1 && buf[0] == 43
}

fn test_udp_moved_owner_close_preserves_replacement() ! {
	mut replacement := -1
	{
		first := net.listen_udp_owned('127.0.0.1:0')!
		addr := first.addr()!
		mut owner := first
		owner.close()!
		replacement = net.new_socket_handle(.ip, .udp, 0)!
		net.socket_error(C.bind(replacement, voidptr(&addr), addr.len()))!
		owner.close()!
	}
	defer { net.close(replacement) or {} }
	net.set_blocking(replacement, true)!
}

fn test_udp_moved_owner_drop_preserves_replacement() ! {
	mut replacement := -1
	{
		first := net.listen_udp_owned('127.0.0.1:0')!
		addr := first.addr()!
		{
			owner := first
			owner.addr()!
		}
		replacement = net.new_socket_handle(.ip, .udp, 0)!
		net.socket_error(C.bind(replacement, voidptr(&addr), addr.len()))!
	}
	defer { net.close(replacement) or {} }
	net.set_blocking(replacement, true)!
}
