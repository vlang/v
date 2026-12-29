// vtest vflags: -ownership -gc none
import net

fn assert_socket_closed(handle int) {
	if _ := net.addr_from_socket_handle(handle) {
		assert false, 'UDP socket is still open after scope exit'
	}
}

fn test_udp_scope_exit_closes_listener_and_dialer() ! {
	mut listener_handle := -1
	{
		listener := net.listen_udp('127.0.0.1:0')!
		listener_handle = listener.sock.handle
		addr := listener.sock.address()!
		mut dialer_handle := -1
		{
			dialer := net.dial_udp(addr.str()) or { panic(err) }
			dialer_handle = dialer.sock.handle
			net.addr_from_socket_handle(dialer_handle)!
		}
		assert_socket_closed(dialer_handle)
		net.addr_from_socket_handle(listener_handle)!
	}
	assert_socket_closed(listener_handle)
}

fn test_udp_explicit_close_preserves_reused_handle() ! {
	mut replacement := -1
	{
		mut listener := net.listen_udp('127.0.0.1:0')!
		handle := listener.sock.handle
		listener.close()!
		assert_socket_closed(handle)
		replacement = net.new_socket_handle(.ip, .udp, 0)!
	}
	defer { net.close(replacement) or {} }
	net.set_blocking(replacement, true)!
}
