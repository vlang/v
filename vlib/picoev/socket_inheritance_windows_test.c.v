// vtest build: windows
module picoev

import net

fn C.GetHandleInformation(hObject voidptr, lpdwFlags voidptr) bool

fn is_inheritable(fd int) bool {
	mut flags := u32(0)
	assert C.GetHandleInformation(voidptr(uint(fd)), voidptr(&flags)), 'handle ${fd} is not valid'
	return flags & u32(C.HANDLE_FLAG_INHERIT) != 0
}

// Child processes must not get a copy of the server's sockets: see
// vlib/net/socket_inheritance_windows_test.c.v .
fn test_listening_and_accepted_sockets_are_not_inheritable() ! {
	listen_fd := listen(Config{
		host:   '127.0.0.1'
		port:   0
		family: .ip
	})!
	defer {
		close_socket(listen_fd)
	}
	assert !is_inheritable(listen_fd), 'listener'
	listener := net.tcp_socket_from_handle_raw(listen_fd)
	mut client := net.dial_tcp(listener.address()!.str())!
	defer {
		client.close() or {}
	}
	// The listener does not block, and the connection is complete once the dial returns.
	accepted_fd := accept(listen_fd)
	assert accepted_fd > 0
	defer {
		close_socket(accepted_fd)
	}
	assert !is_inheritable(accepted_fd), 'accepted'
}
