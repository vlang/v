module net

pub struct Socket {
pub:
	handle int
}

// address gets the address of a socket
pub fn (s &Socket) address() !Addr {
	return addr_from_socket_handle(s.handle)!
}

// new_socket_handle opens a socket and returns its handle, which the caller has to close.
// A `protocol` of 0 selects the default protocol for the given `family` and `typ`.
// On Windows, child processes do not inherit the socket, nor the sockets accepted from it.
pub fn new_socket_handle(family AddrFamily, typ SocketType, protocol int) !int {
	$if windows {
		// socket() makes inheritable handles. Clearing the flag afterwards is not enough: accept()
		// returns inheritable sockets unless the listener was created with no_handle_inherit, and
		// another thread can start a child in between. socket() also sets the overlapped flag.
		return socket_error(int(C.WSASocketW(i32(family), i32(typ), i32(protocol), nil,
			0, u32(C.WSA_FLAG_OVERLAPPED) | wsa_flag_no_handle_inherit)))
	} $else {
		return socket_error(C.socket(i32(family), i32(typ), i32(protocol)))
	}
}

// set_blocking will change the state of the socket to either blocking,
// when state is true, or non blocking (false).
pub fn set_blocking(handle int, state bool) ! {
	$if windows {
		t := if state { u32(0) } else { u32(1) }
		// winsock2.h takes u_long *, which is a different C type from u32 *;
		// voidptr converts implicitly in C, so every compiler accepts it.
		socket_error(C.ioctlsocket(handle, fionbio, voidptr(&t)))!
	} $else {
		mut flags := C.fcntl(handle, C.F_GETFL, 0)
		if state {
			flags &= ~C.O_NONBLOCK
		} else {
			flags |= C.O_NONBLOCK
		}
		socket_error(C.fcntl(handle, C.F_SETFL, flags))!
	}
}
