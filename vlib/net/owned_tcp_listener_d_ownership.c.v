module net

// OwnedTcpListener closes its listening socket at scope exit in ownership builds.
// Use it with `-ownership` only: `-autofree` does not check moves,
// so there the owner must not be copied.
@[noinit]
pub struct OwnedTcpListener implements Drop {
mut:
	inner &TcpListener
}

// listen_tcp_owned opens a TCP listener whose lifetime follows the returned owner.
pub fn listen_tcp_owned(family AddrFamily, saddr string, options ListenOptions) !OwnedTcpListener {
	return OwnedTcpListener{
		inner: listen_tcp(family, saddr, options)!
	}
}

// addr returns the local address of the listening socket.
pub fn (owner &OwnedTcpListener) addr() !Addr {
	if isnil(owner.inner) {
		return error('TCP listener is closed')
	}
	return owner.inner.addr()
}

// accept accepts a connection. The caller is responsible for closing the connection.
pub fn (mut owner OwnedTcpListener) accept() !&TcpConn {
	if isnil(owner.inner) {
		return error('TCP listener is closed')
	}
	return owner.inner.accept()
}

// close releases the listener early. Repeated calls have no effect.
pub fn (mut owner OwnedTcpListener) close() ! {
	if isnil(owner.inner) {
		return
	}
	defer {
		// Only the owner can access the heap listener allocated by listen_tcp.
		unsafe {
			free(owner.inner)
			owner.inner = nil
		}
	}
	owner.inner.close()!
}

// drop releases the listener if it is still open.
pub fn (mut owner OwnedTcpListener) drop() {
	owner.close() or {}
}
