module net

// OwnedTcpConn owns a dialed TCP connection until close or scope exit.
// Use it with `-ownership` only: `-autofree` does not check moves,
// so there the owner must not be copied.
@[noinit]
pub struct OwnedTcpConn implements Drop {
mut:
	inner &TcpConn
}

// dial_tcp_owned connects to address and returns a scope-owned connection.
pub fn dial_tcp_owned(address string) !OwnedTcpConn {
	return OwnedTcpConn{
		inner: dial_tcp(address)!
	}
}

// read reads up to buf.len bytes from the open connection.
pub fn (c &OwnedTcpConn) read(mut buf []u8) !int {
	if isnil(c.inner) {
		return error('TCP connection is closed')
	}
	return c.inner.read(mut buf)
}

// write sends bytes on the open connection.
pub fn (mut c OwnedTcpConn) write(bytes []u8) !int {
	if isnil(c.inner) {
		return error('TCP connection is closed')
	}
	return c.inner.write(bytes)
}

// write_string sends s on the open connection.
pub fn (mut c OwnedTcpConn) write_string(s string) !int {
	if isnil(c.inner) {
		return error('TCP connection is closed')
	}
	return c.inner.write_string(s)
}

// close releases the connection early. Repeated calls have no effect.
pub fn (mut c OwnedTcpConn) close() ! {
	if isnil(c.inner) {
		return
	}
	defer {
		// Only this owner can access the heap allocation returned by dial_tcp.
		unsafe {
			free(c.inner)
			c.inner = nil
		}
	}
	c.inner.close()!
}

// drop releases the connection, ignoring close errors.
pub fn (mut c OwnedTcpConn) drop() {
	c.close() or {}
}
