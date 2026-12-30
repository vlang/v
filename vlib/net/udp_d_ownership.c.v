module net

$if !autofree {
	// OwnedUdpConn owns a UDP socket in ownership builds.
	@[noinit]
	pub struct OwnedUdpConn implements Drop {
	mut:
		conn UdpConn
	}

	// dial_udp_owned opens an owned UDP connection to raddr.
	pub fn dial_udp_owned(raddr string) !OwnedUdpConn {
		return OwnedUdpConn{ conn: dial_udp_conn(raddr)! }
	}

	// listen_udp_owned binds an owned UDP socket to laddr.
	pub fn listen_udp_owned(laddr string) !OwnedUdpConn {
		return OwnedUdpConn{ conn: listen_udp_conn(laddr)! }
	}

	fn (c &OwnedUdpConn) check_open() ! {
		if !c.conn.sock.is_open {
			return error('UDP connection is closed')
		}
	}

	// addr returns the local address without exposing the socket.
	pub fn (c &OwnedUdpConn) addr() !Addr {
		c.check_open()!
		return c.conn.sock.address()
	}

	// write sends a datagram to the remote address.
	pub fn (mut c OwnedUdpConn) write(buf []u8) !int {
		c.check_open()!
		return c.conn.write(buf)
	}

	// write_to sends a datagram to addr.
	pub fn (mut c OwnedUdpConn) write_to(addr Addr, buf []u8) !int {
		c.check_open()!
		return c.conn.write_to(addr, buf)
	}

	// read receives a datagram and returns its length and sender.
	pub fn (mut c OwnedUdpConn) read(mut buf []u8) !(int, Addr) {
		c.check_open()!
		return c.conn.read(mut buf)
	}

	// close releases the socket once, even if called again before drop.
	pub fn (mut c OwnedUdpConn) close() ! {
		if c.conn.sock.is_open {
			c.conn.close()!
		}
	}

	fn (mut c OwnedUdpConn) drop() {
		c.close() or {}
	}
}
