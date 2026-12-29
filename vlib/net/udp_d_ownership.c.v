module net

import time

pub struct UdpConn implements Drop {
pub mut:
	sock UdpSocket
mut:
	write_deadline time.Time
	read_deadline  time.Time
	read_timeout   time.Duration
	write_timeout  time.Duration
	is_blocking    bool = true
}

// dial_udp opens a UDP connection that closes when its owner leaves scope.
pub fn dial_udp(raddr string) !UdpConn {
	return dial_udp_conn(raddr)
}

// listen_udp binds a UDP socket that closes when its owner leaves scope.
pub fn listen_udp(laddr string) !UdpConn {
	return listen_udp_conn(laddr)
}

fn (mut c UdpConn) drop() {
	if c.sock.is_open {
		c.close() or {}
	}
}
