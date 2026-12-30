module net

import time

pub struct UdpConn {
pub mut:
	sock UdpSocket
mut:
	write_deadline time.Time
	read_deadline  time.Time
	read_timeout   time.Duration
	write_timeout  time.Duration
	is_blocking    bool = true
}

// dial_udp opens a UDP connection to raddr. The caller must close it.
pub fn dial_udp(raddr string) !&UdpConn {
	conn := dial_udp_conn(raddr)!
	return &conn
}

// listen_udp binds a UDP socket to laddr. The caller must close it.
pub fn listen_udp(laddr string) !&UdpConn {
	conn := listen_udp_conn(laddr)!
	return &conn
}
