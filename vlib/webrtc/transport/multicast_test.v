module transport

import net
import time
import webrtc.netaddr

fn test_listen_multicast_binds_and_carries_datagrams() ! {
	// Port 0 keeps this off the mDNS port, so the test does not need the group
	// to deliver anything: what it checks is that the socket configured by
	// hand is the one the UdpConn drives.
	mut listener := listen_multicast(0)!
	defer {
		listener.close() or {}
	}
	bound := local_addr(listener)!
	assert bound.port > 0

	mut sender := net.listen_udp('127.0.0.1:0')!
	defer {
		sender.close() or {}
	}
	destination := socket_addr_to_net(netaddr.SocketAddr.new(netaddr.IpAddr.v4(127, 0, 0, 1), bound.port))!
	sender.write_to(destination, 'hello'.bytes())!

	listener.set_read_timeout(2 * time.second)
	mut buf := []u8{len: 16}
	n, _ := listener.read(mut buf)!
	assert buf[..n].bytestr() == 'hello'
}

fn test_a_query_sent_to_the_group_reaches_the_socket() ! {
	// The real port this time: a multicast query is sent to 5353, not to an
	// ephemeral one.
	mut listener := listen_multicast(5353)!
	defer {
		listener.close() or {}
	}

	mut sender := net.listen_udp('0.0.0.0:0')!
	defer {
		sender.close() or {}
	}
	destination := socket_addr_to_net(netaddr.SocketAddr.parse('224.0.0.251:5353')!)!
	// Some hosts filter multicast on the default route, or have no route for it (macOS
	// then fails the send), so send it over loopback too. One of the two has to arrive.
	sender.write_to(destination, 'query'.bytes()) or {}
	sender.set_multicast_interface('127.0.0.1') or {}
	sender.write_to(destination, 'query'.bytes()) or {}

	// Other mDNS traffic on the machine may arrive first, so look for our own
	// payload until the deadline rather than trusting the first datagram.
	deadline := time.now().add(2 * time.second)
	mut received := []u8{}
	for time.now() < deadline {
		listener.set_read_timeout(500 * time.millisecond)
		mut buf := []u8{len: 64}
		n, _ := listener.read(mut buf) or { continue }
		if buf[..n].bytestr() == 'query' {
			received = buf[..n].clone()
			break
		}
	}
	assert received.bytestr() == 'query', 'the group query never arrived'
}
