module transport

import net
import webrtc.netaddr

// Multicast UDP, for protocols that listen on a shared group port. The mDNS
// responder is the first user: every responder on the machine has to bind the
// same port and join the same group.
//
// This lives in transport rather than in the protocol module because it is the
// one place that already knows the platform's socket representation.

$if windows {
	#include <winsock2.h>
	#include <ws2tcpip.h>
} $else {
	#include <sys/socket.h>
	#include <netinet/in.h>
	#include <arpa/inet.h>
	#include <unistd.h>
}

// mdns_group is the link-local multicast group of RFC 6762.
pub const mdns_group = '224.0.0.251'

// multicast_ttl is the TTL RFC 6762 section 11 requires: the group is
// link-local, and a TTL of 255 keeps middleboxes from treating the packet as
// off-net. A lower value silently limits a query to the sender's subnet.
const multicast_ttl = 255

// listen_multicast binds a UDP socket to port on every interface and joins the
// mDNS group on each of them.
//
// Joining on one interface only would answer the peers on the default route:
// a machine with Wi-Fi and Ethernet (or a VPN) would be unreachable by name on
// the other links.
pub fn listen_multicast(port u16) !&net.UdpConn {
	mut conn := open_multicast_socket(port)!
	join_mdns_group(mut conn) or {
		conn.close() or {}
		return err
	}
	conn.set_multicast_ttl(multicast_ttl) or {
		conn.close() or {}
		return error('transport: setting the multicast TTL: ${err.msg()}')
	}
	return conn
}

// join_mdns_group joins the mDNS group on every address of every interface
// that is up.
//
// An IPv6 address is skipped: the group is IPv4, and joining it through a v6
// interface address is not something the socket API supports. When no
// interface can be enumerated, the default interface is tried instead, which is
// what a minimal or unusual network stack offers.
fn join_mdns_group(mut conn net.UdpConn) ! {
	interfaces := net.interfaces() or { []net.Interface{} }
	mut joined := 0
	for entry in interfaces {
		if !entry.up {
			continue
		}
		for address in entry.addrs {
			if address.contains(':') {
				continue
			}
			conn.join_multicast_group(mdns_group, address) or { continue }
			joined++
		}
	}
	if joined == 0 {
		conn.join_multicast_group(mdns_group, '') or {
			return error('transport: joining ${mdns_group}: ${err.msg()}')
		}
	}
}

// local_address_for returns the local address the routing table would send
// from to reach peer, which is the address of the interface a query from peer
// arrived on.
//
// A connected UDP socket sends nothing: connect() only asks the kernel to
// choose a route, and getsockname() then reports the source address it chose.
pub fn local_address_for(peer netaddr.SocketAddr) ?netaddr.IpAddr {
	mut remote := socket_addr_to_net(peer) or { return none }
	fd := int(C.socket(i32(C.AF_INET), i32(C.SOCK_DGRAM), 0))
	if fd < 0 {
		return none
	}
	defer {
		close_raw(fd)
	}
	if C.connect(fd, voidptr(&remote), remote.len()) != 0 {
		return none
	}
	mut local := net.new_ip(0, [u8(0), 0, 0, 0])
	$if windows {
		mut size := int(local.len())
		if C.getsockname(fd, voidptr(&local), &size) != 0 {
			return none
		}
	} $else {
		mut size := local.len()
		if C.getsockname(fd, voidptr(&local), &size) != 0 {
			return none
		}
	}
	address := socket_addr_from_net(local) or { return none }
	return address.ip
}

// open_multicast_socket binds the port.
//
// net.listen_udp sets SO_REUSEADDR before binding, which shares the port
// wherever the system responder does the same. Elsewhere (Darwin's
// mDNSResponder, and any BSD responder) SO_REUSEPORT is set as well, and net
// does not expose it, so the socket is configured by hand and then duplicated
// over the descriptor of a UdpConn. After that, timeouts, group membership and
// every read and write are net's.
fn open_multicast_socket(port u16) !&net.UdpConn {
	$if windows {
		// Winsock sockets are not CRT descriptors, so the duplicate below
		// cannot work there; SO_REUSEADDR is what Windows has.
		return net.listen_udp('0.0.0.0:${port}')
	} $else {
		mut conn := net.listen_udp('0.0.0.0:0') or {
			return error('transport: creating the multicast socket: ${err.msg()}')
		}
		fd := bind_shared(port) or {
			conn.close() or {}
			return err
		}
		if C.dup2(fd, conn.sock.handle) < 0 {
			close_raw(fd)
			conn.close() or {}
			return error('transport: duplicating the socket failed')
		}
		net.close(fd) or {}
		return conn
	}
}

// bind_shared creates a UDP socket bound to port with the reuse options set
// before the bind. The order matters: an option set afterwards does not change
// whether the bind would have been allowed, and sharing the port with the
// system responder is exactly a bind-time decision.
fn bind_shared(port u16) !int {
	$if windows {
		return 0
	} $else {
		fd := int(C.socket(i32(C.AF_INET), i32(C.SOCK_DGRAM), 0))
		if fd < 0 {
			return error('transport: creating a socket failed')
		}
		mut one := 1
		if C.setsockopt(fd, C.SOL_SOCKET, C.SO_REUSEADDR, voidptr(&one), sizeof(one)) != 0 {
			close_raw(fd)
			return error('transport: setting SO_REUSEADDR failed')
		}
		if C.setsockopt(fd, C.SOL_SOCKET, C.SO_REUSEPORT, voidptr(&one), sizeof(one)) != 0 {
			close_raw(fd)
			return error('transport: setting SO_REUSEPORT failed')
		}
		local := net.new_ip(port, [u8(0), 0, 0, 0])
		if C.bind(fd, voidptr(&local), local.len()) != 0 {
			close_raw(fd)
			return error('transport: binding port ${port} failed')
		}
		return fd
	}
}

// close_raw closes a descriptor that no UdpConn owns.
fn close_raw(fd int) {
	$if windows {
		C.closesocket(fd)
	} $else {
		C.close(fd)
	}
}
