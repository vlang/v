module ice

import net
import time
import webrtc.mdns
import webrtc.netaddr
import webrtc.transport

// query_for builds a one-question multicast DNS query by hand: the mdns
// module's encoder is private to it, and what this test checks is ICE's side
// of the wiring.
fn query_for(name string, family netaddr.Family) []u8 {
	mut query := [u8(0), 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0]
	for label in name.trim_right('.').split('.') {
		query << u8(label.len)
		query << label.bytes()
	}
	query << u8(0)
	qtype := if family == .ipv6 { u16(28) } else { u16(1) }
	query << u8(qtype >> 8)
	query << u8(qtype)
	// Class IN with the unicast-response bit, so the answer comes back to the
	// ephemeral port this test reads from.
	query << u8(0x80)
	query << u8(1)
	return query
}

fn test_mdns_host_candidates_are_named_and_answered() ! {
	// An ephemeral port, so the test neither needs the multicast group nor
	// fights the system responder for port 5353.
	mut responder := mdns.Responder.new(port: 0)!
	responder.start()
	defer {
		responder.close()
	}

	mut agent := Agent.new(
		mdns_host_candidates: true
		mdns_responder:       responder
	)!
	defer {
		agent.close()
	}
	agent.gather()!

	mut named := ?Candidate(none)
	for candidate in agent.local_candidates() {
		// IPv4: the responder socket is IPv4, so a query can only reach it
		// over IPv4.
		if candidate.hostname != '' && candidate.address.ip.family == .ipv4 {
			named = candidate
			break
		}
	}
	candidate := named or { return error('no IPv4 host candidate carries an mDNS name') }
	assert candidate.hostname.ends_with('.local')

	mut conn := net.listen_udp('0.0.0.0:0')!
	defer {
		conn.close() or {}
	}
	destination := transport.socket_addr_to_net(netaddr.SocketAddr.new(candidate.address.ip, responder.port))!
	conn.write_to(destination, query_for(candidate.hostname, candidate.address.ip.family))!
	conn.set_read_timeout(2 * time.second)
	mut buf := []u8{len: 4096}
	n, _ := conn.read(mut buf)!
	answer := buf[..n].clone()
	assert answer.len > 12
	octets := candidate.address.ip.octets
	start := answer.len - octets.len
	assert answer[start..] == octets
}

fn test_host_candidates_carry_addresses_by_default() ! {
	mut agent := Agent.new()!
	defer {
		agent.close()
	}
	agent.gather()!

	candidates := agent.local_candidates()
	assert candidates.len > 0
	for candidate in candidates {
		assert candidate.hostname == ''
	}
}

// ask_responder sends query to the responder through destination and returns
// the reply, or an empty slice when nothing answers within timeout.
fn ask_responder(responder &mdns.Responder, query []u8, destination netaddr.IpAddr, timeout time.Duration) []u8 {
	mut conn := net.listen_udp('0.0.0.0:0') or { return []u8{} }
	defer {
		conn.close() or {}
	}
	address := transport.socket_addr_to_net(netaddr.SocketAddr.new(destination, responder.port)) or {
		return []u8{}
	}
	conn.write_to(address, query) or { return []u8{} }
	conn.set_read_timeout(timeout)
	mut buf := []u8{len: 4096}
	n, _ := conn.read(mut buf) or { return []u8{} }
	return buf[..n]
}

// keeps_its_source reports whether a datagram this host sends to its own
// address arrives from that address. Docker masquerades what leaves the bridge
// network, which also rewrites datagrams to the bridge's own address: they
// arrive from another interface, and the responder is right not to answer.
fn keeps_its_source(address netaddr.IpAddr) !bool {
	mut receiver := net.listen_udp('0.0.0.0:0')!
	defer {
		receiver.close() or {}
	}
	mut sender := net.listen_udp('0.0.0.0:0')!
	defer {
		sender.close() or {}
	}
	port := transport.local_addr(receiver)!.port
	sender.write_to(transport.socket_addr_to_net(netaddr.SocketAddr.new(address, port))!, [
		u8(1),
	])!
	receiver.set_read_timeout(2 * time.second)
	mut buf := []u8{len: 16}
	_, peer := receiver.read(mut buf)!
	return transport.socket_addr_from_net(peer)!.ip.equal(address)
}

fn test_closing_an_agent_withdraws_its_names_from_a_shared_responder() ! {
	mut responder := mdns.Responder.new(port: 0)!
	responder.start()
	defer {
		responder.close()
	}

	mut agent := Agent.new(
		mdns_host_candidates: true
		mdns_responder:       responder
	)!
	agent.gather()!

	mut named := []Candidate{}
	for candidate in agent.local_candidates() {
		// IPv4 only: the responder socket is IPv4.
		if candidate.hostname != '' && candidate.address.ip.family == .ipv4
			&& keeps_its_source(candidate.address.ip)! {
			named << candidate
		}
	}
	assert named.len > 0
	// Positive control: while the agent is open, its names are answered.
	for candidate in named {
		query := query_for(candidate.hostname, candidate.address.ip.family)
		assert ask_responder(responder, query, candidate.address.ip, 2 * time.second).len > 0
	}

	agent.close()

	// The shared responder stays open, but answers for this agent's names must
	// stop: they point at an address this connection no longer has.
	for candidate in named {
		query := query_for(candidate.hostname, candidate.address.ip.family)
		assert ask_responder(responder, query, candidate.address.ip, 500 * time.millisecond).len == 0
	}
	responder.register('still-here.local', [netaddr.IpAddr.v4(127, 0, 0, 1)])!
	assert ask_responder(responder, query_for('still-here.local', .ipv4), netaddr.IpAddr.v4(127, 0, 0, 1),
		2 * time.second).len > 0
}

fn test_mdns_names_are_uuid_v4() ! {
	for _ in 0 .. 8 {
		name := mdns_name()!
		assert name.ends_with('.local')
		uuid := name[..36]
		// RFC 4122: the version nibble is 4 and the variant nibble is 10xx.
		assert uuid[14] == `4`
		assert uuid[19] in [`8`, `9`, `a`, `b`]
	}
}

fn test_a_failed_gather_is_not_reported_as_success() ! {
	mut agent := Agent.new()!
	defer {
		agent.close()
	}
	// The state a gathering that failed on its way to the responder leaves:
	// the guard is set, so a second call must not return quietly.
	agent.mu.lock()
	agent.gathering_done = true
	agent.gather_failure = 'the responder could not bind'
	agent.set_state(.failed)
	agent.mu.unlock()

	mut message := ''
	agent.gather() or { message = err.msg() }
	assert message.contains('the responder could not bind')
}
