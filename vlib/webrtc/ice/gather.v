module ice

import net
import time
import webrtc.internal.randutil
import webrtc.mdns
import webrtc.netaddr
import webrtc.stun
import webrtc.transport

// gather_timeout bounds one server-reflexive lookup. Gathering blocks the
// caller, so a STUN server that is down must not hold up the whole session; the
// host candidates are already usable by then.
const gather_timeout = time.Duration(2 * time.second)

// gather collects local candidates and starts the agent.
//
// Host candidates come from the local interfaces; each gets its own socket, so
// that the address a peer sees is the address we told it about. Server-reflexive
// candidates are then discovered by sending a Binding request out of each of
// those same sockets: a NAT mapping belongs to the source port that created it,
// so a reflexive address discovered on one socket is worthless on another.
//
// It is safe to call more than once; later calls do nothing.
pub fn (mut a Agent) gather() ! {
	a.mu.lock()
	if a.closed {
		a.mu.unlock()
		return AgentError{
			reason: .closed
			detail: 'agent is closed'
		}
	}
	if a.gathering_done {
		state := a.state
		failure := a.gather_failure
		a.mu.unlock()
		// A failed gathering is not retried by returning quietly: the caller
		// would take silence for success and wait for candidates that will
		// never come.
		if state == .failed {
			return AgentError{
				reason: .no_candidates
				detail: if failure != '' { failure } else { 'gathering failed earlier' }
			}
		}
		return
	}
	a.gathering_done = true
	a.set_state(.gathering)
	interfaces := a.config.interfaces
	stun_servers := a.config.stun_servers.clone()
	policy := a.config.gather_policy
	a.mu.unlock()

	a.mu.lock()
	turn_servers := a.config.turn_servers.clone()
	a.mu.unlock()
	if policy == .relay_only && turn_servers.len == 0 {
		// Saying so is the point. Gathering host candidates anyway would leak
		// exactly the addresses this policy exists to hide, and gathering
		// nothing silently would look like a network fault.
		a.mu.lock()
		a.set_state(.failed)
		a.mu.unlock()
		return AgentError{
			reason: .no_candidates
			detail: 'the relay-only policy needs at least one TURN server'
		}
	}

	addresses := local_interface_addresses(interfaces)!
	if addresses.len == 0 {
		a.mu.lock()
		a.set_state(.failed)
		a.mu.unlock()
		return AgentError{
			reason: .no_candidates
			detail: 'no usable local interface addresses'
		}
	}

	// The responder starts before any socket is bound: if it cannot, the
	// privacy request has failed and gathering stops here rather than
	// disclosing the addresses it was meant to hide.
	if a.config.mdns_host_candidates && policy == .all {
		a.open_mdns_responder() or {
			a.mu.lock()
			a.set_state(.failed)
			a.gather_failure = err.msg()
			a.mu.unlock()
			return err
		}
	}

	// A socket exists for every address whatever the policy: the policy
	// controls what is disclosed to the peer, not what this end can send from.
	// Without a socket there would be nothing for a server-reflexive candidate
	// to be reflexive of, and nothing to reach the relay over.
	if mut mux := a.config.udp_mux {
		a.add_mux_candidates(mut mux, policy == .all) or {
			a.mu.lock()
			a.set_state(.failed)
			a.mu.unlock()
			return err
		}
	} else {
		for address in addresses {
			a.add_host_candidate(address, policy == .all) or {
				a.log.warn('skipping ${address}: ${err.msg()}')
				continue
			}
		}
	}

	a.mu.lock()
	bound := a.sockets.len
	a.mu.unlock()
	if bound == 0 {
		a.mu.lock()
		a.set_state(.failed)
		a.mu.unlock()
		return AgentError{
			reason: .no_candidates
			detail: 'every local address failed to bind'
		}
	}

	if policy != .relay_only {
		for server in stun_servers {
			a.gather_reflexive(server) or {
				a.log.warn('server-reflexive gathering via ${server} failed: ${err.msg()}')
				continue
			}
		}
	}

	// Relays last: they are the slowest to set up and the least preferred, and
	// a connection often completes on a host pair before an allocation returns.
	if turn_servers.len > 0 {
		a.gather_relayed()
	}

	// Checked after the reflexive pass, because under the no-host policy that
	// pass is the only thing that can produce a candidate.
	a.mu.lock()
	gathered := a.locals.len
	a.mu.unlock()
	if gathered == 0 {
		a.mu.lock()
		a.set_state(.failed)
		a.mu.unlock()
		return AgentError{
			reason: .no_candidates
			detail: match policy {
				.no_host {
					'the no-host policy gathered nothing; a reachable STUN or TURN server is required'
				}
				.relay_only { 'no relay would allocate an address' }
				.all { 'no candidates could be gathered' }
			}
		}
	}

	a.start()
	return
}

// add_host_candidate binds a socket to a local address and records the
// resulting host candidate.
fn (mut a Agent) add_host_candidate(address netaddr.IpAddr, announce bool) ! {
	mut hostname := ''
	if announce {
		hostname = a.mdns_hostname(address)!
	}
	mut conn, leased := a.bind_host_socket(address)!
	bound := transport.local_addr(conn) or {
		a.release_port(leased)
		conn.close() or {}
		return AgentError{
			reason: .transport
			detail: 'reading the bound address of ${address}: ${err.msg()}'
		}
	}
	// The kernel reports the address it bound, but for a socket bound to a
	// specific interface address that is the address we asked for; keep the
	// zone identifier, which the textual round trip drops.
	base := netaddr.SocketAddr.new(address, bound.port)

	a.mu.lock()
	a.sockets << &LocalSocket{
		base: base
		kind: UdpSocket{
			conn:        conn
			leased_port: leased
		}
	}
	index := a.sockets.len - 1
	a.socket_for[base.str()] = index
	a.mu.unlock()

	if announce {
		a.add_local_candidate(host_candidate(base, hostname))
	}
	return
}

// add_mux_candidates registers the agent with a mux and records a host
// candidate for each of the mux's sockets.
fn (mut a Agent) add_mux_candidates(mut mux UdpMux, announce bool) ! {
	a.mu.lock()
	first := a.sockets.len
	ufrag := a.local_ufrag
	a.mu.unlock()

	mux.register(ufrag, a.inbound, first)!
	for index, base in mux.bases() {
		a.mu.lock()
		a.sockets << &LocalSocket{
			base: base
			kind: MuxSocket{
				mux:   mux
				index: index
			}
		}
		a.socket_for[base.str()] = first + index
		a.mu.unlock()

		if announce {
			hostname := a.mdns_hostname(base.ip)!
			a.add_local_candidate(host_candidate(base, hostname))
		}
	}
}

fn host_candidate(base netaddr.SocketAddr, hostname string) Candidate {
	return Candidate{
		foundation: compute_foundation(.host, base.ip, '', .udp)
		component:  component_rtp
		transport:  .udp
		priority:   compute_priority(.host, default_local_preference(base.ip), component_rtp)
		address:    base
		typ:        .host
		hostname:   hostname
	}
}

// open_mdns_responder starts the responder the host candidate names are
// registered with, creating one on the multicast DNS port unless the caller
// supplied one.
fn (mut a Agent) open_mdns_responder() ! {
	if mut injected := a.config.mdns_responder {
		injected.start()
		a.mu.lock()
		a.mdns_responder = injected
		a.mu.unlock()
		return
	}
	mut responder := mdns.Responder.new(port: mdns.multicast_dns_port) or {
		return AgentError{
			reason: .no_candidates
			detail: 'mdns_host_candidates was requested but the responder could not bind: ${err.msg()}'
		}
	}
	responder.start()
	a.mu.lock()
	a.mdns_responder = responder
	a.owns_mdns_responder = true
	a.mu.unlock()
}

// mdns_hostname registers a random name for address and returns it. An empty
// string means no responder is in use, which is the case unless
// mdns_host_candidates was set.
fn (mut a Agent) mdns_hostname(address netaddr.IpAddr) !string {
	name := mdns_name()!
	// The name is recorded under the same lock close takes, so a name cannot
	// be registered just after close has collected the ones to withdraw.
	a.mu.lock()
	mut responder := a.mdns_responder or {
		a.mu.unlock()
		return ''
	}
	responder.register(name, [address]) or {
		a.mu.unlock()
		return AgentError{
			reason: .no_candidates
			detail: 'registering ${name} for ${address}: ${err.msg()}'
		}
	}
	a.mdns_names << name
	a.mu.unlock()
	return name
}

// mdns_name returns a random RFC 8828 name: a UUID's worth of bytes from the
// CSPRNG, because the name is the only thing standing between the address and
// anything that sees the signalling.
fn mdns_name() !string {
	mut b := randutil.bytes(16)!
	// RFC 4122 version 4 and variant bits: the draft asks for a UUID, and
	// random bytes without them are not one.
	b[6] = (b[6] & 0x0f) | 0x40
	b[8] = (b[8] & 0x3f) | 0x80
	return '${b[0..4].hex()}-${b[4..6].hex()}-${b[6..8].hex()}-${b[8..10].hex()}-${b[10..16].hex()}.local'
}

// bind_host_socket opens the UDP socket a host candidate is gathered on, and
// reports which port the pool handed out so it can be given back later.
//
// Without a pool the kernel picks the port, which is the normal case. With one,
// the port has to come from the pool rather than from a bind attempt: sockets
// are opened with SO_REUSEADDR, so binding a port somebody else already holds
// succeeds and then quietly splits their traffic.
fn (mut a Agent) bind_host_socket(address netaddr.IpAddr) !(&net.UdpConn, ?u16) {
	mut pool := a.config.port_pool or { return bind_udp(address, 0)!, none }

	port := pool.lease() or {
		return AgentError{
			reason: .transport
			detail: 'every port in the configured range is already in use'
		}
	}
	conn := bind_udp(address, port) or {
		pool.release(port)
		return err
	}
	return conn, port
}

fn bind_udp(address netaddr.IpAddr, port u16) !&net.UdpConn {
	// Binding to port 0 lets the kernel choose; the candidate cannot be
	// described until we read back which port it picked.
	bind_target := if address.family == .ipv6 {
		'[${address}]:${port}'
	} else {
		'${address}:${port}'
	}
	return net.listen_udp(bind_target) or {
		return AgentError{
			reason: .transport
			detail: 'binding ${bind_target}: ${err.msg()}'
		}
	}
}

// gather_reflexive asks a STUN server what address it sees each local socket
// coming from.
fn (mut a Agent) gather_reflexive(server string) ! {
	a.mu.lock()
	sockets := a.sockets.clone()
	a.mu.unlock()

	server_addr := netaddr.SocketAddr.parse(server) or {
		return AgentError{
			reason: .transport
			detail: 'bad STUN server address "${server}": ${err.msg()}'
		}
	}
	destination := transport.socket_addr_to_net(server_addr) or {
		return AgentError{
			reason: .transport
			detail: 'bad STUN server address "${server}": ${err.msg()}'
		}
	}

	for index, socket in sockets {
		if socket.kind is RelaySocket {
			continue
		}
		if socket.base.family() != server_addr.family() {
			// A request to an IPv4 server out of an IPv6 socket cannot be
			// routed, and the reverse is equally hopeless.
			continue
		}
		mapped := a.reflexive_lookup(socket, server_addr, destination) or {
			a.log.debug('no reflexive address for ${socket.base} via ${server}: ${err.msg()}')
			continue
		}
		if mapped.equal(socket.base) {
			// The server saw the same address we bound, so there is no NAT in
			// the way and the host candidate already covers this path.
			a.log.debug('${socket.base} is not behind a NAT')
			continue
		}

		candidate := Candidate{
			foundation: compute_foundation(.server_reflexive, socket.base.ip, server, .udp)
			component:  component_rtp
			transport:  .udp
			priority:   compute_priority(.server_reflexive, default_local_preference(mapped.ip),
				component_rtp)
			address:    mapped
			typ:        .server_reflexive
			related:    socket.base
		}

		a.mu.lock()
		a.socket_for[mapped.str()] = index
		a.mu.unlock()
		a.add_local_candidate(candidate)
	}
	return
}

// reflexive_lookup performs one Binding transaction on an existing socket.
//
// This is deliberately not the stunclient package: that one owns its socket,
// and the whole point here is to reuse the socket a host candidate is bound to.
fn (mut a Agent) reflexive_lookup(socket &LocalSocket, server netaddr.SocketAddr, destination net.Addr) !netaddr.SocketAddr {
	if socket.kind is MuxSocket {
		mut mux := socket.kind.mux
		return mux.lookup(socket.kind.index, server)!
	}
	if socket.kind !is UdpSocket {
		return AgentError{
			reason: .wrong_state
			detail: 'a relay has no reflexive address'
		}
	}
	mut request := stun.Message.new(.request, .binding)!
	raw := request.encode(fingerprint: true)!

	mut conn := (socket.kind as UdpSocket).conn
	deadline := time.now().add(gather_timeout)
	mut attempt := 0
	for time.now() < deadline {
		attempt++
		conn.write_to(destination, raw) or {
			return AgentError{
				reason: .transport
				detail: 'sending a Binding request: ${err.msg()}'
			}
		}

		// Retransmit on a doubling schedule, bounded by the overall deadline.
		wait := 100 * time.millisecond * i64(1 << (attempt - 1))
		attempt_deadline := time.now().add(wait)
		for time.now() < attempt_deadline && time.now() < deadline {
			remaining := attempt_deadline - time.now()
			conn.set_read_timeout(remaining)
			mut buf := []u8{len: max_datagram}
			n, peer := conn.read(mut buf) or { break }
			from := transport.socket_addr_from_net(peer) or { continue }
			if from.unmap() != server.unmap() {
				continue
			}

			response := stun.Message.decode(buf[..n]) or { continue }
			if response.transaction_id != request.transaction_id {
				continue
			}
			if response.typ.class != .success_response {
				return AgentError{
					reason: .transport
					detail: 'STUN server answered with ${response.typ.class}'
				}
			}
			return response.reflexive_address()!
		}
	}
	return AgentError{
		reason: .timed_out
		detail: 'no Binding response within ${gather_timeout.milliseconds()}ms'
	}
}

// add_local_candidate records a candidate, pairs it and notifies the
// application.
fn (mut a Agent) add_local_candidate(candidate Candidate) {
	a.mu.lock()
	for existing in a.locals {
		if existing.equal(candidate) {
			a.mu.unlock()
			return
		}
	}
	a.locals << candidate
	a.form_pairs()
	a.mu.unlock()

	a.log.debug('gathered local candidate ${candidate}')
	if callback := a.config.on_candidate {
		callback(candidate)
	}
}

// add_remote_candidate records a candidate signalled by the peer.
//
// This is the trickle ICE entry point: candidates arrive over time, and each
// one extends the check list rather than restarting it.
pub fn (mut a Agent) add_remote_candidate(candidate Candidate) ! {
	a.mu.lock()
	defer {
		a.mu.unlock()
	}
	if a.closed {
		return AgentError{
			reason: .closed
			detail: 'agent is closed'
		}
	}
	if candidate.needs_resolution() {
		// The candidate names a host rather than an address. Resolving is a
		// query with a timeout, so it happens on its own thread and the
		// candidate is added when - and only if - the name resolves.
		a.threads << spawn a.resolve_and_add(candidate)
		return
	}
	if a.remotes.len >= max_remote_candidates {
		return AgentError{
			reason: .wrong_state
			detail: 'more than ${max_remote_candidates} remote candidates'
		}
	}
	for existing in a.remotes {
		if existing.equal(candidate) {
			return
		}
	}
	a.remotes << candidate
	a.form_pairs()
	a.log.debug('added remote candidate ${candidate}')
	if a.has_relays() {
		// A relay drops traffic from a peer it has no permission for, so the
		// permission has to exist before the first check goes out.
		a.threads << spawn a.permit_on_relays(candidate.address)
	}
	return
}

// add_remote_candidate_string parses and adds a candidate from its SDP form.
pub fn (mut a Agent) add_remote_candidate_string(line string) ! {
	a.add_remote_candidate(parse_candidate(line)!)!
}

// form_pairs rebuilds the check list from the current candidate sets. The
// caller must hold the mutex.
//
// Existing pairs keep their state and their place, so a candidate arriving
// mid-session neither restarts checks that are already in flight nor discards
// one that has already succeeded. New pairs are appended: a pending check and
// the selected pair are indices into this list, so a pair may never change
// position. Priority decides which pair is probed next, in send_next_check.
fn (mut a Agent) form_pairs() {
	if a.remote_ufrag == '' || a.remote_pwd == '' {
		// Without the peer's credentials a check cannot be authenticated, so
		// there is nothing to schedule yet.
		return
	}

	for local in a.locals {
		for remote in a.remotes {
			if !pairable(local, remote) {
				continue
			}
			if a.find_pair(local.address, remote.address) >= 0 {
				continue
			}
			a.pairs << CandidatePair{
				local:  local
				remote: remote
				state:  .waiting
			}
		}
	}
	a.unfreeze_by_foundation()
}

// unfreeze_by_foundation moves one pair per foundation to waiting.
//
// RFC 8445 section 6.1.2.6 freezes redundant pairs so that a foundation is
// probed once rather than once per pair sharing it. Since checks are the only
// thing ICE puts on the wire, that is the difference between a handful of
// probes and a burst that looks like a scan.
fn (mut a Agent) unfreeze_by_foundation() {
	mut active := map[string]bool{}
	for pair in a.pairs {
		if pair.state == .waiting || pair.state == .in_progress || pair.state == .succeeded {
			active[pair.foundation()] = true
		}
	}
	for i in 0 .. a.pairs.len {
		if a.pairs[i].state != .frozen {
			continue
		}
		foundation := a.pairs[i].foundation()
		if foundation !in active {
			a.pairs[i].state = .waiting
			active[foundation] = true
		}
	}
}

// find_pair returns the index of the pair with the given addresses, or -1.
fn (a &Agent) find_pair(local netaddr.SocketAddr, remote netaddr.SocketAddr) int {
	for i, pair in a.pairs {
		if pair.local.address.equal(local) && pair.remote.address.equal(remote) {
			return i
		}
	}
	return -1
}

// release_port gives a leased port back to the pool, if there was one.
fn (mut a Agent) release_port(leased ?u16) {
	port := leased or { return }
	mut pool := a.config.port_pool or { return }
	pool.release(port)
}
