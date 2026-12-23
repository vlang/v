module mdns

import net
import sync
import time
import webrtc.internal.codec
import webrtc.netaddr
import webrtc.transport

// The responder half of RFC 8828: registering a name and answering the queries
// for it.
//
// resolve() learns a peer's address from its name. This is the other direction,
// so this end can signal a name instead of its addresses and still be reached:
// the name is answered only on the local segment, which is exactly the set of
// peers that could have used the address anyway.
//
// A name is registered with the addresses it stands for, and the responder
// answers A and AAAA queries for it with those addresses. It answers a query
// from the multicast group unless the querier asked for a unicast response, in
// which case the reply goes straight back to it - which is also what makes the
// responder testable without joining the group at all.

// record_ttl is how long an answer may be cached. RFC 6762 section 10 suggests
// 120 seconds for records that are not expected to change, which a registered
// name is not: it lives as long as the responder.
pub const record_ttl = u32(120)

// legacy_ttl caps the records in a legacy unicast reply. RFC 6762 section 6.7
// asks for at most ten seconds: the querier is a simple resolver without the
// cache coherency mechanisms that keep a longer TTL honest.
const legacy_ttl = u32(10)

// cache_flush_bit tells the querier that this record replaces anything it
// cached earlier for the name, rather than adding to it. A responder is the
// authority on its own name, so every answer it sends is a replacement.
const cache_flush_bit = u16(0x8000)

// type_any asks for every record type a name has.
const type_any = u16(255)

// multicast_dns_port is where the group listens.
pub const multicast_dns_port = 5353

// ResponderConfig configures a Responder.
pub struct ResponderConfig {
pub:
	// port is the UDP port to bind. Zero lets the kernel choose, which is what a
	// test wants; the real responder uses 5353.
	port u16 = multicast_dns_port
	// ttl is the time to live put on every answer.
	ttl u32 = record_ttl
}

// Responder answers multicast DNS queries for the names registered with it.
pub struct Responder {
pub:
	port u16
	ttl  u32
mut:
	conn &net.UdpConn = unsafe { nil }
	// names maps a lower-cased name, without its trailing dot, to the
	// addresses it stands for.
	names map[string][]netaddr.IpAddr
	mu    &sync.Mutex = sync.new_mutex()
	// send_mu serializes building and sending a reply against withdrawing a
	// name: an answer being built must not go out after the goodbye for the
	// same name.
	send_mu &sync.Mutex = sync.new_mutex()
	// closed is read by the answer thread and written by close, so it is
	// guarded rather than a plain bool.
	closed  bool
	started bool
	thread  ?thread
}

// Responder.new binds the socket the responder answers on.
//
// The bind is separate from start() so a caller learns about a port it cannot
// have before it registers anything.
pub fn Responder.new(config ResponderConfig) !&Responder {
	mut conn := transport.listen_multicast(config.port) or {
		return MdnsError{
			reason: .transport
			detail: 'binding the responder socket on port ${config.port}: ${err.msg()}'
		}
	}
	bound := transport.local_addr(conn) or {
		conn.close() or {}
		return MdnsError{
			reason: .transport
			detail: 'reading the bound responder address: ${err.msg()}'
		}
	}
	return &Responder{
		port: bound.port
		ttl:  config.ttl
		conn: conn
	}
}

// register adds addresses to a name. A name registered twice keeps both sets,
// so a caller can register one address per interface as it discovers them.
pub fn (mut r Responder) register(name string, addresses []netaddr.IpAddr) ! {
	if !is_local_name(name) {
		return MdnsError{
			reason: .not_local
			detail: '"${name}" is not a .local name'
		}
	}
	for address in addresses {
		if !address.is_valid() {
			return MdnsError{
				reason: .bad_name
				detail: 'invalid address for "${name}": ${address}'
			}
		}
	}
	key := name.trim_right('.').to_lower()
	r.mu.lock()
	if r.closed {
		r.mu.unlock()
		return MdnsError{
			reason: .closed
			detail: 'the responder is closed'
		}
	}
	mut existing := r.names[key] or { []netaddr.IpAddr{} }
	for address in addresses {
		mut known := false
		for current in existing {
			if current.equal(address) {
				known = true
				break
			}
		}
		// Registering one address per interface means the same address can
		// arrive twice; a duplicate would be repeated in every answer.
		if !known {
			existing << address
		}
	}
	r.names[key] = existing
	r.mu.unlock()
}

// unregister removes a name and announces that it is going away.
//
// The goodbye is the same zero time to live record close sends (RFC 6762
// section 10.1), so a peer that cached the name drops it now instead of
// keeping an address that is no longer ours. This is how a caller withdraws
// its names from a responder it does not own: closing the shared responder
// would take every other caller's names with it.
pub fn (mut r Responder) unregister(name string) {
	key := name.trim_right('.').to_lower()
	// The send lock is taken before the name is removed, so a reply that is
	// already being built either finishes first or finds the name gone: none
	// can go out after the goodbye.
	r.send_mu.lock()
	r.mu.lock()
	if r.closed {
		r.mu.unlock()
		r.send_mu.unlock()
		return
	}
	addresses := r.names[key] or {
		r.mu.unlock()
		r.send_mu.unlock()
		return
	}
	r.names.delete(key)
	// The same rule as close: a responder on an ephemeral port is a test
	// fixture, with nobody on the group to say goodbye to.
	mut packet := ?[]u8(none)
	if r.port == multicast_dns_port {
		packet = goodbye_packet(key, addresses)
	}
	r.mu.unlock()

	if goodbye := packet {
		if group := multicast_address() {
			mut conn := r.conn
			conn.write_to(group, goodbye) or {}
		}
	}
	r.send_mu.unlock()
}

// start answers queries in the background until close.
pub fn (mut r Responder) start() {
	r.mu.lock()
	if r.started || r.closed {
		r.mu.unlock()
		return
	}
	r.started = true
	// The handle is saved under the same lock that close() takes, so close
	// either sees it and waits, or runs before the thread exists at all.
	r.thread = spawn r.run()
	r.mu.unlock()
}

// run reads and answers until the socket is closed.
fn (mut r Responder) run() {
	group := multicast_address() or { return }
	for {
		r.mu.lock()
		closed := r.closed
		r.mu.unlock()
		if closed {
			return
		}

		mut conn := r.conn
		conn.set_read_timeout(200 * time.millisecond)
		mut buf := []u8{len: max_response}
		n, peer := conn.read(mut buf) or { continue }
		if n <= 0 {
			continue
		}
		r.send_mu.lock()
		answer, unicast := r.answer(buf[..n], peer)
		if answer.len == 0 {
			r.send_mu.unlock()
			continue
		}
		destination := if unicast { peer } else { group }
		conn.write_to(destination, answer) or {}
		r.send_mu.unlock()
	}
}

// multicast_address is the group and port a query or a multicast answer goes
// to. It is a helper because both run and close need it, and an unparseable
// literal is a programming error rather than a runtime condition.
fn multicast_address() ?net.Addr {
	group := netaddr.SocketAddr.parse(multicast_group_v4) or { return none }
	return transport.socket_addr_to_net(group) or { return none }
}

// answer builds the response to a query from peer, and reports whether it must
// be sent unicast. A query from a legacy port, or one whose answered question
// sets the unicast-response bit, is answered directly; everything else goes to
// the group (RFC 6762 section 6.7).
//
// A query whose receiving interface cannot be determined is not answered: the
// responder exists to keep addresses off other links, so it fails closed.
fn (r &Responder) answer(datagram []u8, peer net.Addr) ([]u8, bool) {
	mut reader := codec.Reader.new(datagram)
	id := reader.u16('transaction id') or { return []u8{}, false }
	flags := reader.u16('flags') or { return []u8{}, false }
	// Only a standard query is answered. A response looping back to us is not.
	if flags & 0x8000 != 0 || (flags >> 11) & 0xf != 0 {
		return []u8{}, false
	}
	questions := reader.u16('question count') or { return []u8{}, false }
	_ := reader.u16('answer count') or { return []u8{}, false }
	_ := reader.u16('authority count') or { return []u8{}, false }
	_ := reader.u16('additional count') or { return []u8{}, false }

	// Which interface the query came in on, so a reply never carries an
	// address from another network card. A privacy feature fails closed: when
	// the routing table cannot name the interface, the query is dropped rather
	// than answered with every registered address.
	peer_address := transport.socket_addr_from_net(peer) or { return []u8{}, false }
	mut receiving := InterfaceAddresses{
		local: transport.local_address_for(peer_address) or { return []u8{}, false }
	}
	mut echoed := []EchoedQuestion{}
	mut asked := []Question{}
	mut unicast := false
	for _ in 0 .. questions {
		name := read_name(mut reader) or { return []u8{}, false }
		qtype := reader.u16('question type') or { return []u8{}, false }
		qclass := reader.u16('question class') or { return []u8{}, false }
		echoed << EchoedQuestion{
			name:   name
			qtype:  qtype
			qclass: qclass
		}
		if qclass & ~unicast_response_bit != class_in {
			continue
		}
		key := name.trim_right('.').to_lower()
		r.mu.lock()
		addresses := r.names[key] or { []netaddr.IpAddr{} }
		r.mu.unlock()
		if addresses.len == 0 {
			continue
		}
		for address in addresses {
			if qtype != type_any && qtype != record_type_for(address.family) {
				continue
			}
			if !receiving.owns(address) {
				continue
			}
			mut known := false
			for question in asked {
				if question.name == name && question.address.equal(address) {
					known = true
					break
				}
			}
			if known {
				continue
			}
			// The unicast-response bit is honored only for a question this
			// responder actually answers: a stranger's question must not
			// decide how our reply is sent.
			if qclass & unicast_response_bit != 0 {
				unicast = true
			}
			asked << Question{
				name:    name
				address: address
			}
		}
	}
	if asked.len == 0 {
		return []u8{}, false
	}
	// A querier that is not on the multicast port cannot hear the group, so
	// its answer has to go straight back to it (RFC 6762 section 6.7).
	legacy := (peer.port() or { 0 }) != multicast_dns_port
	unicast = unicast || legacy
	response := r.build_response(id, echoed, asked, legacy, unicast) or {
		return []u8{}, false
	}
	return response, unicast
}

// build_response encodes the reply for a set of answered questions, or none
// when nothing fits in a datagram.
//
// It is separate from answer() because the size limit is a property of the
// encoder, not of a query: a test can hand it more records than a datagram can
// hold without a registered name having to be on the receiving interface.
fn (r &Responder) build_response(id u16, echoed []EchoedQuestion, asked []Question, legacy bool, unicast bool) ?[]u8 {
	// A legacy reply is a conventional DNS reply: it repeats the query's id
	// and question, and drops the multicast-only fields (RFC 6762 section
	// 6.7). The question is encoded before the header for the same reason the
	// records are: the count must be what was actually written.
	mut question_body := codec.Writer.new()
	mut question_count := 0
	if legacy {
		for question in echoed {
			encoded := encode_name(question.name) or { continue }
			question_body.bytes(encoded)
			question_body.u16(question.qtype)
			question_body.u16(question.qclass)
			question_count++
		}
	}

	// The records are encoded before the header so the count is what was
	// actually written, and the response stops at the size a datagram can hold
	// rather than trusting the number of registered addresses.
	mut body := codec.Writer.new()
	mut count := 0
	ttl := if legacy && r.ttl > legacy_ttl { legacy_ttl } else { r.ttl }
	for question in asked {
		encoded := encode_name(question.name) or { continue }
		record_size := encoded.len + 10 + question.address.octets.len
		if 12 + question_body.buf.len + body.buf.len + record_size > max_response {
			break
		}
		body.bytes(encoded)
		body.u16(record_type_for(question.address.family))
		body.u16(if legacy { class_in } else { class_in | cache_flush_bit })
		body.u32(ttl)
		body.u16(u16(question.address.octets.len))
		body.bytes(question.address.octets)
		count++
	}
	if count == 0 {
		return none
	}

	// RFC 6762 section 18.1: a multicast response carries a zero id, because
	// nothing matches on it; a unicast one echoes the query's id so it can be
	// matched like an ordinary DNS reply.
	mut w := codec.Writer.new()
	w.u16(if unicast { id } else { u16(0) })
	w.u16(0x8400) // a response, authoritative
	w.u16(u16(question_count))
	w.u16(u16(count))
	w.u16(0)
	w.u16(0)
	w.bytes(question_body.buf)
	w.bytes(body.buf)
	return w.buf
}

// EchoedQuestion is one question as it arrived, kept so a legacy reply can
// repeat it.
struct EchoedQuestion {
	name   string
	qtype  u16
	qclass u16
}

// Question is one record to put in a response.
struct Question {
	name    string
	address netaddr.IpAddr
}

// record_type_for maps an address family to the DNS record type that carries
// it.
fn record_type_for(family netaddr.Family) u16 {
	return match family {
		.ipv4 { type_a }
		.ipv6 { type_aaaa }
	}
}

// InterfaceAddresses checks which registered addresses belong to the interface
// a query arrived on and a peer on one link is never told about another
// link's addresses. Each packet gets a fresh lookup only if an address
// differs from the receiving address.
struct InterfaceAddresses {
	local netaddr.IpAddr
mut:
	loaded    bool
	addresses []netaddr.IpAddr
}

// owns reads the interface list at most once per query even if the lookup fails.
fn (mut i InterfaceAddresses) owns(address netaddr.IpAddr) bool {
	if address.equal(i.local) {
		return true
	}
	if !i.loaded {
		i.loaded = true
		i.addresses = addresses_on_interface_of(i.local)
	}
	return i.addresses.any(it.equal(address))
}

// addresses_on_interface_of returns the addresses on the interface that owns
// local, or an empty list if enumeration fails or no interface owns local.
fn addresses_on_interface_of(local netaddr.IpAddr) []netaddr.IpAddr {
	interfaces := net.interfaces() or { return [] }
	mut parsed := []netaddr.IpAddr{}
	for entry in interfaces {
		parsed.clear()
		mut has_local := false
		for candidate in entry.addrs {
			address := netaddr.IpAddr.parse(candidate) or { continue }
			if address.equal(local) {
				has_local = true
			}
			parsed << address
		}
		if has_local {
			return parsed
		}
	}
	return []
}

// close sends a goodbye for every registered name and stops answering.
//
// RFC 6762 section 10.1: a record that is going away is announced with a time
// to live of zero, so peers drop it now rather than after it expires.
pub fn (mut r Responder) close() {
	r.mu.lock()
	if r.closed {
		r.mu.unlock()
		return
	}
	r.closed = true
	handle := r.thread
	r.thread = none
	// A responder on an ephemeral port is a test fixture: there is nobody on
	// the group to say goodbye to.
	goodbyes := if r.port == multicast_dns_port { r.goodbye_packets() } else { [][]u8{} }
	r.mu.unlock()

	// The answering thread stops and is waited for before the goodbye goes
	// out. It may be in the middle of writing an answer, and an answer sent
	// after the goodbye would resurrect a name this end just withdrew.
	if thread := handle {
		thread.wait()
	}

	mut conn := r.conn
	if goodbyes.len > 0 {
		if group := multicast_address() {
			for packet in goodbyes {
				conn.write_to(group, packet) or {}
			}
		}
	}
	conn.close() or {}
}

// goodbye_packets builds one packet per registered name, with a zero time to
// live for each address. The caller holds the mutex.
fn (r &Responder) goodbye_packets() [][]u8 {
	mut packets := [][]u8{}
	for name, addresses in r.names {
		if packet := goodbye_packet(name, addresses) {
			packets << packet
		}
	}
	return packets
}

// goodbye_packet builds the zero time to live announcement for one name, or
// none when nothing can be encoded. The records are written before the header
// so the count is what was actually written.
fn goodbye_packet(name string, addresses []netaddr.IpAddr) ?[]u8 {
	mut body := codec.Writer.new()
	mut count := 0
	for address in addresses {
		encoded := encode_name(name) or { continue }
		body.bytes(encoded)
		body.u16(record_type_for(address.family))
		body.u16(class_in | cache_flush_bit)
		body.u32(0)
		body.u16(u16(address.octets.len))
		body.bytes(address.octets)
		count++
	}
	if count == 0 {
		return none
	}
	mut w := codec.Writer.new()
	w.u16(0)
	w.u16(0x8400)
	w.u16(0)
	w.u16(u16(count))
	w.u16(0)
	w.u16(0)
	w.bytes(body.buf)
	return w.buf
}
