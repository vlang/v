module mdns

import net
import time
import webrtc.internal.codec
import webrtc.netaddr
import webrtc.transport

// ask sends a query to the responder and returns whatever it answers, or none
// on a timeout. The responder is bound to an ephemeral port in these tests, so
// every answer is unicast and no multicast group is involved.
fn ask(responder &Responder, query []u8, timeout time.Duration) ?[]u8 {
	mut conn := net.listen_udp('127.0.0.1:0') or { return none }
	defer {
		conn.close() or {}
	}
	destination := transport.socket_addr_to_net(netaddr.SocketAddr.parse('127.0.0.1:${responder.port}') or {
		return none
	}) or { return none }

	conn.write_to(destination, query) or { return none }
	conn.set_read_timeout(timeout)
	mut buf := []u8{len: max_response}
	n, _ := conn.read(mut buf) or { return none }
	return buf[..n]
}

fn test_responder_answers_an_a_query() ! {
	mut responder := Responder.new(port: 0)!
	defer {
		responder.close()
	}
	responder.register('test-name.local', [netaddr.IpAddr.v4(127, 0, 0, 1)])!
	responder.start()

	answer := ask(responder, encode_query('test-name.local')!, 2 * time.second) or {
		return error('the responder did not answer')
	}
	address := answer_for(answer, 'test-name.local') or {
		return error('the answer carries no address')
	}
	assert address.str() == '127.0.0.1'
}

// The responder filters out addresses that belong to no local interface.
// Docker and CI hosts with IPv6 disabled may have no ::1 to advertise.
fn has_ipv6_loopback() bool {
	interfaces := net.interfaces() or { return false }
	loopback := netaddr.IpAddr.parse('::1') or { return false }
	for entry in interfaces {
		for candidate in entry.addrs {
			parsed := netaddr.IpAddr.parse(candidate) or { continue }
			if parsed.equal(loopback) {
				return true
			}
		}
	}
	return false
}

fn test_responder_answers_an_aaaa_query() ! {
	if !has_ipv6_loopback() {
		eprintln('skip: ::1 is not on any interface, IPv6 looks disabled')
		return
	}
	mut responder := Responder.new(port: 0)!
	defer {
		responder.close()
	}
	loopback_v6 := netaddr.IpAddr.parse('::1')!
	responder.register('test-name.local', [loopback_v6])!
	responder.start()

	answer := ask(responder, encode_query('test-name.local')!, 2 * time.second) or {
		return error('the responder did not answer')
	}
	address := answer_for(answer, 'test-name.local') or {
		return error('the answer carries no address')
	}
	assert address.str() == '::1'
}

fn test_responder_ignores_a_name_it_does_not_own() ! {
	mut responder := Responder.new(port: 0)!
	defer {
		responder.close()
	}
	responder.register('test-name.local', [netaddr.IpAddr.v4(127, 0, 0, 1)])!
	responder.start()

	if _ := ask(responder, encode_query('someone-else.local')!, 300 * time.millisecond) {
		assert false, 'a query for another name must not be answered'
	}
}

fn test_register_rejects_a_name_that_is_not_local() ! {
	mut responder := Responder.new(port: 0)!
	defer {
		responder.close()
	}
	mut rejected := false
	responder.register('example.com', [netaddr.IpAddr.v4(127, 0, 0, 1)]) or { rejected = true }
	assert rejected
}

fn test_register_rejects_an_invalid_address() ! {
	mut responder := Responder.new(port: 0)!
	defer {
		responder.close()
	}
	mut rejected := false
	responder.register('test-name.local', [netaddr.IpAddr{}]) or { rejected = true }
	assert rejected
}

fn test_malformed_queries_are_ignored() ! {
	mut responder := Responder.new(port: 0)!
	defer {
		responder.close()
	}
	responder.register('test-name.local', [netaddr.IpAddr.v4(127, 0, 0, 1)])!
	peer := net.new_ip(9999, [u8(127), 0, 0, 1])

	// Every truncation of a valid query, plus a few byte patterns that are not
	// a query at all: parsing network input must fail closed, never panic.
	valid := encode_query('test-name.local')!
	for length in 0 .. valid.len {
		answer, _ := responder.answer(valid[..length], peer)
		assert answer.len == 0
	}
	for garbage in [[u8(0xff), 0xff, 0xff], []u8{len: 12}, []u8{len: 1, init: 0x80}] {
		answer, _ := responder.answer(garbage, peer)
		assert answer.len == 0
	}
}

fn test_goodbye_records_have_a_zero_ttl() ! {
	mut responder := Responder.new(port: 0)!
	defer {
		responder.close()
	}
	responder.register('test-name.local', [netaddr.IpAddr.v4(127, 0, 0, 1)])!

	packets := responder.goodbye_packets()
	assert packets.len == 1

	mut reader := codec.Reader.new(packets[0])
	_ := reader.u16('transaction id')!
	_ := reader.u16('flags')!
	questions := reader.u16('question count')!
	answers := reader.u16('answer count')!
	_ := reader.u16('authority count')!
	_ := reader.u16('additional count')!
	assert questions == 0
	assert answers == 1

	name := read_name(mut reader) or { return error('the goodbye name does not decode') }
	assert name == 'test-name.local'
	record_type_value := reader.u16('record type')!
	assert record_type_value == type_a
	_ := reader.u16('record class')!
	ttl := reader.u32('time to live')!
	assert ttl == 0
	length := reader.u16('record length')!
	body := reader.bytes(int(length), 'record data')!
	assert body == [u8(127), 0, 0, 1]
}

// Ask is one question in a hand-built query.
struct Ask {
	name    string
	qtype   u16 = type_a
	unicast bool
}

fn build_query(asks []Ask) []u8 {
	mut w := codec.Writer.new()
	w.u16(0)
	w.u16(0)
	w.u16(u16(asks.len))
	w.u16(0)
	w.u16(0)
	w.u16(0)
	for ask in asks {
		w.bytes(encode_name(ask.name) or { continue })
		w.u16(ask.qtype)
		w.u16(if ask.unicast { class_in | unicast_response_bit } else { class_in })
	}
	return w.buf
}

// count_records parses a response and returns the answer count it announces
// and the number of records actually present.
fn count_records(packet []u8) !(u16, int) {
	mut reader := codec.Reader.new(packet)
	_ := reader.u16('transaction id')!
	_ := reader.u16('flags')!
	questions := reader.u16('question count')!
	announced := reader.u16('answer count')!
	_ := reader.u16('authority count')!
	_ := reader.u16('additional count')!
	// A legacy reply repeats the query's questions before the records.
	for _ in 0 .. questions {
		_ := read_name(mut reader) or { return error('an echoed question does not decode') }
		_ := reader.u16('question type')!
		_ := reader.u16('question class')!
	}
	mut seen := 0
	for _ in 0 .. int(announced) {
		_ := read_name(mut reader) or { return error('a record name does not decode') }
		_ := reader.u16('record type')!
		_ := reader.u16('record class')!
		_ := reader.u32('time to live')!
		length := reader.u16('record length')!
		_ := reader.bytes(int(length), 'record data')!
		seen++
	}
	return announced, seen
}

fn test_a_query_from_a_sender_without_a_known_interface_is_not_answered() ! {
	mut responder := Responder.new(port: 0)!
	defer {
		responder.close()
	}
	responder.register('mine.local', [netaddr.IpAddr.v4(127, 0, 0, 1)])!

	// The interface lookup is IPv4, so a sender it cannot route leaves the
	// receiving interface unknown. The query is dropped rather than answered
	// with every registered address: that fallback would disclose the other
	// interfaces' addresses, which the scoping exists to prevent.
	mut loopback_v6 := [16]u8{}
	loopback_v6[15] = 1
	v6_peer := net.new_ip6(9999, loopback_v6)
	answer, _ := responder.answer(build_query([Ask{ name: 'mine.local' }]), v6_peer)
	assert answer.len == 0
}

fn test_a_duplicate_address_is_answered_once() ! {
	mut responder := Responder.new(port: 0)!
	defer {
		responder.close()
	}
	address := netaddr.IpAddr.v4(127, 0, 0, 1)
	// One address per interface means the same address arrives twice.
	responder.register('dup.local', [address])!
	responder.register('dup.local', [address])!

	peer := net.new_ip(9999, [u8(127), 0, 0, 1])
	// The same question twice is one record, not two.
	answer, _ := responder.answer(build_query([Ask{ name: 'dup.local' }, Ask{ name: 'dup.local' }]), peer)
	assert answer.len > 0
	announced, seen := count_records(answer)!
	assert announced == 1
	assert seen == 1
}

fn test_a_crowded_name_is_capped_at_one_datagram() ! {
	mut responder := Responder.new(port: 0)!
	defer {
		responder.close()
	}
	mut asked := []Question{}
	for i in 0 .. 200 {
		asked << Question{
			name:    'many.local'
			address: netaddr.IpAddr.v4(10, 1, u8(i / 256), u8(i % 256))
		}
	}
	answer := responder.build_response(1, []EchoedQuestion{}, asked, false, true) or {
		return error('no response was built')
	}
	assert answer.len <= max_response
	announced, seen := count_records(answer)!
	assert announced == seen
	assert int(announced) < asked.len
}

fn test_unicast_is_decided_by_answered_questions_and_the_sender() ! {
	mut responder := Responder.new(port: 0)!
	defer {
		responder.close()
	}
	responder.register('mine.local', [netaddr.IpAddr.v4(127, 0, 0, 1)])!
	group_peer := net.new_ip(multicast_dns_port, [u8(127), 0, 0, 1])

	// The bit on a question we answer asks for a unicast reply.
	_, unicast := responder.answer(build_query([Ask{
		name:    'mine.local'
		unicast: true
	}]), group_peer)
	assert unicast

	// The same bit on a name we do not own must not change how the reply to
	// another question is sent.
	_, unicast2 := responder.answer(build_query([Ask{ name: 'mine.local' }, Ask{
		name:    'other.local'
		unicast: true
	}]), group_peer)
	assert !unicast2

	// A querier away from the multicast port cannot hear the group.
	legacy_peer := net.new_ip(9999, [u8(127), 0, 0, 1])
	_, unicast3 := responder.answer(build_query([Ask{ name: 'mine.local' }]), legacy_peer)
	assert unicast3
}

// Reply is the parsed parts of one response to a single-record query.
struct Reply {
	id        u16
	questions u16
	answers   u16
	q_name    string
	q_type    u16
	q_class   u16
	r_name    string
	r_type    u16
	r_class   u16
	ttl       u32
	rdata     []u8
}

fn parse_reply(packet []u8) !Reply {
	mut reader := codec.Reader.new(packet)
	id := reader.u16('transaction id')!
	_ := reader.u16('flags')!
	questions := reader.u16('question count')!
	answers := reader.u16('answer count')!
	_ := reader.u16('authority count')!
	_ := reader.u16('additional count')!
	mut q_name := ''
	mut q_type := u16(0)
	mut q_class := u16(0)
	if questions > 0 {
		q_name = read_name(mut reader) or { return error('the echoed question does not decode') }
		q_type = reader.u16('question type')!
		q_class = reader.u16('question class')!
	}
	r_name := read_name(mut reader) or { return error('the record name does not decode') }
	r_type := reader.u16('record type')!
	r_class := reader.u16('record class')!
	ttl := reader.u32('time to live')!
	length := reader.u16('record length')!
	rdata := reader.bytes(int(length), 'record data')!
	return Reply{
		id:        id
		questions: questions
		answers:   answers
		q_name:    q_name
		q_type:    q_type
		q_class:   q_class
		r_name:    r_name
		r_type:    r_type
		r_class:   r_class
		ttl:       ttl
		rdata:     rdata
	}
}

// legacy_reply asks a responder on an ephemeral port for name from an
// ephemeral querier port, which is what a one-shot resolver looks like, and
// parses the reply. RFC 6762 section 6.7 makes that reply a conventional DNS
// one rather than a multicast DNS one.
fn legacy_reply(name string, query []u8) !Reply {
	mut responder := Responder.new(port: 0)!
	defer {
		responder.close()
	}
	responder.register(name, [netaddr.IpAddr.v4(127, 0, 0, 1)])!
	peer := net.new_ip(9999, [u8(127), 0, 0, 1])
	answer, unicast := responder.answer(query, peer)
	assert unicast
	return parse_reply(answer)!
}

fn test_a_legacy_query_is_echoed_in_the_reply() ! {
	mut query := build_query([Ask{ name: 'legacy.local' }])
	query[0] = 0x12
	query[1] = 0x34
	reply := legacy_reply('legacy.local', query)!
	assert reply.id == 0x1234
	assert reply.questions == 1
	assert reply.q_name == 'legacy.local'
	assert reply.q_type == type_a
	assert reply.q_class == class_in
}

fn test_a_legacy_reply_does_not_set_the_cache_flush_bit() ! {
	reply := legacy_reply('legacy.local', build_query([Ask{ name: 'legacy.local' }]))!
	assert reply.r_class & cache_flush_bit == 0
}

fn test_a_legacy_reply_caps_the_ttl_at_ten_seconds() ! {
	reply := legacy_reply('legacy.local', build_query([Ask{ name: 'legacy.local' }]))!
	assert reply.ttl <= 10
}

fn test_a_unicast_reply_to_the_multicast_port_keeps_the_mdns_fields() ! {
	mut responder := Responder.new(port: 0)!
	defer {
		responder.close()
	}
	responder.register('mine.local', [netaddr.IpAddr.v4(127, 0, 0, 1)])!
	group_peer := net.new_ip(multicast_dns_port, [u8(127), 0, 0, 1])
	answer, unicast := responder.answer(build_query([Ask{
		name:    'mine.local'
		unicast: true
	}]), group_peer)
	assert unicast
	reply := parse_reply(answer)!
	// Only a legacy reply is conventional DNS; a QU question on the mDNS
	// port still gets an mDNS reply, with no question echoed and the normal
	// cache-flush bit and TTL.
	assert reply.questions == 0
	assert reply.r_class & cache_flush_bit != 0
	assert reply.ttl == record_ttl
}

fn test_register_after_close_is_rejected() ! {
	mut responder := Responder.new(port: 0)!
	responder.close()
	mut rejected := false
	responder.register('test-name.local', [netaddr.IpAddr.v4(127, 0, 0, 1)]) or { rejected = true }
	assert rejected
}

fn test_goodbye_records_match_the_announced_count() ! {
	mut responder := Responder.new(port: 0)!
	defer {
		responder.close()
	}
	responder.register('test-name.local', [netaddr.IpAddr.v4(127, 0, 0, 1)])!
	// register only checks the .local suffix, so this name gets in even though
	// its empty label cannot be encoded - the skip the announced count has to
	// survive.
	responder.register('bad..local', [netaddr.IpAddr.v4(127, 0, 0, 2)])!

	packets := responder.goodbye_packets()
	assert packets.len == 1
	announced, seen := count_records(packets[0])!
	assert announced == seen
}
