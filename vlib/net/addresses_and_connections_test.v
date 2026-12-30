import net
import time
import io

fn wrap_error_is_ok(c int) bool {
	net.wrap_error(c) or { return false }
	return true
}

fn test_wrap_error_accepts_zero() {
	assert wrap_error_is_ok(0)
}

fn test_wrap_error_reports_the_socket_error() {
	// 1 is not a WSA code, and on the POSIX side the code is rendered directly,
	// so both platforms produce the same message.
	net.wrap_error(1) or {
		assert err.msg() == 'net: socket error: 1'
		assert err.code() == 1
		return
	}
	assert false, 'wrap_error(1) should have failed'
}

fn test_wrap_error_renders_a_known_windows_socket_code() {
	$if windows {
		net.wrap_error(10057) or {
			assert err.msg() == 'net: socket error: wsaenotconn'
			assert err.code() == 10057
			return
		}
		assert false, 'wrap_error(10057) should have failed'
	} $else {
		net.wrap_error(10057) or {
			assert err.msg() == 'net: socket error: 10057'
			assert err.code() == 10057
			return
		}
		assert false, 'wrap_error(10057) should have failed'
	}
}

fn test_socket_error_message_passes_non_negative_codes_through() {
	assert net.socket_error_message(0, 'ignored')! == 0
	assert net.socket_error_message(7, 'ignored')! == 7
}

fn test_socket_error_message_appends_the_caller_context() {
	// The code is negative, so the underlying socket error is fetched and the
	// caller's context is appended to whatever message it produced.
	net.socket_error_message(-1, 'peer_addr_from_socket_handle failed') or {
		assert err.msg().starts_with('net: socket error:')
		assert err.msg().ends_with('; peer_addr_from_socket_handle failed')
		return
	}
	assert false, 'socket_error_message(-1) should have failed'
}

fn test_addr_from_socket_handle_reports_the_getsockname_error() {
	s := net.tcp_socket_from_handle_raw(-1)
	net.addr_from_socket_handle(s.handle) or {
		assert err.msg().starts_with('net: socket error:')
		assert err.msg().ends_with('; addr_from_socket_handle failed')
		return
	}
	assert false, 'addr_from_socket_handle() on an invalid socket should have failed'
}

fn test_socket_address_reports_the_getsockname_error() {
	s := net.tcp_socket_from_handle_raw(-1)
	s.address() or {
		assert err.msg().ends_with('; addr_from_socket_handle failed')
		return
	}
	assert false, 'Socket.address() on an invalid socket should have failed'
}

$if windows {
	fn test_wsa_error_casts_known_windows_socket_codes() {
		assert net.wsa_error(10057) == .wsaenotconn
		assert net.wsa_error(10035) == .wsaewouldblock
		assert int(net.wsa_error(10057)) == 10057
		// An unknown code round-trips as the number it was given.
		assert net.wsa_error(1).str() == '1'
	}
}

// A failed dial exposes a stable net error code so callers can distinguish a
// refused connection from a timeout without parsing platform-specific messages.
// The native socket error remains available in the diagnostic text.

// free_port returns a port on 127.0.0.1, that nothing is listening on, so that
// dialing it fails fast and deterministically (ECONNREFUSED: 111 on Linux, 61
// on macOS, WSAECONNREFUSED 10061 on Windows).
fn free_port() !int {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := l.addr()!.port()!
	l.close()!
	return port
}

fn test_dial_tcp_failure_preserves_the_error_code() {
	port := free_port()!
	mut conn := net.dial_tcp('127.0.0.1:${port}') or {
		assert err.code() == net.err_connection_refused.code(), 'dial_tcp should classify a refused connection, got: ${err}'
		assert err.msg().contains('dial_tcp failed for address'), 'unexpected message: ${err}'
		assert err.msg().contains('socket code:'), 'missing native socket error: ${err}'
		return
	}
	conn.close() or {}
	assert false, 'dialing a port, that nothing listens on, should have failed'
}

fn test_dial_tcp_with_bind_failure_preserves_the_error_code() {
	port := free_port()!
	mut conn := net.dial_tcp_with_bind('127.0.0.1:${port}', '0.0.0.0:0') or {
		assert err.code() == net.err_connection_refused.code(), 'dial_tcp_with_bind should classify a refused connection, got: ${err}'
		assert err.msg().contains('dial_tcp_with_bind failed for address'), 'unexpected message: ${err}'
		assert err.msg().contains('socket code:'), 'missing native socket error: ${err}'
		return
	}
	conn.close() or {}
	assert false, 'dialing a port, that nothing listens on, should have failed'
}

fn test_validate() {
	assert net.validate_port(0)! == 0
	assert net.validate_port(1)! == 1
	assert net.validate_port(0xFFFF)! == 0xFFFF
	if _ := net.validate_port(0xFFFF + 1) {
		assert false
	} else {
		assert true
	}
	if x := net.validate_port(-2) {
		dump(x)
		assert false
	} else {
		assert true
	}
}

fn test_resolve() {
	x := net.resolve_addrs_fuzzy('[::1]:10093', .udp)!
	assert x.len > 0
	assert x[0].str() == '[::1]:10093'
	assert x[0].port()! == 10093
}

fn test_resolve_port_without_brackets() {
	x := net.resolve_addrs_fuzzy('::1:48872', .udp)!
	assert x.len > 0
	assert x[0].port()! == 48872
}

fn test_resolve_invalid_host_reports_getaddrinfo_error() {
	if _ := net.resolve_addrs_fuzzy('definitely-not-a-real-hostname-for-v-tests.invalid:12345',
		.tcp)
	{
		assert false
	} else {
		msg := err.msg()
		$if windows {
			assert msg.len > 0
		} $else {
			assert msg.starts_with('net: getaddrinfo failed:')
			assert !msg.contains('socket error')
		}
	}
}

const deadline_fallback_timeout = $if windows { 20 * time.millisecond } $else { 8 * time.millisecond }
const deadline_delay_margin = deadline_fallback_timeout

fn tcp_write_after_deadline_delay(addr string, read_ready chan bool) ! {
	time.sleep(deadline_fallback_timeout + deadline_delay_margin)
	mut client := net.dial_tcp(addr)!
	defer {
		client.close() or {}
	}
	select {
		_ := <-read_ready {
		}
		2 * time.second {
			return error('TCP reader did not become ready')
		}
	}
	time.sleep(deadline_fallback_timeout + deadline_delay_margin)
	client.write_string('future')!
}

fn test_far_future_tcp_deadlines_allow_delayed_readiness() ! {
	deadline := time.parse_iso8601('9999-12-31T23:59:59Z')!
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer {
		listener.close() or {}
	}
	listener.set_accept_timeout(deadline_fallback_timeout)
	listener.set_accept_deadline(deadline)
	read_ready := chan bool{cap: 1}
	writer := spawn tcp_write_after_deadline_delay(listener.addr()!.str(), read_ready)
	mut server := listener.accept()!
	defer {
		server.close() or {}
	}
	server.set_read_timeout(deadline_fallback_timeout)
	server.set_read_deadline(deadline)
	mut buf := [16]u8{}
	read_ready <- true
	read := server.read(mut buf)!
	writer.wait()!
	assert buf[..read].bytestr() == 'future'
	assert listener.accept_deadline()! == deadline
	assert server.read_deadline()! == deadline
}

fn udp_write_after_deadline_delay(addr string, payload string, delay time.Duration) ! {
	time.sleep(delay)
	mut sender := net.dial_udp(addr)!
	defer {
		sender.close() or {}
	}
	sender.write_string(payload)!
}

struct UdpDeadlineResult {
	payload  string
	deadline time.Time
}

fn read_udp_after_timeout(use_default_timeout bool, deadline time.Time, payload string) !UdpDeadlineResult {
	mut listener := net.listen_udp('127.0.0.1:0')!
	defer {
		listener.close() or {}
	}
	if !use_default_timeout {
		listener.set_read_timeout(deadline_fallback_timeout)
	}
	listener.set_read_deadline(deadline)
	mut buf := []u8{len: payload.len}
	// Deliver the packet after the configured timeout would have expired.
	delay := listener.read_timeout() + deadline_delay_margin
	writer := spawn udp_write_after_deadline_delay(listener.sock.address()!.str(), payload, delay)
	read, _ := listener.read(mut buf)!
	writer.wait()!
	return UdpDeadlineResult{
		payload:  buf[..read].bytestr()
		deadline: listener.read_deadline()!
	}
}

fn test_far_future_udp_deadlines_allow_delayed_readiness() ! {
	deadline := time.parse_iso8601('9999-12-31T23:59:59Z')!
	payload := 'future udp packet'
	mut readers := []thread !UdpDeadlineResult{cap: 2}
	for use_default_timeout in [true, false]! {
		readers << spawn read_udp_after_timeout(use_default_timeout, deadline, payload)
	}
	results := readers.wait()!
	for result in results {
		assert result.payload == payload
		assert result.deadline == deadline
	}
}

// One thread reading a TcpConn while another one writes to it must not be a data race
// (read_ptr/read used to take the connection by value, copying it while write_ptr updated it).
// Run with `v -race test` to check for it.

const msg_count = 200

// Pace both writers in small bursts to keep reads and writes interleaved.
const writes_per_burst = 16

fn drain_conn(mut c net.TcpConn) {
	mut buf := [256]u8{}
	for {
		c.read_ptr(&buf[0], buf.len) or { break }
	}
}

fn serve_slowly(mut l net.TcpListener) {
	mut c := l.accept() or { return }
	drainer := spawn drain_conn(mut c)
	for i in 0 .. msg_count {
		c.write_string('x') or { break }
		if (i + 1) % writes_per_burst == 0 && i + 1 < msg_count {
			time.sleep(time.millisecond)
		}
	}
	// the client closes its side when it is done, which ends the drainer
	drainer.wait()
	c.close() or {}
}

fn read_all(mut c net.TcpConn) int {
	mut got := 0
	mut buf := [1]u8{}
	for got < msg_count {
		n := c.read(mut buf) or { break }
		got += n
	}
	return got
}

fn test_read_while_writing_from_another_thread() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	addr := l.addr()!
	server := spawn serve_slowly(mut l)
	mut c := net.dial_tcp(addr.str())!
	c.set_read_timeout(10 * time.second)
	reader := spawn read_all(mut c)
	for i in 0 .. msg_count {
		c.write_string('y')!
		if (i + 1) % writes_per_burst == 0 && i + 1 < msg_count {
			time.sleep(time.millisecond)
		}
	}
	got := reader.wait()
	assert got == msg_count
	c.close() or {}
	l.close() or {}
	server.wait()
}

// last_write_sent must reflect the bytes the most recent write managed to send,
// both on success and (crucially) when the write fails, so a caller can tell a
// zero-byte failure from a partial write. See vlang/v#27459.

fn drain_one_conn(mut l net.TcpListener) {
	mut c := l.accept() or { return }
	drain_conn(mut c)
	c.close() or {}
}

// TcpConn.write only reads the bytes, and both literals outlive the call.
fn write_payload(s string) []u8 {
	return unsafe { s.str.vbytes(s.len) }
}

fn test_last_write_sent_on_success() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	addr := l.addr()!
	th := spawn drain_one_conn(mut l)
	mut c := net.dial_tcp(addr.str())!
	payload := write_payload('hello world')
	n := c.write(payload)!
	assert n == payload.len
	assert c.last_write_sent == payload.len
	c.close() or {}
	l.close() or {}
	th.wait()
}

fn test_last_write_sent_is_zero_on_failed_write_to_closed_conn() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	addr := l.addr()!
	th := spawn drain_one_conn(mut l)
	mut c := net.dial_tcp(addr.str())!
	// Close our side, then attempt a write: it must fail and report zero bytes
	// sent, so a retry layer can treat it as safe to replay.
	c.close() or {}
	th.wait()
	c.write(write_payload('data')) or {
		assert c.last_write_sent == 0, 'a failed write before any byte left must report 0'
		l.close() or {}
		return
	}
	l.close() or {}
	assert false, 'write to a closed connection unexpectedly succeeded'
}

const self_dial_clients = 20
const self_dial_timeout = 5 * time.second

fn start_self_dial_client(address string, id u8, dial_errors chan string, close_clients chan bool) ! {
	mut conn := net.dial_tcp(address) or {
		dial_errors <- err.msg()
		return
	}
	defer { conn.close() or {} }
	dial_errors <- ''
	conn.set_write_timeout(self_dial_timeout)
	conn.write_ptr(&id, 1)!
	_ = <-close_clients or { false }
}

fn test_tcp_self_dialing() {
	// Keep a slot in the backlog for each client while the dials are reported.
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0', backlog: self_dial_clients)!
	defer { listener.close() or {} }
	listener.set_accept_timeout(self_dial_timeout)
	address := listener.addr()!.str()
	dial_errors := chan string{cap: self_dial_clients}
	close_clients := chan bool{}
	defer {
		if !close_clients.closed {
			close_clients.close()
		}
	}

	mut clients := []thread !{cap: self_dial_clients}
	for id in 0 .. self_dial_clients {
		clients << spawn start_self_dial_client(address, u8(id), dial_errors, close_clients)
	}

	mut failures := []string{}
	for _ in 0 .. self_dial_clients {
		select {
			message := <-dial_errors {
				if message != '' {
					failures << message
				}
			}
			self_dial_timeout {
				assert false, 'a TCP client did not report its dial result'
				return
			}
		}
	}
	assert failures.len < 2, 'too many failed TCP dials: ${failures}'

	mut peers := []&net.TcpConn{cap: self_dial_clients}
	defer {
		for mut peer in peers {
			peer.close() or {}
		}
	}
	for _ in 0 .. self_dial_clients - failures.len {
		peers << listener.accept()!
	}
	// Release the clients only after all successful connections are accepted.
	close_clients.close()
	for client in clients {
		client.wait()!
	}

	mut seen := [self_dial_clients]bool{}
	mut data := [1]u8{}
	for mut peer in peers {
		peer.set_read_timeout(self_dial_timeout)
		io.read_exact(mut peer, mut data)!
		assert data[0] < self_dial_clients
		assert !seen[data[0]]
		seen[data[0]] = true
		peer.read(mut data) or {
			assert err is io.Eof
			continue
		}
		assert false, 'expected the client to close after sending its byte'
	}
}

fn test_lookup_host_localhost() {
	addrs := net.lookup_host('localhost')!
	assert addrs.len > 0, 'localhost must resolve without network access'
	for a in addrs {
		// literals must be idempotent: no ports or brackets may leak in
		assert net.lookup_host(a)! == [a], 'literal `${a}` must re-resolve to itself'
	}
}

fn test_lookup_host_numeric_passthrough() {
	assert net.lookup_host('127.0.0.1')! == ['127.0.0.1']
	ipv6_loopback := ['::1']
	assert net.lookup_host('::1')! == ipv6_loopback
	assert net.lookup_host('[::1]')! == ipv6_loopback
	assert net.lookup_host('2001:db8::1')! == ['2001:db8::1']
	assert net.lookup_host('::')! == ['::']
	assert net.resolve_ip('127.0.0.1')! == '127.0.0.1'
}

fn test_lookup_host_empty_errors() {
	net.lookup_host('') or {
		assert err.msg() == 'net.lookup_host: empty host name'
		return
	}
	assert false, 'empty host name must error'
}

fn test_lookup_host_unknown_name_errors() {
	net.lookup_host('invalid.invalid') or {
		return
	}
	assert false, 'unresolvable name must error'
}

fn test_lookup_host_rejects_ports_and_malformed_brackets() {
	for name in ['127.0.0.1:80', '[::1]:80', '[::1]suffix', '[localhost]', '[::1', '::1]', '[[::1]]',
		'localhost\x00.invalid']! {
		assert_lookup_host_rejected(name)
	}
}

fn assert_lookup_host_rejected(name string) {
	net.lookup_host(name) or { return }
	assert false, 'host name `${name}` must be rejected'
}

fn test_lookup_addr_rejects_empty() {
	if _ := net.lookup_addr('') {
		assert false, 'expected error for empty address'
	} else {
		assert err.msg().contains('empty address')
	}
}

fn test_lookup_addr_rejects_nul() {
	if _ := net.lookup_addr('127.0.0\x001') {
		assert false, 'expected error for NUL byte'
	} else {
		assert err.msg().contains('NUL byte')
	}
}

fn test_lookup_addr_rejects_hostname() {
	// Host names must be rejected without touching DNS.
	if _ := net.lookup_addr('example.com') {
		assert false, 'expected error for host name'
	} else {
		assert err.msg().contains('invalid IP address')
	}
}

fn test_lookup_addr_rejects_garbage() {
	if _ := net.lookup_addr('999.1.1.1') {
		assert false, 'expected error for invalid IPv4'
	} else {
		assert err.msg().contains('invalid IP address')
	}
	if _ := net.lookup_addr(':::') {
		assert false, 'expected error for invalid IPv6'
	} else {
		assert err.msg().contains('invalid IP address')
	}
}

fn test_cidr_rfc_vectors() {
	n := net.parse_cidr('192.168.1.0/24')!
	assert n.network() == '192.168.1.0'
	assert n.broadcast() == '192.168.1.255'
	assert n.size() == 256
	assert n.contains('192.168.1.77')
	assert n.contains('192.168.1.0')
	assert n.contains('192.168.1.255')
	assert !n.contains('192.168.2.1')
	assert !n.contains('10.0.0.1')
	assert !n.contains('not-an-ip'), 'malformed input is not contained'
	ten := net.parse_cidr('10.0.0.0/8')!
	assert ten.contains('10.244.3.9')
	assert !ten.contains('11.0.0.0')
	assert ten.size() == 16777216
}

fn test_cidr_edges() {
	host := net.parse_cidr('192.168.1.77/32')!
	assert host.size() == 1
	assert host.contains('192.168.1.77')
	assert !host.contains('192.168.1.78')
	assert host.network() == '192.168.1.77'
	all := net.parse_cidr('0.0.0.0/0')!
	assert all.size() == 4294967296
	assert all.contains('1.2.3.4')
	assert all.contains('255.255.255.255')
	pair := net.parse_cidr('192.168.1.0/31')!
	assert pair.size() == 2
	assert net.format_ip(net.parse_ip('1.2.3.4')!) == '1.2.3.4'
}

fn test_cidr_malformed() {
	inputs := ['192.168.1.0', '192.168.1.0/33', '192.168.1.0/abc', '999.1.1.0/24', '1.2.3/24',
		'01.2.3.4/24', '4294967296.1.1.0/24', '18446744073709551616.1.1.0/24', '192.168.1.0/4294967296',
		'192.168.1.0/999999999999999999999999999', '192.168.1.0/-1', '192.168.1.0/24/1', '192.168.1.0/',
		'1..2.3/8']!
	for input in inputs {
		if _ := net.parse_cidr(input) {
			assert false, 'must reject ${input}'
		} else {
			assert err.msg().starts_with('net: ')
		}
	}
}

fn test_cidr_masks_host_address_and_rejects_oversized_query() {
	n := net.parse_cidr('192.168.1.77/24')!
	assert n.ip == net.parse_ip('192.168.1.77')!
	assert n.network() == '192.168.1.0'
	assert n.broadcast() == '192.168.1.255'
	assert !n.contains('4294967488.168.1.77')
	assert net.parse_cidr('0.0.0.0/00032')!.prefix == 32
}

fn test_protocol_enum() {
	assert int(net.Protocol.icmp) == 1
	assert int(net.Protocol.tcp) == 6
	assert int(net.Protocol.udp) == 17
	assert int(net.Protocol.icmpv6) == 58
	assert int(net.Protocol.raw) == 255
}

fn test_socket_type_raw() {
	assert int(net.SocketType.raw) > 0
}

fn test_raw_socket_config_defaults() {
	config := net.RawSocketConfig{}
	assert config.family == .ip
	assert config.protocol == .icmp
}

fn test_raw_socket_config_custom() {
	config := net.RawSocketConfig{
		family:   .ip6
		protocol: .icmpv6
	}
	assert config.family == .ip6
	assert config.protocol == .icmpv6
}

fn test_raw_socket_creation_requires_privileges() {
	mut sock := net.new_raw_socket(family: .ip, protocol: .icmp) or {
		assert err.msg().len > 0
		return
	}
	sock.close() or {}
}

fn test_raw_socket_protocols() {
	protocols := [
		net.Protocol.icmp,
		net.Protocol.icmpv6,
		net.Protocol.raw,
	]!

	for proto in protocols {
		config := net.RawSocketConfig{
			family:   if proto == .icmpv6 { net.AddrFamily.ip6 } else { net.AddrFamily.ip }
			protocol: proto
		}
		assert config.protocol == proto
	}
}

fn test_dial_tcp_with_deadline() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	address := listener.addr()!.str()
	if _ := net.dial_tcp_with_deadline(address, time.now().add(-time.second)) {
		assert false, 'an expired deadline should prevent a connection'
	} else {
		assert err.code() == net.err_connect_timed_out.code()
	}
	mut client := net.dial_tcp_with_deadline(address, time.now().add(time.second))!
	defer { client.close() or {} }
	mut server := listener.accept()!
	defer { server.close() or {} }
	client.write_string('ok')!
	mut buf := []u8{len: 2}
	assert server.read(mut buf)! == 2
	assert buf.bytestr() == 'ok'
}
