module socks

import net

const ipv4_success_reply = [u8(5), u8(0), u8(0), addr_type_ipv4, u8(127), u8(0), u8(0), u8(1),
	u8(0x1f), u8(0x90)]

// Socks5TestConnection scripts the proxy's reply stream. Reads return at most
// `chunk` bytes, like a socket that delivers the reply in small pieces.
struct Socks5TestConnection {
mut:
	writes    [][]u8
	reads     []u8
	chunk     int = 1
	closed    bool
	fail_read bool
}

fn (c &Socks5TestConnection) addr() !net.Addr { return error('unused test address') }

fn (c &Socks5TestConnection) peer_addr() !net.Addr { return error('unused test address') }

fn (mut c Socks5TestConnection) read(mut buf []u8) !int {
	if c.fail_read { return error('read failed') }
	if c.reads.len == 0 {
		return 0
	}
	mut n := buf.len
	if c.chunk > 0 && n > c.chunk {
		n = c.chunk
	}
	if n > c.reads.len {
		n = c.reads.len
	}
	for i in 0 .. n {
		buf[i] = c.reads[i]
	}
	c.reads = c.reads[n..]
	return n
}

fn new_test_connection(connect_reply []u8) &Socks5TestConnection {
	mut reads := [socks_version5, no_auth]
	reads << connect_reply
	return &Socks5TestConnection{
		reads: reads
	}
}

fn (mut c Socks5TestConnection) write(data []u8) !int {
	c.writes << data.clone()
	return data.len
}

fn (mut c Socks5TestConnection) close() ! { c.closed = true }

fn test_socks5_handshake_rejects_ipv6_and_closes_connection() {
	for host in ['::1:80', '[::1]:80', '2001:db8::dead:BEEF:80', '[fe80::1%en0]:80'] {
		mut conn := new_test_connection(ipv4_success_reply)
		if _ := handshake(mut conn, host, '', '') {
			assert false, 'IPv6 destinations must be rejected'
		} else {
			assert err.msg() == 'IPv6 SOCKS5 destinations are not supported'
		}
		assert conn.closed, 'a failed IPv6 handshake must close the proxy connection'
		assert conn.writes == [[socks_version5, u8(1), no_auth]], 'only the greeting may be written'
	}
}

fn test_socks5_handshake_hexadecimal_domains_remain_domains() ! {
	for domain in ['cafe', 'abc', 'deadbeef'] {
		mut conn := new_test_connection(ipv4_success_reply)
		_ := handshake(mut conn, '${domain}:80', '', '')!
		mut request := [socks_version5, u8(1), u8(0), addr_type_fqdn, u8(domain.len)]
		request << domain.bytes()
		request << [u8(0), u8(80)]
		assert conn.writes.len == 2
		assert conn.writes[1] == request
		assert !conn.closed
	}
}

fn test_parse_ipv4() {
	assert parse_ipv4('255.255.255.255')! == [u8(255), 255, 255, 255]
	assert parse_ipv4('127.0.0.1')! == [u8(127), 0, 0, 1]
	parse_ipv4('1.2..2') or { assert err.msg() == 'Ip address not valid' }
	parse_ipv4('1.2.3') or { assert err.msg() == 'Ip address not valid' }
	parse_ipv4('256.1.1.1') or { assert err.msg() == 'Ip address not valid' }
}

fn test_socks5_handshake_rejects_invalid_ports() {
	for host in ['example.com:abc', 'example.com:0', 'example.com:65536', 'example.com:70000',
		'example.com:'] {
		mut conn := new_test_connection(ipv4_success_reply)
		if _ := handshake(mut conn, host, '', '') {
			assert false, 'invalid port must be rejected: ${host}'
		}
		assert conn.closed, 'a failed handshake must close the proxy connection: ${host}'
	}
}

fn test_socks5_handshake_port_bounds() ! {
	for host, want in {
		'example.com':       u16(80)
		'example.com:1':     u16(1)
		'example.com:65535': u16(65535)
	} {
		mut conn := new_test_connection(ipv4_success_reply)
		_ := handshake(mut conn, host, '', '')!
		request := conn.writes[1]
		port := u16(request[request.len - 2]) << 8 | u16(request[request.len - 1])
		assert port == want, '${host} -> ${port}'
	}
}

fn test_socks5_handshake_numeric_domains_are_not_ipv4() ! {
	for domain in ['1234', '1.2.3', '1.2.3.4.5'] {
		mut conn := new_test_connection(ipv4_success_reply)
		_ := handshake(mut conn, '${domain}:80', '', '')!
		request := conn.writes[1]
		assert request[3] == addr_type_fqdn, domain
		assert request.len == 3 + 1 + 1 + domain.len + 2, domain
	}
}

fn test_socks5_handshake_ipv4_is_four_octets() ! {
	mut conn := new_test_connection(ipv4_success_reply)
	_ := handshake(mut conn, '127.0.0.1:8080', '', '')!
	assert conn.writes[1] == [socks_version5, u8(1), u8(0), addr_type_ipv4, u8(127), u8(0), u8(0),
		u8(1), u8(0x1f), u8(0x90)]
}

fn test_socks5_handshake_rejects_invalid_ipv4() {
	mut conn := new_test_connection(ipv4_success_reply)
	if _ := handshake(mut conn, '999.1.1.1:80', '', '') {
		assert false, 'out-of-range octet must be rejected'
	}
	assert conn.closed
}

// The CONNECT reply has its own length (4 header bytes + ATYP address + 2 port
// bytes), which is unrelated to the request length. A short read must not
// leave reply bytes behind in the tunnel.
fn test_socks5_handshake_consumes_the_whole_connect_reply() ! {
	replies := [
		ipv4_success_reply,
		[u8(5), u8(0), u8(0), addr_type_fqdn, u8(5), `p`, `r`, `o`, `x`, `y`, u8(0x1f), u8(0x90)],
		[u8(5), u8(0), u8(0), addr_type_ipv6, u8(0), u8(0), u8(0), u8(0), u8(0), u8(0), u8(0),
			u8(0), u8(0), u8(0), u8(0), u8(0), u8(0), u8(0), u8(0), u8(1), u8(0x1f), u8(0x90)],
	]
	for connect_reply in replies {
		mut conn := new_test_connection(connect_reply)
		_ := handshake(mut conn, 'a:80', '', '')!
		assert conn.reads.len == 0, 'the handshake must consume exactly one reply, not ${conn.reads.len} extra bytes'
	}
}

fn test_socks5_handshake_user_password_auth() ! {
	mut conn := &Socks5TestConnection{
		reads: [socks_version5, auth_user_password, u8(1), u8(0), socks_version5, u8(0), u8(0),
			addr_type_ipv4, u8(127), u8(0), u8(0), u8(1), u8(0x1f), u8(0x90)]
	}
	_ := handshake(mut conn, '127.0.0.1:8080', 'user', 'pass')!
	assert conn.reads.len == 0
	assert conn.writes[0] == [socks_version5, u8(1), auth_user_password]
	assert conn.writes[1] == [u8(1), u8(4), `u`, `s`, `e`, `r`, u8(4), `p`, `a`, `s`, `s`]
}

fn test_socks5_handshake_reports_a_denied_connect() {
	mut conn := new_test_connection([u8(5), u8(5), u8(0), addr_type_ipv4, u8(0), u8(0), u8(0),
		u8(0), u8(0), u8(0)])
	if _ := handshake(mut conn, 'a:80', '', '') {
		assert false, 'a denied CONNECT must fail'
	} else {
		assert err.msg() == 'connection refused'
	}
	assert conn.closed
}

fn test_socks5_handshake_rejects_a_truncated_reply() {
	mut conn := new_test_connection([u8(5), u8(0), u8(0), addr_type_ipv4, u8(127), u8(0)])
	if _ := handshake(mut conn, 'a:80', '', '') {
		assert false, 'a truncated reply must fail'
	} else {
		assert err.msg() == 'unexpected EOF from SOCKS5 proxy'
	}
	assert conn.closed
}

fn test_socks5_handshake_rejects_an_unknown_reply_address_type() {
	mut conn := new_test_connection([u8(5), u8(0), u8(0), u8(9), u8(0), u8(0), u8(0), u8(0), u8(0),
		u8(0)])
	if _ := handshake(mut conn, 'a:80', '', '') {
		assert false, 'an unknown ATYP must fail'
	} else {
		assert err.msg() == 'unsupported address type 9 in SOCKS5 reply'
	}
	assert conn.closed
}

fn test_socks5_credential_lengths() ! {
	for pair in [['a'.repeat(256), 'p'], ['u', 'é'.repeat(128)]] {
		mut conn := new_test_connection(ipv4_success_reply)
		if _ := handshake(mut conn, 'example.com:80', pair[0], pair[1]) {
			assert false
		}
		assert conn.closed
		assert conn.writes.len == 0
	}
	mut conn := &Socks5TestConnection{ reads: [socks_version5, auth_user_password, u8(1), 0] }
	conn.reads << ipv4_success_reply
	handshake(mut conn, 'example.com:80', 'u'.repeat(255), 'p'.repeat(255))!
	assert conn.writes[1].len == 513
	assert conn.writes[1][1] == 255 && conn.writes[1][257] == 255
}

fn test_socks5_closes_failed_negotiations() {
	mut conn := new_test_connection(ipv4_success_reply)
	if _ := handshake(mut conn, 'x'.repeat(256) + ':80', '', '') {
		assert false
	}
	assert conn.closed
	mut broken := &Socks5TestConnection{ fail_read: true }
	if _ := handshake(mut broken, 'example.com:80', '', '') {
		assert false
	} else {
		assert err.msg() == 'read failed'
	}
	assert broken.closed
}
