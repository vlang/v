module socks

import net

struct Socks5TestConnection {
mut:
	writes [][]u8
	closed bool
}

fn (c &Socks5TestConnection) addr() !net.Addr { return error('unused test address') }

fn (c &Socks5TestConnection) peer_addr() !net.Addr { return error('unused test address') }

fn (mut c Socks5TestConnection) read(mut buf []u8) !int {
	assert buf.len >= 2
	buf[0] = socks_version5
	buf[1] = no_auth
	return 2
}

fn (mut c Socks5TestConnection) write(data []u8) !int {
	c.writes << data.clone()
	return data.len
}

fn (mut c Socks5TestConnection) close() ! { c.closed = true }

fn test_socks5_handshake_rejects_ipv6_and_closes_connection() {
	for host in ['::1:80', '[::1]:80', '2001:db8::dead:BEEF:80', '[fe80::1%en0]:80'] {
		mut conn := &Socks5TestConnection{}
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
		mut conn := &Socks5TestConnection{}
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
		mut conn := &Socks5TestConnection{}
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
		mut conn := &Socks5TestConnection{}
		_ := handshake(mut conn, host, '', '')!
		request := conn.writes[1]
		port := u16(request[request.len - 2]) << 8 | u16(request[request.len - 1])
		assert port == want, '${host} -> ${port}'
	}
}

fn test_socks5_handshake_numeric_domains_are_not_ipv4() ! {
	for domain in ['1234', '1.2.3', '1.2.3.4.5'] {
		mut conn := &Socks5TestConnection{}
		_ := handshake(mut conn, '${domain}:80', '', '')!
		request := conn.writes[1]
		assert request[3] == addr_type_fqdn, domain
		assert request.len == 3 + 1 + 1 + domain.len + 2, domain
	}
}

fn test_socks5_handshake_ipv4_is_four_octets() ! {
	mut conn := &Socks5TestConnection{}
	_ := handshake(mut conn, '127.0.0.1:8080', '', '')!
	assert conn.writes[1] == [socks_version5, u8(1), u8(0), addr_type_ipv4, u8(127), u8(0), u8(0),
		u8(1), u8(0x1f), u8(0x90)]
}

fn test_socks5_handshake_rejects_invalid_ipv4() {
	mut conn := &Socks5TestConnection{}
	if _ := handshake(mut conn, '999.1.1.1:80', '', '') {
		assert false, 'out-of-range octet must be rejected'
	}
	assert conn.closed
}
