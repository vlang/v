module socks

import net.ssl
import net

const socks_version5 = u8(5)

const addr_type_ipv4 = u8(1)

const addr_type_fqdn = u8(3)

const addr_type_ipv6 = u8(4)

const no_auth = u8(0)

const auth_user_password = u8(2)

// socks5_dial connects via a SOCKS5 proxy. Each authentication field is limited to 255 bytes.
pub fn socks5_dial(proxy_url string, host string, username string, password string) !&net.TcpConn {
	mut con := net.dial_tcp(proxy_url)!
	socks_conn_as_interface := handshake(mut con, host, username, password)!
	socks_conn := socks_conn_as_interface as net.TcpConn
	return &socks_conn
}

// socks5_ssl_dial dials `host` through the SOCKS5 proxy and wraps the socket in TLS.
// Omitting `config` accepts any server certificate; pass the caller's TLS fields to check it.
pub fn socks5_ssl_dial(proxy_url string, host string, username string, password string, config ssl.SSLConnectConfig) !&ssl.SSLConn {
	mut ssl_conn := ssl.new_ssl_conn(config)!
	mut con := socks5_dial(proxy_url, host, username, password)!
	ssl_conn.connect(mut con, host.all_before_last(':')) or {
		con.close() or {}
		return err
	}
	ssl_conn.owns_socket = true
	return ssl_conn
}

// SOCKS5Dialer implements the Dialer interface initiating connections through a SOCKS5 proxy.
pub struct SOCKS5Dialer {
pub:
	dialer        net.Dialer
	proxy_address string
	username      string
	password      string
}

// new_socks5_dialer creates a dialer that will use a SOCKS5 proxy server to
// initiate connections. An underlying dialer is required to initiate the
// connection to the proxy server. Most users should use either
// net.default_tcp_dialer or ssl.create_ssl_dialer.
pub fn new_socks5_dialer(base net.Dialer, proxy_address string, username string, password string) net.Dialer {
	return &SOCKS5Dialer{
		dialer:        base
		proxy_address: proxy_address
		username:      username
		password:      password
	}
}

// dial initiates a connection and closes the proxy socket if negotiation fails.
pub fn (sd SOCKS5Dialer) dial(address string) !net.Connection {
	mut conn := sd.dialer.dial(sd.proxy_address)!
	return handshake(mut conn, address, sd.username, sd.password)!
}

// read_exact fills `buf` completely: a single socket read may return fewer
// bytes than requested.
fn read_exact(mut con net.Connection, mut buf []u8) ! {
	mut got := 0
	for got < buf.len {
		n := con.read(mut buf[got..])!
		if n <= 0 {
			return error('unexpected EOF from SOCKS5 proxy')
		}
		got += n
	}
}

fn handshake(mut con net.Connection, host string, username string, password string) !net.Connection {
	return negotiate(mut con, host, username, password) or {
		con.close() or {}
		return err
	}
}

fn negotiate(mut con net.Connection, host string, username string, password string) !net.Connection {
	if username.len > 255 || (username.len > 0 && password.len > 255) {
		return error('SOCKS5 username and password must each fit in 255 bytes')
	}
	mut v := [socks_version5, 1]
	if username.len > 0 {
		v << auth_user_password
	} else {
		v << no_auth
	}

	con.write(v)!
	mut bf := []u8{len: 2}
	read_exact(mut con, mut bf)!

	if bf[0] != socks_version5 {
		return error('unexpected protocol version ${bf[0]}')
	}
	expected_auth := if username.len > 0 { auth_user_password } else { no_auth }
	if bf[1] != expected_auth {
		return error(reply(bf[1]))
	}
	if username.len > 0 {
		v.clear()
		v << u8(1)
		v << u8(username.len)
		v << username.bytes()
		v << u8(password.len)
		v << password.bytes()

		con.write(v)!
		mut resp := []u8{len: 2}
		read_exact(mut con, mut resp)!

		if resp[0] != 1 {
			return error('server does not support user/password version 1')
		} else if resp[1] != 0 {
			return error('user/password login failed')
		}
	}
	v.clear()
	v = [socks_version5, 1, 0]

	address, port := split_host_port(host) or {
		return err
	}

	if is_ipv4_address(address) { // ipv4
		v << addr_type_ipv4
		ip := parse_ipv4(address) or {
			return err
		}
		v << ip
	} else { // domain
		if address.len > 255 {
			return error('${address} is too long')
		} else {
			v << addr_type_fqdn
			v << u8(address.len)
			v << address.bytes()
		}
	}
	v << u8(port >> 8)
	v << u8(port)

	con.write(v)!

	// The reply is always 4 header bytes (VER, REP, RSV, ATYP), then the
	// bound address in an ATYP-specific encoding, then 2 port bytes. It is
	// unrelated to the length of the request we sent.
	mut reply_hdr := []u8{len: 4}
	read_exact(mut con, mut reply_hdr)!
	if reply_hdr[1] != 0 {
		return error(reply(reply_hdr[1]))
	}
	atyp := reply_hdr[3]
	mut addr_len := 0
	if atyp == addr_type_ipv4 {
		addr_len = 4
	} else if atyp == addr_type_ipv6 {
		addr_len = 16
	} else if atyp == addr_type_fqdn {
		mut len_byte := []u8{len: 1}
		read_exact(mut con, mut len_byte)!
		addr_len = int(len_byte[0])
	} else {
		return error('unsupported address type ${atyp} in SOCKS5 reply')
	}
	mut bound_addr_and_port := []u8{len: addr_len + 2}
	read_exact(mut con, mut bound_addr_and_port)!
	return con
}

fn reply(code u8) string {
	match code {
		0 {
			return 'succeeded'
		}
		1 {
			return 'general SOCKS server failure'
		}
		2 {
			return 'connection not allowed by ruleset'
		}
		3 {
			return 'network unreachable'
		}
		4 {
			return 'host unreachable'
		}
		5 {
			return 'connection refused'
		}
		6 {
			return 'TTL expired'
		}
		7 {
			return 'command not supported'
		}
		8 {
			return 'address type not supported'
		}
		else {
			return 'unknown code: ${code}'
		}
	}
}

// split_host_port splits `host[:port]` into the destination address and a
// validated port, defaulting to 80 when no port is given. IPv6 literals are
// rejected because the SOCKS5 request encoder cannot emit them yet.
fn split_host_port(host string) !(string, u16) {
	idx := host.last_index_u8(`:`)
	if idx < 0 {
		return host.clone(), u16(80)
	}
	address := host[..idx]
	if address.contains(':') {
		// TODO: support ipv6, by emitting addr_type_ipv6 and the 16 address bytes
		return error('IPv6 SOCKS5 destinations are not supported')
	}
	port_str := host[idx + 1..]
	if port_str == '' || port_str.len > 5
		|| !port_str.bytes().all(it >= `0` && it <= `9`) {
		return error('invalid port `${port_str}` in `${host}`')
	}
	port := port_str.int()
	if port < 1 || port > 65535 {
		return error('invalid port `${port_str}` in `${host}`')
	}
	return address.clone(), u16(port)
}

// is_ipv4_address reports whether address is exactly four dotted-decimal
// octets, so numeric host names like `1234` stay in the domain branch.
fn is_ipv4_address(address string) bool {
	parts := address.split('.')
	if parts.len != 4 {
		return false
	}
	for part in parts {
		if part == '' || part.len > 3 || !part.bytes().all(it >= `0` && it <= `9`) {
			return false
		}
	}
	return true
}

fn parse_ipv4(addr string) ![]u8 {
	parts := addr.split('.')
	if parts.len != 4 {
		return error('Ip address not valid')
	}
	mut ip := []u8{cap: 4}
	for part in parts {
		if part == '' || part.len > 3 || !part.bytes().all(it >= `0` && it <= `9`) {
			return error('Ip address not valid')
		}
		n := part.int()
		if n > 255 {
			return error('Ip address not valid')
		}
		ip << u8(n)
	}

	return ip
}
