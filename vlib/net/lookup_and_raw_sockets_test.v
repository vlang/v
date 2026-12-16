import net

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
	assert net.lookup_host('::1')! == ['::1']
	assert net.lookup_host('[::1]')! == ['::1']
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
		'localhost\x00.invalid'] {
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
		'1..2.3/8']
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
	]

	for proto in protocols {
		config := net.RawSocketConfig{
			family:   if proto == .icmpv6 { net.AddrFamily.ip6 } else { net.AddrFamily.ip }
			protocol: proto
		}
		assert config.protocol == proto
	}
}
