module net

// check_split asserts both halves of split_address at once, so a failure
// names the input that produced it.
fn check_split(addr string, want_host string, want_port u16) ! {
	host, port := split_address(addr)!
	assert host == want_host, '${addr}: host `${host}`, want `${want_host}`'
	assert port == want_port, '${addr}: port ${port}, want ${want_port}'
}

// split_address is the inverse of Addr.str(): every host:port form the
// address printers produce must parse back into host and port.
fn test_split_address_round_trips_addr_str() {
	check_split('127.0.0.1:8080', '127.0.0.1', 8080)!
	check_split('[2001:db8::1]:443', '2001:db8::1', 443)!
	// A scoped address keeps its zone identifier, so it stays dialable.
	check_split('[fe80::1%3]:8080', 'fe80::1%3', 8080)!
	check_split('example.com:80', 'example.com', 80)!
}

// A missing port is 0, not an error: resolve_ipaddrs and lookup_host rely on
// a bare host being accepted.
fn test_split_address_accepts_a_bare_host() {
	check_split('example.com', 'example.com', 0)!
	check_split('127.0.0.1', '127.0.0.1', 0)!
	check_split('::1', '::1', 0)!
	check_split('::', '::', 0)!
	check_split('', '', 0)!
}

// The unbracketed IPv6 forms are ambiguous; the last colon is the port
// separator, except for the `::host` form that has no port.
fn test_split_address_handles_unbracketed_ipv6() {
	check_split('::1:8080', '::1', 8080)!
	check_split('2001:db8::5:443', '2001:db8::5', 443)!
	check_split('host:00065535', 'host', 65535)!
	check_split('host:', 'host', 0)!
	check_split(':8080', '', 8080)!
}

// Brackets without a port, and an empty port after the bracket, both mean
// port 0.
fn test_split_address_bracketed_without_a_port() {
	check_split('[::1]', '::1', 0)!
	check_split('[::1]:', '::1', 0)!
}

// Ports are validated, so an out of range port is reported instead of being
// truncated to u16.
fn test_split_address_rejects_out_of_range_ports() {
	for addr in ['127.0.0.1:65536', 'example.com:-1', '[::1]:70000', 'example.com:http',
		'example.com:80abc', '[::1]:+80', 'host:4294967296', ': 80'] {
		if host, port := split_address(addr) {
			assert false, '${addr} must be rejected, got ${host}:${port}'
		} else {
			assert err.code() == err_port_out_of_range.code(), addr
			assert err.msg() == err_port_out_of_range.msg(), addr
		}
	}
}
