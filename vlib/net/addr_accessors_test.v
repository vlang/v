module net

// Addr.family/port/str are the accessors every socket user goes through.
// The ip and ip6 cases are covered with the str() round-trip tests; these
// pin the unspec and unix cases, which have no port.

fn test_unspec_addr_has_no_port_and_renders_as_unspec() {
	a := Addr{}
	assert a.family() == .unspec
	assert a.str() == '<.unspec>'
	if _ := a.port() {
		assert false, 'an unspec address has no port'
	} else {
		assert err.msg() == 'cannot find port for unspec addr family'
	}
}

fn test_unix_addr_reports_family_and_path_without_port() ! {
	addrs := resolve_addrs('vnet_accessors_test.sock', .unix, .udp)!
	assert addrs.len == 1
	a := addrs[0]
	assert a.family() == .unix
	assert a.str() == 'vnet_accessors_test.sock'
	assert a.len() == u32(sizeof(Unix) + aoffset)
	if _ := a.port() {
		assert false, 'a unix address has no port'
	} else {
		assert err.msg() == 'unix addr has no port'
	}
}

fn test_resolve_addrs_rejects_a_unix_path_that_does_not_fit() {
	long_path := 'x'.repeat(max_unix_path + 1)
	if _ := resolve_addrs(long_path, .unix, .udp) {
		assert false, 'a path longer than max_unix_path must be rejected'
	} else {
		assert err.msg().contains('too long')
	}
}

fn test_resolve_addrs_fuzzy_rejects_an_empty_address() {
	if _ := resolve_addrs_fuzzy('', .udp) {
		assert false, 'an empty address must be rejected'
	}
}
