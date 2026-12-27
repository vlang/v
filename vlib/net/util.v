module net

// validate_port checks whether a port is valid and returns the port or an error.
// The valid ports numbers are between 0 and 0xFFFF.
// For TCP, port number 0 is reserved and cannot be used, while for UDP, the source port
// is optional and a value of zero means no port.
// See also https://en.wikipedia.org/wiki/Port_%28computer_networking%29 .
pub fn validate_port(port int) !u16 {
	if port >= 0 && port <= 0xFFFF {
		return u16(port)
	} else {
		return error_with_code(err_port_out_of_range.msg(), err_port_out_of_range.code())
	}
}

fn parse_address_port(text string) !u16 {
	mut port := 0
	for c in text {
		if !c.is_digit() {
			return error_with_code(err_port_out_of_range.msg(), err_port_out_of_range.code())
		}
		port = port * 10 + int(c - `0`)
		if port > 65535 {
			return validate_port(port)
		}
	}
	return u16(port)
}

// split_address splits an address into its host name and its port.
// Ports must be decimal numbers in 0..65535. Missing or empty ports yield zero.
// The returned host owns its storage, including when addr has no port.
@[manualfree]
pub fn split_address(addr string) !(string, u16) {
	if addr.contains(']') {
		// These temporary views borrow addr only while parsing; the returned host is a copy.
		start := (addr.index('[') or { -1 }) + 1
		after_open := addr.substr_unsafe(start, addr.len)
		end := after_open.last_index(']') or { after_open.len }
		port_start := (addr.last_index(']:') or { addr.len - 2 }) + 2
		port_text := addr.substr_unsafe(port_start, addr.len)
		p := parse_address_port(port_text)!
		return after_open.substr(0, end), p
	}
	if addr.count(':') == 2 && addr.starts_with('::') {
		// ipv6 host only `::1`
		return addr.clone(), 0
	}
	if separator := addr.last_index(':') {
		// addr:port, or `::addr:port`
		port_text := addr.substr_unsafe(separator + 1, addr.len)
		p := parse_address_port(port_text)!
		return addr.substr(0, separator), p
	}
	return addr.clone(), 0
}
