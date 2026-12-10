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

// split_address splits an address into its host name and its port.
// The returned host owns its storage, including when addr has no port.
@[manualfree]
pub fn split_address(addr string) !(string, u16) {
	if _ := addr.index(']') {
		// ipv6 brackets
		after_open := addr.all_after('[')
		port_text := addr.all_after_last(']:')
		defer {
			unsafe {
				after_open.free()
				port_text.free()
			}
		}
		p := validate_port(port_text.int())!
		return after_open.all_before_last(']'), p
	} else if _ := addr.index('::') {
		if addr.count(':') == 2 && addr.starts_with('::') {
			// ipv6 host only `::1`
			return addr.clone(), 0
		} else {
			// addr:port, or `::addr:port`
			port_text := addr.all_after_last(':')
			defer { unsafe { port_text.free() } }
			p := validate_port(port_text.int())!
			return addr.all_before_last(':'), p
		}
	} else if _ := addr.index(':') {
		// addr:port
		port_text := addr.all_after_last(':')
		defer { unsafe { port_text.free() } }
		p := validate_port(port_text.int())!
		return addr.all_before_last(':'), p
	} else {
		// addr only
		return addr.clone(), 0
	}
}
